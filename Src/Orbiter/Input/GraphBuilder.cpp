#include "GraphBuilder.h"

#include <algorithm>
#include <cassert>
#include <cstdio>
#include <map>
#include <set>
#include <string>
#include <unordered_map>
#include <variant>

#include "Graph.h"
#include "GraphWizard.h"
#include "OrbiterAPI.h"

#include "Node/NodeAxis2Btn.h"
#include "Node/NodeDLatch.h"
#include "Node/NodeFilter.h"
#include "Node/NodeHat2Buttons.h"
#include "Node/NodeInvert.h"
#include "Node/NodeJoystick.h"
#include "Node/NodeKeyBinds.h"
#include "Node/NodeMode.h"
#include "Node/NodeModSelector.h"
#include "Node/NodeSequence.h"
#include "Node/NodeVesselClass.h"

template <typename... T>
bool IsNodeType(Node *node)
{
    return ((dynamic_cast<T *>(node) != NULL) || ...);
}

static std::string GetConditionName(ControllerGraph *graph, const std::string &nodeType, const std::string &pinName)
{
    if(nodeType == "WizardCustomMode")
        return "Custom / " + pinName;

    if(!graph->HasActionNode(nodeType))
        return nodeType + " / " + pinName;

    std::string name = graph->GetActionNode(nodeType)->displayname;

    for(auto &mode: graph->GetModesMap()[nodeType]) {
        if(mode.stablename == pinName)
            return name + " / " + mode.displayname;
    }

    return name + " / " + pinName;
}


class GraphBuilder
{
public:
    GraphBuilder(ControllerGraph *graph, WizardConfig &config) : graph(graph), config(config) {}

    void Build()
    {
        graph->Reset();

        CreateModifierFilters();
        CreateModifierLatches();
        CreateCustomModes();
        ConnectCustomModeControls();

        CreateActionBindings();
        CreateKeyBindings();

        RemoveUnusedNodes();

        graph->UpdatePinMappings();
        graph->dirty = true;
        graph->TopologicalSort();
    }

private:
    ControllerGraph *graph;
    WizardConfig &config;

    NodeInvert *inverter = NULL;
    NodeModSelector *selector = NULL;
    NodeSequence *sequence = NULL;

    NodeFilter *noneFilter = NULL;
    NodeFilter *mod1Filter = NULL;
    NodeFilter *mod2Filter = NULL;
    NodeFilter *mod12Filter = NULL;
    NodeFilter *mod1then2Filter = NULL;
    NodeFilter *mod2then1Filter = NULL;

    NodeDLatch *noneLatch = NULL;
    NodeDLatch *mod1Latch = NULL;
    NodeDLatch *mod2Latch = NULL;
    NodeDLatch *mod12Latch = NULL;
    NodeDLatch *mod1then2Latch = NULL;
    NodeDLatch *mod2then1Latch = NULL;

    std::unordered_map<Pin *, Pin *> invertedPins;
    std::unordered_map<Pin *, NodeHat2Buttons *> hatConverters;
    std::unordered_map<Pin *, NodeAxis2Btn *> axisConverters;

    std::map<std::pair<Node *, Pin *>, Pin *> passThroughPins;

    NodeMode *customModeNode = NULL;
    std::map<std::string, Pin *> customModePins;

    std::set<Pin *> menuPins;
    Pin *menuClosed = NULL;
    NodeDLatch *menuLatch = NULL;

    std::map<Pin *, NodeFilter *> modeGates;
    std::map<Pin *, NodeFilter *> classGates;

    // Returns a Pin that represents the original pin or it's inverted value
    // A common invertor Node is used for all pins and duplicate pins are merged
    Pin *GetPossiblyInvertedPin(Pin *input, bool invert)
    {
        if(!invert)
            return input;

        if(!inverter)
            inverter = graph->AddDefaultNode<NodeInvert>();

        auto it = invertedPins.find(input);
        if(it != invertedPins.end())
            return it->second;

        Pin *inverterInput = inverter->CreateNewInput(input->ptype);
        graph->LinkPins(inverterInput, input);
        graph->UpdatePinMapping(inverter);

        Pin *output = &inverter->outputs.back();
        invertedPins[input] = output;

        return output;
    }

    // Resolves an InputAssignment into its corresponding graph pin.
    // Handles the different input types:
    //  - Buttons map directly to joystick button pins.
    //  - Hat directions are converted to button signals using NodeHat2Buttons.
    //  - "Axis as button" assignments are converted using NodeAxis2Btn.
    //  - Hat assignments map directly to joystick hat pins.
    //  - Axis assignments map directly to joystick axis pins.
    // Conversion nodes are shared when possible
    Pin *GetRawInputPin(InputAssignment &assignment)
    {
        if(!assignment.IsAssigned())
            return NULL;

        if(assignment.IsButton()) {
            ButtonAssignment &button = assignment.As<ButtonAssignment>();

            if(std::holds_alternative<ButtonAssignment::HatButton>(button.button)) {
                auto &hatButton = std::get<ButtonAssignment::HatButton>(button.button);

                Pin *hatPin = button.jsnode->PinFromHat(hatButton.hat);

                NodeHat2Buttons *converter = NULL;
                auto it = hatConverters.find(hatPin);

                if(it == hatConverters.end()) {
                    converter = graph->AddDefaultNode<NodeHat2Buttons>();

                    assert(converter->inputs.size() == 1);
                    graph->LinkPins(&converter->inputs[0], hatPin);

                    hatConverters[hatPin] = converter;
                } else {
                    converter = it->second;
                }

                Pin *output = NULL;

                switch(hatButton.button) {
                    case Pin::hat::UP:
                        output = converter->GetPinUp();
                        break;

                    case Pin::hat::DOWN:
                        output = converter->GetPinDown();
                        break;

                    case Pin::hat::LEFT:
                        output = converter->GetPinLeft();
                        break;

                    case Pin::hat::RIGHT:
                        output = converter->GetPinRight();
                        break;

                    default:
                        assert(false);
                        break;
                }

                graph->UpdatePinMapping(converter);
                return output;
            }

            if(std::holds_alternative<ButtonAssignment::AxisButton>(button.button)) {
                auto &axisButton = std::get<ButtonAssignment::AxisButton>(button.button);

                Pin *axisPin = button.jsnode->PinFromAxis(axisButton.axis);
                if(!axisPin)
                    return NULL;

                NodeAxis2Btn *converter = NULL;
                auto it = axisConverters.find(axisPin);

                if(it == axisConverters.end()) {
                    converter = graph->AddDefaultNode<NodeAxis2Btn>();

                    assert(converter->inputs.size() == 1);
                    graph->LinkPins(&converter->inputs[0], axisPin);

                    axisConverters[axisPin] = converter;
                } else {
                    converter = it->second;
                }

                graph->UpdatePinMapping(converter);

                return axisButton.high ? converter->GetPinHigh() : converter->GetPinLow();
            }

            return button.jsnode->PinFromButton(std::get<int>(button.button));
        }

        if(assignment.IsHat()) {
            HatAssignment &hat = assignment.As<HatAssignment>();
            return hat.jsnode->PinFromHat(hat.hat);
        }

        if(assignment.IsAxis()) {
            AxisAssignment &axis = assignment.As<AxisAssignment>();
            return axis.jsnode->PinFromAxis(axis.axis);
        }

        return NULL;
    }


    // Create an input/output pair on the specified node, connect the input
    // to the source pin and return the corresponding output.
    // A cache map is used to reuse exiting connections.
    Pin *PassThrough(Node *node, Pin *value, Pin::type type)
    {
        auto key = std::make_pair(node, value);
        auto it = passThroughPins.find(key);

        if(it != passThroughPins.end())
            return it->second;

        Pin *input = node->CreateNewInput(type);
        graph->LinkPins(input, value);
        graph->UpdatePinMapping(node);

        Pin *output = &node->outputs.back();
        passThroughPins.emplace(key, output);

        return output;
    }

    void CreateModifierFilters()
    {
        selector = graph->AddDefaultNode<NodeModSelector>("Mod selector");
        sequence = graph->AddDefaultNode<NodeSequence>("Mod sequence detector");

        if(config.mod1.input.IsAssigned()) {
            Pin *output = GetRawInputPin(config.mod1.input);
            assert(output);

            Pin *input = selector->GetInputPinFromName("iMod1");
            assert(input);
            graph->LinkPins(input, output);

            input = sequence->GetInputPinFromName("iMod1");
            assert(input);
            graph->LinkPins(input, output);
        }

        if(config.mod2.input.IsAssigned()) {
            Pin *output = GetRawInputPin(config.mod2.input);
            assert(output);

            Pin *input = selector->GetInputPinFromName("iMod2");
            assert(input);
            graph->LinkPins(input, output);

            input = sequence->GetInputPinFromName("iMod2");
            assert(input);
            graph->LinkPins(input, output);
        }

        noneFilter = graph->AddDefaultNode<NodeFilter>("No mod selected");
        mod1Filter = graph->AddDefaultNode<NodeFilter>("Mod1 selected");
        mod2Filter = graph->AddDefaultNode<NodeFilter>("Mod2 selected");
        mod12Filter = graph->AddDefaultNode<NodeFilter>("Mod1+2 selected");
        mod1then2Filter = graph->AddDefaultNode<NodeFilter>("Mod1>2 selected");
        mod2then1Filter = graph->AddDefaultNode<NodeFilter>("Mod2>1 selected");

        ConnectEnable(noneFilter, selector, "oNone");
        ConnectEnable(mod1Filter, selector, "oMod1");
        ConnectEnable(mod2Filter, selector, "oMod2");
        ConnectEnable(mod12Filter, selector, "oMod12");
        ConnectEnable(mod1then2Filter, sequence, "oMod1then2");
        ConnectEnable(mod2then1Filter, sequence, "oMod2then1");
    }

    void ConnectEnable(Node *filter, Node *src, const char *outputName)
    {
        Pin *dst = filter->GetInputPinFromName("enable");
        assert(dst);
        Pin *output = src->GetOutputPinFromName(outputName);
        assert(output);

        graph->LinkPins(dst, output);
    }


    void CreateModifierLatches()
    {
        noneLatch = graph->AddDefaultNode<NodeDLatch>("No mod latch");
        mod1Latch = graph->AddDefaultNode<NodeDLatch>("Mod1 latch");
        mod2Latch = graph->AddDefaultNode<NodeDLatch>("Mod2 latch");
        mod12Latch = graph->AddDefaultNode<NodeDLatch>("Mod1+2 latch");
        mod1then2Latch = graph->AddDefaultNode<NodeDLatch>("Mod1>2 latch");
        mod2then1Latch = graph->AddDefaultNode<NodeDLatch>("Mod2>1 latch");

        ConnectEnable(noneLatch, selector, "oNone");
        ConnectEnable(mod1Latch, selector, "oMod1");
        ConnectEnable(mod2Latch, selector, "oMod2");
        ConnectEnable(mod12Latch, selector, "oMod12");
        ConnectEnable(mod1then2Latch, sequence, "oMod1then2");
        ConnectEnable(mod2then1Latch, sequence, "oMod2then1");
    }

    // Creates a single NodeMode containing all configured custom modes.
    // Duplicate and empty mode names are ignored.
    void CreateCustomModes()
    {
        for(const auto &mode: config.customModes) {
            if(mode.empty())
                continue;

            if(customModePins.find(mode) != customModePins.end())
                continue;

            if(!customModeNode)
                customModeNode = graph->AddDefaultNode<NodeMode>("Custom modes");

            customModePins[mode] = customModeNode->AddNewMode(mode.c_str());
        }

        if(customModeNode)
            graph->UpdatePinMapping(customModeNode);
    }


    Pin *GetModeModifierPin()
    {
        switch(config.modeModifier) {
            case WizardConfig::Modifier::None:      return selector->GetOutputPinFromName("oNone");
            case WizardConfig::Modifier::Mod1:      return selector->GetOutputPinFromName("oMod1");
            case WizardConfig::Modifier::Mod2:      return selector->GetOutputPinFromName("oMod2");
            case WizardConfig::Modifier::Mod12:     return selector->GetOutputPinFromName("oMod12");
            case WizardConfig::Modifier::Mod1then2: return sequence->GetOutputPinFromName("oMod1then2");
            case WizardConfig::Modifier::Mod2then1: return sequence->GetOutputPinFromName("oMod2then1");
            case WizardConfig::Modifier::Any:       return NULL;
            default:
                assert(false);
                return NULL;
        }
    }


    void ConnectCustomModeControls()
    {
        if(!customModeNode)
            return;

        Pin *modifierSource = GetModeModifierPin();
        NodeFilter *menuFilter = NULL;

        auto connectControl = [&](const char *pinName, InputAssignment &assignment) -> Pin * {
            Pin *src = GetRawInputPin(assignment);
            if(!src)
                return NULL;

            if(modifierSource) {
                if(!menuFilter) {
                    menuFilter = graph->AddDefaultNode<NodeFilter>("Mode menu controls");

                    graph->LinkPins(menuFilter->GetInputPinFromName("enable"), modifierSource);
                }

                src = PassThrough(menuFilter, src, Pin::type::Button);
            }

            graph->LinkPins(customModeNode->GetInputPinFromName(pinName), src);

            return src;
        };

        Pin *openSource = connectControl("open", config.modeOpenMenu);
        connectControl("prev", config.modePrev);
        connectControl("next", config.modeNext);

        if(openSource) {
            NodeInvert *notOpen = graph->AddDefaultNode<NodeInvert>("Mode menu closed");

            graph->LinkPins(notOpen->CreateNewInput(Pin::type::Button), openSource);

            graph->UpdatePinMapping(notOpen);
            menuClosed = &notOpen->outputs.back();

            for(InputAssignment *assignment: { &config.modePrev, &config.modeNext }) {
                Pin *pin = GetRawInputPin(*assignment);
                if(!pin)
                    continue;

                menuPins.insert(pin);

                // A hat direction or "axis as button" assignment must latch
                // the underlying hat or axis.
                if(!assignment->IsButton())
                    continue;

                ButtonAssignment &button = assignment->As<ButtonAssignment>();

                if(auto *hat = std::get_if<ButtonAssignment::HatButton>(&button.button)) {
                    menuPins.insert(button.jsnode->PinFromHat(hat->hat));
                }
                else if(auto *axis = std::get_if<ButtonAssignment::AxisButton>(&button.button)) {
                    menuPins.insert(button.jsnode->PinFromAxis(axis->axis));
                }
            }
        }

        graph->UpdatePinMapping(customModeNode);
    }


    Pin *GetInputAssignmentPin(InputAssignment &assignment)
    {
        Pin *pin = GetRawInputPin(assignment);

        if(!pin || !menuPins.count(pin))
            return pin;

        if(!menuLatch) {
            menuLatch = graph->AddDefaultNode<NodeDLatch>("Mode menu latch");

            graph->LinkPins(menuLatch->GetInputPinFromName("enable"), menuClosed);
        }

        return PassThrough(menuLatch, pin, pin->ptype);
    }


    bool ResolveCondition(const WizardConfig::BindingCondition *binding, Pin *&modePin)
    {
        modePin = NULL;

        if(!binding || (binding->condition.nodeType.empty() && binding->condition.pinName.empty()))
            return true;

        Node *modeNode = NULL;

        if(binding->condition.nodeType == "WizardCustomMode") {
            auto it = customModePins.find(binding->condition.pinName);

            if(it != customModePins.end()) {
                modeNode = customModeNode;
                modePin = it->second;
            }
        }
        else if(!binding->condition.nodeType.empty() &&
                !binding->condition.pinName.empty() &&
                graph->HasActionNode(binding->condition.nodeType)) {

            modeNode = graph->GetActionNode(binding->condition.nodeType);

            if(modeNode->IsMode())
                modePin = modeNode->GetOutputPinFromName(binding->condition.pinName.c_str());
        }

        if(!modePin) {
            oapiAddNotification(OAPINOTIF_WARNING, "Mode condition not found, binding ignored",
                GetConditionName(graph, binding->condition.nodeType, binding->condition.pinName).c_str());

            return false;
        }

        modeNode->enabled = true;
        return true;
    }


    Pin *ResolveVesselClass(const WizardConfig::BindingCondition *binding)
    {
        if(!binding || binding->vesselClass.empty())
            return NULL;

        NodeVesselClass *vesselClass = graph->HasActionNode("NodeVesselClass")
                ? (NodeVesselClass*)graph->GetActionNode("NodeVesselClass")
                : graph->AddDefaultNode<NodeVesselClass>();

        Pin *pin = vesselClass->GetOrCreateClassPin(binding->vesselClass.c_str());

        graph->UpdatePinMapping(vesselClass);
        vesselClass->enabled = true;

        return pin;
    }


    Pin *GateBy(std::map<Pin *, NodeFilter *> &gates, Pin *gatePin, const char *nameFormat, Pin *value, Pin::type type)
    {
        if(!gatePin)
            return value;

        NodeFilter *&filter = gates[gatePin];

        if(!filter) {
            char name[64];
            snprintf(name, sizeof(name), nameFormat, gatePin->displayname.c_str());

            filter = graph->AddDefaultNode<NodeFilter>(name);

            graph->LinkPins(filter->GetInputPinFromName("enable"), gatePin);
        }

        return PassThrough(filter, value, type);
    }


    Pin *ApplyConditionGates(Pin *value, Pin *modePin, Pin *classPin, Pin::type type)
    {
        value = GateBy(modeGates, modePin, "Filter %s mode", value, type);

        return GateBy(classGates, classPin, "Filter %s class", value, type);
    }


    void GetModifierNodes(WizardConfig::Modifier modifier, NodeFilter *&filter, NodeDLatch *&latch)
    {
        filter = NULL;
        latch = NULL;

        switch(modifier) {
            case WizardConfig::Modifier::None:
                filter = noneFilter;
                latch = noneLatch;
                break;

            case WizardConfig::Modifier::Mod1:
                filter = mod1Filter;
                latch = mod1Latch;
                break;

            case WizardConfig::Modifier::Mod2:
                filter = mod2Filter;
                latch = mod2Latch;
                break;

            case WizardConfig::Modifier::Mod12:
                filter = mod12Filter;
                latch = mod12Latch;
                break;

            case WizardConfig::Modifier::Mod1then2:
                filter = mod1then2Filter;
                latch = mod1then2Latch;
                break;

            case WizardConfig::Modifier::Mod2then1:
                filter = mod2then1Filter;
                latch = mod2then1Latch;
                break;

            case WizardConfig::Modifier::Any:
                break;

            default:
                assert(false);
                break;
        }
    }


    Pin *GetFilteredPinSource(WizardConfig::Modifier modifier, bool hold, bool invert, InputAssignment &assignment, const WizardConfig::BindingCondition *binding)
    {
        if(!assignment.IsAssigned())
            return NULL;

        // Resolve conditions first. Invalid bindings should not create nodes.
        Pin *modePin = NULL;
        if(!ResolveCondition(binding, modePin))
            return NULL;

        Pin *classPin = ResolveVesselClass(binding);

        Pin::type type = Pin::type::Button;

        if(assignment.IsAxis())
            type = Pin::type::Axis;
        else if(assignment.IsHat())
            type = Pin::type::Hat;

        Pin *src = GetInputAssignmentPin(assignment);
        src = GetPossiblyInvertedPin(src, invert);

        NodeFilter *filter = NULL;
        NodeDLatch *latch = NULL;

        GetModifierNodes(modifier, filter, latch);

        // "Any" bypasses modifier filtering and hold latching.
        if(modifier == WizardConfig::Modifier::Any)
            return ApplyConditionGates(src, modePin, classPin, type);

        Pin *output = PassThrough(filter, src, type);

        output = ApplyConditionGates(output, modePin, classPin, type);

        if(hold)
            output = PassThrough(latch, output, type);

        return output;
    }


    void CreateActionBindings()
    {
        for(auto &binding: config.actions) {
            if(binding.action.nodeType.empty() || binding.action.pinName.empty())
                continue;

            if(!graph->HasActionNode(binding.action.nodeType))
                continue;

            Pin *src = GetFilteredPinSource(binding.modifier, binding.hold, binding.invert, binding.input, &binding);

            if(!src)
                continue;

            Node *node = graph->GetActionNode(binding.action.nodeType);
            node->enabled = true;

            Pin *dst = node->GetInputPinFromName(binding.action.pinName.c_str());

            graph->LinkPins(dst, src);
        }
    }


    void CreateKeyBindings()
    {
        NodeKeyBinds *keyBinds = graph->AddDefaultNode<NodeKeyBinds>();

        for(auto &binding: config.keybinds) {
            if(binding.bind.key == 0)
                continue;

            Pin *src = GetFilteredPinSource(binding.modifier, binding.hold, false, binding.input, &binding);

            if(!src)
                continue;

            keyBinds->enabled = true;

            Pin *dst = keyBinds->CreateNewKeyBinding(binding.bind);
            graph->LinkPins(dst, src);
        }

        graph->UpdatePinMapping(keyBinds);
    }


    bool IsPinLinkedFrom(ed::PinId id) const
    {
        return std::any_of(graph->links.begin(), graph->links.end(), [id](const Link &link) { return link.OutputId == id; });
    }


    void RemoveUnusedNodes()
    {
        bool keepGoing;

        do {
            keepGoing = false;

            for(auto &node: graph->nodes) {
                // Filters and latches with no outputs are unused.
                if(IsNodeType<NodeFilter, NodeDLatch>(node.get())) {
                    if(node->outputs.empty()) {
                        graph->DeleteNode(node.get());
                        keepGoing = true;
                        break;
                    }
                }

                // Modifier detectors are only useful when an output is linked.
                if(IsNodeType<NodeSequence, NodeModSelector>(node.get())) {
                    bool noOutputLinks = true;

                    for(auto &output: node->outputs) {
                        if(IsPinLinkedFrom(output.id)) {
                            noOutputLinks = false;
                            break;
                        }
                    }

                    if(noOutputLinks) {
                        graph->DeleteNode(node.get());
                        keepGoing = true;
                        break;
                    }
                }

                // Remove empty keybind and inverter nodes.
                if(IsNodeType<NodeKeyBinds, NodeInvert>(node.get())) {
                    if(node->inputs.empty()) {
                        graph->DeleteNode(node.get());
                        keepGoing = true;
                        break;
                    }
                }
            }
        } while(keepGoing);
    }
};


void BuildGraphFromWizard(ControllerGraph *graph, WizardConfig &config)
{
    GraphBuilder builder(graph, config);
    builder.Build();
}
