#define IMGUI_DEFINE_MATH_OPERATORS
#include "GraphWizard.h"
#include "Graph.h"
#include "GraphWizardIndicators.h"
#include "OrbiterAPI.h"
#include "Joystick.h"
#include "TimeData.h"
#include "Node/NodeJoystick.h"
#include "Node/NodeLegacyControls.h"
#include "Node/NodeModSelector.h"
#include "Node/NodeFilter.h"
#include "Node/NodeDLatch.h"
#include "Node/NodeHat2Buttons.h"
#include "Node/NodeAxis2Btn.h"
#include "Node/NodeSequence.h"
#include "Node/NodeInvert.h"
#include "IconsFontAwesome6.h"
#include "Keymap.h"
#include "Orbiter.h"
#include "GraphWizardConflicts.h"

#include <chrono>
#include <imgui.h>
#include "implot.h"
#include <array>
#include <optional>

#define DETECT_TIME_MS 250
#define DETECT_RANGE 10000
// Thresholds (raw SDL axis values) used to turn an axis into a button while detecting.
#define AXIS_BTN_ON  21299 // 0.65 * 32767
#define AXIS_BTN_OFF 13107 // 0.40 * 32767
#define CONFIGURE_PITCH 0
#define CONFIGURE_BANK 1
#define CONFIGURE_YAW 2
#define CONFIGURE_ENGINE 3

extern TimeData td;
extern Orbiter *g_pOrbiter;
static ImGuiID assignActiveId;

static std::string ActionName(ControllerGraph *graph, const WizardConfig::ActionBinding &b)
{
    std::string name = graph->GetActionNode(b.action.nodeType)->displayname;
    for (auto &action : graph->GetActionsMap()[b.action.nodeType])
        if (action.stablename == b.action.pinName)
            return name + " / " + action.displayname;
    return name + " / " + b.action.pinName;
}

// Display name of a binding condition ("Mode node / output")
static std::string ConditionName(ControllerGraph *graph, const std::string &nodeType, const std::string &pinName)
{
    if (!graph->HasActionNode(nodeType))
        return nodeType + " / " + pinName; // mode node not (or no longer) in the graph
    std::string name = graph->GetActionNode(nodeType)->displayname;
    for (auto &mode : graph->GetModesMap()[nodeType])
        if (mode.stablename == pinName)
            return name + " / " + mode.displayname;
    return name + " / " + pinName;
}

static void ConflictIcon(const std::string &text)
{
    if (text.empty()) return;
    ImGui::TextColored(ImVec4(1.0f, 0.75f, 0.0f, 1.0f), ICON_FA_TRIANGLE_EXCLAMATION);
    if (ImGui::IsItemHovered())
        ImGui::SetTooltip("%s", text.c_str());
    ImGui::SameLine();
}

void AxisAssignment::ToJSON(crude_json::value &out) {
    out["axis"]       = std::to_string(axis);
    out["joystick"]   = std::to_string(jsnode->id);
}

bool AxisAssignment::FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
    Node *node = nodeFromId(std::stoi(in["joystick"].get<std::string>()));
    jsnode     = dynamic_cast<NodeJoystick *>(node);
    if(jsnode) {
        axis       = std::stoi(in["axis"].get<std::string>());
        return true;
    } else {
        return false;
    }
}

void HatAssignment::ToJSON(crude_json::value &out) {
    out["hat"] = std::to_string(hat);
    out["joystick"] = std::to_string(jsnode->id);
}

bool HatAssignment::FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
    Node *node = nodeFromId(std::stoi(in["joystick"].get<std::string>()));
    jsnode     = dynamic_cast<NodeJoystick *>(node);
    if(jsnode) {
        hat = std::stoi(in["hat"].get<std::string>());
        return true;
    } else {
        return false;
    }
}

void ButtonAssignment::ToJSON(crude_json::value &out) {
    if(std::holds_alternative<HatButton>(button)) {
        HatButton &hb = std::get<HatButton>(button);
        out["type"] ="hatbutton";
        out["hat"] = std::to_string(hb.hat);
        out["hatbutton"] = std::to_string((int)hb.button);

    } else if(std::holds_alternative<AxisButton>(button)) {
        AxisButton &ab = std::get<AxisButton>(button);
        out["type"] = "axisbutton";
        out["axis"] = std::to_string(ab.axis);
        out["axisbutton"] = ab.high ? "high" : "low";
    } else {
        out["type"] = "button";
        out["button"] = std::to_string(std::get<int>(button));
    }
    out["joystick"] = std::to_string(jsnode->id);
}

bool ButtonAssignment::FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
    Node *node = nodeFromId(std::stoi(in["joystick"].get<std::string>()));
    jsnode     = dynamic_cast<NodeJoystick *>(node);
    if(jsnode) {
        std::string type = in["type"].get<std::string>();
        if(type == "hatbutton") {
            HatButton tmp;
            tmp.hat = std::stoi(in["hat"].get<std::string>());
            tmp.button = (Pin::hat)std::stoi(in["hatbutton"].get<std::string>());
            button = tmp;
        } else if(type == "axisbutton") {
            AxisButton tmp;
            tmp.axis = std::stoi(in["axis"].get<std::string>());
            tmp.high = in["axisbutton"].get<std::string>() != "low";
            button = tmp;        } else {
            button = std::stoi(in["button"].get<std::string>());
        }
        return true;
    } else {
        return false;
    }
}

void WizardConfig::ToJSON(crude_json::value &out) {
    // Save modifiers configuration

    auto serializeModifier = [](ModifierBinding &modifier) {
        crude_json::value tmp;

        tmp["color"] = crude_json::array({
            modifier.color.x,
            modifier.color.y,
            modifier.color.z,
            modifier.color.w
        });

        if (modifier.input.IsAssigned()) {
            crude_json::value input;
            modifier.input.ToJSON(input);
            tmp["input"] = input;
        }

        return tmp;
    };

    out["mod1"] = serializeModifier(mod1);
    out["mod2"] = serializeModifier(mod2);

    // Save actions mapping configuration

    crude_json::value actionsArray = crude_json::array();

    for (auto &binding : actions) {
        crude_json::value tmp;

        tmp["nodeType"] = binding.action.nodeType;
        tmp["pinName"] = binding.action.pinName;
        tmp["conditionNodeType"] = binding.condition.nodeType;
        tmp["conditionPinName"] = binding.condition.pinName;
        tmp["modifier"] = std::to_string((int)binding.modifier);
        tmp["hold"] = binding.hold;
        tmp["invert"] = binding.invert;

        if (binding.input.IsAssigned()) {
            crude_json::value input;
            binding.input.ToJSON(input);
            tmp["input"] = input;
        }

        actionsArray.push_back(tmp);
    }
    if(actions.size() > 0)
        out["actions"] = actionsArray;

    // Save key bindings configuration
    crude_json::value keyBindArray = crude_json::array();
    
    for (auto &keybind : keybinds) {
        crude_json::value tmp;

        tmp["key"] = std::to_string(keybind.bind.key);
        tmp["ctrl"] = keybind.bind.ctrl;
        tmp["alt"] = keybind.bind.alt;
        tmp["shift"] = keybind.bind.shift;
        tmp["modifier"] = std::to_string((int)keybind.modifier);
        tmp["hold"] = keybind.hold;

        if (keybind.input.IsAssigned()) {
            crude_json::value input;
            keybind.input.ToJSON(input);
            tmp["input"] = input;
        }

        keyBindArray.push_back(tmp);
    }
    if(keybinds.size() > 0)
        out["keybinds"] = keyBindArray;
    
}

bool WizardConfig::FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
    actions.clear();

    if (in.contains("actions") && in["actions"].is_array()) {
        for (auto &entry : in["actions"].get<crude_json::array>()) {
            ActionBinding binding;

            binding.action.nodeType = entry["nodeType"].get<std::string>();
            binding.action.pinName = entry["pinName"].get<std::string>();
            binding.condition.nodeType = entry["conditionNodeType"].get<std::string>();
            binding.condition.pinName = entry["conditionPinName"].get<std::string>();
            binding.modifier = (Modifier)std::stoi(entry["modifier"].get<std::string>());
            binding.hold = entry["hold"].get<bool>();
            binding.invert = entry["invert"].get<bool>();

            if (entry.contains("input")) {
                InputAssignment tmp;
                if (tmp.FromJSON(entry["input"], nodeFromId))
                    binding.input = tmp;
            }

            actions.push_back(std::move(binding));
        }
    }

    auto deserializeModifier = [&](const char *name, ModifierBinding &modifier) {
        if (!in.contains(name))
            return;

        auto &entry = in[name];

        if (entry.contains("color")) {
            auto &color = entry["color"];

            if (color.is_array()) {
                modifier.color = ImVec4(
                    color[0].get<crude_json::number>(),
                    color[1].get<crude_json::number>(),
                    color[2].get<crude_json::number>(),
                    color[3].get<crude_json::number>()
                );
            }
        }

        modifier.input.Reset();

        if (entry.contains("input")) {
            InputAssignment tmp;
            if (tmp.FromJSON(entry["input"], nodeFromId))
                modifier.input = tmp;
        }
    };

    deserializeModifier("mod1", mod1);
    deserializeModifier("mod2", mod2);

    // Key bindings
    keybinds.clear();

    if (in.contains("keybinds") && in["keybinds"].is_array()) {
        for (auto &entry : in["keybinds"].get<crude_json::array>()) {
            KeyBinding kb;

            kb.bind.key = std::stoi(entry["key"].get<std::string>());
            kb.bind.ctrl = entry["ctrl"].get<bool>();
            kb.bind.alt = entry["alt"].get<bool>();
            kb.bind.shift = entry["shift"].get<bool>();
            kb.modifier = (Modifier)std::stoi(entry["modifier"].get<std::string>());
            kb.hold = entry["hold"].get<bool>();

            if (entry.contains("input")) {
                InputAssignment tmp;
                if (tmp.FromJSON(entry["input"], nodeFromId))
                    kb.input = tmp;
            }

            keybinds.push_back(std::move(kb));
        }
    }


    return true;
}
void InputDetector::AxisCandidate::Update(NodeJoystick *js, int best, int ax) {
    if (found || best <= DETECT_RANGE) return;

    const auto now = std::chrono::steady_clock::now();

    if (jsnode != js || axis != ax) {
        // Another axis must do strictly better to take over
        if (best <= bestRange) return;

        jsnode = js;
        axis = ax;
        when = now;
    } else if (now - when >= std::chrono::milliseconds(DETECT_TIME_MS)) {
        found = true;
    }

    bestRange = best;
}

void InputDetector::Reset() {
    detectedButton.reset();
    detectedHat.reset();
    detectedAxis.reset();
    bestCandidate.Reset();
    axisRanges.clear();
    previous.clear();

    // Take a fresh baseline from the current stick positions
    for (Node *node : nodes) {
        auto *jsnode = dynamic_cast<NodeJoystick *>(node);
        if (!jsnode || !jsnode->IsAttached()) continue;

        auto state = jsnode->GetJoystick()->GetState();

        auto &snap = previous[jsnode];
        snap.buttons.assign(state->btns.begin(), state->btns.end());
        snap.buttonHats.assign(state->hats.begin(), state->hats.end());
        snap.hats = snap.buttonHats;

        // Axes already beyond a threshold at the start can't be detected as pressed
        // until they come back, same as buttons held down when the detection starts
        snap.axisHigh.clear();
        snap.axisLow.clear();
        for (auto val : state->axis) {
            snap.axisHigh.push_back(val >  AXIS_BTN_ON);
            snap.axisLow.push_back (val < -AXIS_BTN_ON);
        }

        auto &ranges = axisRanges[jsnode];
        for (auto val : state->axis)
            ranges.emplace_back(val);
    }
}

void InputDetector::Reset(const std::vector<std::unique_ptr<Node>> &n) {
    nodes.clear();
    for(auto &node: n) {
        NodeJoystick *jsnode = dynamic_cast<NodeJoystick *>(node.get());
        if(jsnode && jsnode->IsAttached()) {
            jsnode->enabled = true;
            nodes.push_back(jsnode);
        }
    }
    Reset();
}

std::optional<ButtonAssignment> InputDetector::DetectButton()
{
    if(detectedButton) return detectedButton;

    for(auto &[jsnode, snap] : previous) {
        if(!jsnode->IsAttached()) continue;

        jsnode->enabled = true;
        auto jstate = jsnode->GetJoystick()->GetState();

        for(size_t i = 0; i < snap.buttons.size() && i < jstate->btns.size(); ++i) {
            const bool pressed = jstate->btns[i];
            const bool wasPressed = snap.buttons[i];
            snap.buttons[i] = pressed;

            if (pressed && !wasPressed) {
                detectedButton = ButtonAssignment{jsnode, static_cast<int>(i)};
                return detectedButton;
            }
        }

        for(size_t i = 0; i < snap.buttonHats.size() && i < jstate->hats.size(); ++i) {
            const Pin::hat val = jstate->hats[i];
            const Pin::hat old = snap.buttonHats[i];
            snap.buttonHats[i] = val;

            // Diagonals are not allowed
            const bool cardinal = val == Pin::hat::UP || val == Pin::hat::DOWN
                               || val == Pin::hat::LEFT || val == Pin::hat::RIGHT;

            if (cardinal && old == Pin::hat::CENTERED) {
                detectedButton = ButtonAssignment{ jsnode, ButtonAssignment::HatButton{static_cast<int>(i), val}};
                return detectedButton;
            }
        }

        const size_t naxes = std::min({ snap.axisHigh.size(), snap.axisLow.size(), jstate->axis.size() });
        for(size_t i = 0; i < naxes; ++i) {
            const int val = jstate->axis[i];
            bool edgeHigh = false, edgeLow = false;

            if(!snap.axisHigh[i] && val > AXIS_BTN_ON) {
                snap.axisHigh[i] = true;
                edgeHigh = true;
            } else if(snap.axisHigh[i] && val < AXIS_BTN_OFF) {
                snap.axisHigh[i] = false;
            }

            if(!snap.axisLow[i] && val < -AXIS_BTN_ON) {
                snap.axisLow[i] = true; edgeLow = true;
            } else if(snap.axisLow[i] && val > -AXIS_BTN_OFF) {
                snap.axisLow[i] = false;
            }

            if(edgeHigh || edgeLow) {
                detectedButton = ButtonAssignment{ jsnode, ButtonAssignment::AxisButton{static_cast<int>(i), edgeHigh } };
                return detectedButton;
            }
        }
    }

    return std::nullopt;
}

std::optional<HatAssignment> InputDetector::DetectHat()
{
    if(detectedHat) return detectedHat;

    for(auto &[jsnode, snap] : previous) {
        if(!jsnode->IsAttached()) continue;

        jsnode->enabled = true;
        auto jstate = jsnode->GetJoystick()->GetState();

        for(size_t i = 0; i < snap.hats.size() && i < jstate->hats.size(); ++i) {
            const Pin::hat val = jstate->hats[i];
            const Pin::hat old = snap.hats[i];
            snap.hats[i] = val;

            if(val != Pin::hat::CENTERED && old == Pin::hat::CENTERED) {
                detectedHat = HatAssignment{jsnode, static_cast<int>(i), false};
                return detectedHat;
            }
        }
    }

    return std::nullopt;
}

std::optional<AxisAssignment> InputDetector::DetectAxis()
{
    if(detectedAxis) return detectedAxis;

    for(auto &[jsnode, ranges]: axisRanges) {
        if(jsnode->IsAttached()) {
            Joystick *joy = jsnode->GetJoystick();
            assert(joy);
            auto jstate = joy->GetState();
            int idx = 0;
            for(auto val: jstate->axis) {
                int idxAxis = idx++;
                int range = ranges[idxAxis].Update(val);
                bestCandidate.Update(jsnode, range, idxAxis);
            }
        }
    }

    if(bestCandidate.Found()) {
        detectedAxis = {bestCandidate.jsnode, bestCandidate.axis };
        return detectedAxis;
    }
    return std::nullopt;
}

WizardConfig::ActionBinding *GraphWizard::GetLegacyAction(const char *pinName)
{
    for(auto &binding: wcfg.actions) {
        if(binding.action.nodeType == NodeTraits<NodeLegacyControls>::TypeName && binding.action.pinName == pinName) {
            return &binding;
        }
    }
    return NULL;
}

bool GraphWizard::AssignButton(const char *str_id, InputAssignment &assignment)
{
    if(!assignment.IsButton() && assignment.IsAssigned()) {
        assignment.Reset();
    }

    ImGuiID id = ImGui::GetID(str_id);
    bool changed = false;

    ImGui::PushID(str_id);

    if(assignActiveId == id) {
        ImGui::ProgressBar(-1.0f * (float)ImGui::GetTime(), ImVec2(-FLT_MIN,0.0f), "Press a button...");
        if(ImGui::IsItemHovered())
            ImGui::SetTooltip("Press a button, push a hat direction or push an axis to one end");

        if(ImGui::IsKeyPressed(ImGuiKey_Escape))
            assignActiveId = 0;
        else if(auto detected = detector.DetectButton()) {
            assignment = *detected;
            assignActiveId = 0;
            changed = true;
        }
    } else if(assignment.IsAssigned()) {
        ButtonAssignment &ba = assignment.As<ButtonAssignment>();

        if(std::holds_alternative<ButtonAssignment::HatButton>(ba.button)) {
            ButtonAssignment::HatButton &hb = std::get<ButtonAssignment::HatButton>(ba.button);
            Pin *pin = ba.jsnode->PinFromHat(hb.hat);
            const char *hatdirections[] = {
                "",
                ICON_FA_ARROW_UP,
                ICON_FA_ARROW_RIGHT,
                "",
                ICON_FA_ARROW_DOWN,
                "",
                "",
                "",
                ICON_FA_ARROW_LEFT
            };
            ImGui::Text("%s %s", pin->displayname.c_str(), hatdirections[(int)hb.button]);
        } else if(std::holds_alternative<ButtonAssignment::AxisButton>(ba.button)) {
            ButtonAssignment::AxisButton &ab = std::get<ButtonAssignment::AxisButton>(ba.button);
            Pin *pin = ba.jsnode->PinFromAxis(ab.axis);
            ImGui::Text("%s (%s)", pin ? pin->displayname.c_str() : "?", ab.high ? "+" : "-");
        } else {
            Pin *pin = ba.jsnode->PinFromButton(std::get<int>(ba.button));
            ImGui::TextUnformatted(pin->displayname.c_str());
        }

        float buttonWidth = ImGui::GetFrameHeight();
        float rightEdge = ImGui::GetCursorPosX() + ImGui::GetContentRegionAvail().x;

        ImGui::SameLine();
        ImGui::SetCursorPosX(rightEdge - buttonWidth);

        ImGui::PushStyleColor(ImGuiCol_Button,        ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_ButtonActive,  ImVec4(0, 0, 0, 0));
        ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 0.0f);
        if(ImGui::SmallButton(ICON_FA_TRASH_CAN)) {
            assignment.Reset();
            changed = true;
        }
        ImGui::PopStyleVar();
        ImGui::PopStyleColor(3);
        if(ImGui::IsItemHovered()) {
            ImGui::SetTooltip("Clear assignment");
        }
    } else {
        if(ImGui::Button("Assign button...", ImVec2(-FLT_MIN,0.0f))) {
            detector.Reset();
            assignActiveId = id;
        }
    }

    ImGui::PopID();

    return changed;
}

bool GraphWizard::AssignHat(const char *str_id, InputAssignment &assignment)
{
    if(!assignment.IsHat() && assignment.IsAssigned()) {
        assignment.Reset();
    }

    ImGuiID id = ImGui::GetID(str_id);
    bool changed = false;

    ImGui::PushID(str_id);

    if(assignActiveId == id) {
        ImGui::ProgressBar(-1.0f * (float)ImGui::GetTime(), ImVec2(-FLT_MIN,0.0f), "Press hat button...");

        if(ImGui::IsKeyPressed(ImGuiKey_Escape))
            assignActiveId = 0;
        else if(auto detected = detector.DetectHat()) {
            assignment = *detected;
            assignActiveId = 0;
            changed = true;
        }
    } else if(assignment.IsAssigned()) {
        HatAssignment &ba = assignment.As<HatAssignment>();

        Pin *pin = ba.jsnode->PinFromHat(ba.hat);
        ImGui::TextUnformatted(pin->displayname.c_str());

        float buttonWidth = ImGui::GetFrameHeight();
        float rightEdge = ImGui::GetCursorPosX() + ImGui::GetContentRegionAvail().x;

        ImGui::SameLine();
        ImGui::SetCursorPosX(rightEdge - buttonWidth);

        ImGui::PushStyleColor(ImGuiCol_Button,        ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_ButtonActive,  ImVec4(0, 0, 0, 0));
        ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 0.0f);
        if(ImGui::SmallButton(ICON_FA_TRASH_CAN)) {
            assignment.Reset();
            changed = true;
        }
        ImGui::PopStyleVar();
        ImGui::PopStyleColor(3);
        if(ImGui::IsItemHovered()) {
            ImGui::SetTooltip("Clear assignment");
        }
    } else {
        if(ImGui::Button("Assign hat...", ImVec2(-FLT_MIN,0.0f))) {
            detector.Reset();
            assignActiveId = id;
        }
    }

    ImGui::PopID();

    return changed;
}

bool GraphWizard::AssignAxis(const char *str_id, InputAssignment &assignment)
{
    if(!assignment.IsAxis() && assignment.IsAssigned()) {
        assignment.Reset();
    }

    ImGuiID id = ImGui::GetID(str_id);
    bool changed = false;

    ImGui::PushID(str_id);

    if(assignActiveId == id) {
        ImGui::ProgressBar(-1.0f * (float)ImGui::GetTime(), ImVec2(-FLT_MIN,0.0f), "Move an axis...");

        if(ImGui::IsKeyPressed(ImGuiKey_Escape))
            assignActiveId = 0;
        else if(auto detected = detector.DetectAxis()) {
            assignment = *detected;
            detector.Reset();
            assignActiveId = 0;
            changed = true;
        }
    } else if(assignment.IsAssigned()) {
        AxisAssignment &aa = assignment.As<AxisAssignment>();

        Pin *pin = aa.jsnode->PinFromAxis(aa.axis);
        ImGui::TextUnformatted(pin->displayname.c_str());

        float pad = ImGui::GetStyle().FramePadding.x * 2.0f;
        float wrenchWidth = ImGui::CalcTextSize(ICON_FA_WRENCH).x + pad;
        float trashWidth  = ImGui::CalcTextSize(ICON_FA_TRASH_CAN).x + pad;
        float buttonsWidth = wrenchWidth + trashWidth;
        float rightEdge = ImGui::GetCursorPosX() + ImGui::GetContentRegionAvail().x;

        ImGui::SameLine();
        ImGui::SetCursorPosX(rightEdge - buttonsWidth);

        ImGui::PushStyleColor(ImGuiCol_Button,        ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_ButtonActive,  ImVec4(0, 0, 0, 0));
        ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 0.0f);
        ImGui::BeginDisabled(!aa.jsnode->IsAttached());
        if (ImGui::SmallButton(ICON_FA_WRENCH)) {
            ImGui::OpenPopup("Calibration");
        }
        ImGui::EndDisabled();
        if(ImGui::IsItemHovered()) {
            ImGui::SetTooltip("Configure axis");
        }
        if (ImGui::BeginPopup("Calibration")) {
            Joystick *joy = aa.jsnode->GetJoystick();
            auto *jstate = joy->GetState();
            auto normalize = [](int v) { return  v < 0 ? v / 32768.0f : v / 32767.0f; };
            float rawVal = normalize(jstate->axis[aa.axis]);
            Pin *pin = aa.jsnode->PinFromAxis(aa.axis);
            
            NodeJoystick::TransferFunctionEditor(ImVec2(320,320), "Calibration", &pin->context, rawVal, true);
            ImGui::EndPopup();
        }
        ImGui::SameLine(0,0);
        if(ImGui::SmallButton(ICON_FA_TRASH_CAN)) {
            assignment.Reset();
            changed = true;
        }
        ImGui::PopStyleVar();
        ImGui::PopStyleColor(3);
        if(ImGui::IsItemHovered()) {
            ImGui::SetTooltip("Clear assignment");
        }
    } else {
        if(ImGui::Button("Assign axis...", ImVec2(-FLT_MIN,0.0f))) {
            detector.Reset();
            assignment.Reset();
            assignActiveId = id;
        }
    }

    ImGui::PopID();

    return changed;
}

static bool TableCombo(const char* id, const char* preview)
{
    ImGui::SetNextItemWidth(-FLT_MIN);
    return ImGui::BeginCombo(id, preview, ImGuiComboFlags_NoArrowButton);
}

static float DrawStripedBox(
    ImDrawList* dl,
    ImVec2 p,
    float height,
    const char* label,
    const ImVec4& mod1Color,
    const ImVec4& mod2Color)
{
    const ImVec2 textSize = ImGui::CalcTextSize(label);
    const float padding = ImGui::GetStyle().FramePadding.x;
    const float width = textSize.x + padding * 2.0f;

    // Clip a polygon against x - y >= boundary or x - y <= boundary.
    auto clipPolygon = [p](std::vector<ImVec2> poly,
                          float boundary,
                          bool keepGreater)
    {
        std::vector<ImVec2> result;

        if (poly.empty())
            return result;

        auto distance = [boundary, keepGreater, p](ImVec2 v) {
            float d = (v.x - p.x) + (v.y - p.y) - boundary;
            return keepGreater ? d : -d;
        };

        ImVec2 a = poly.back();
        float da = distance(a);

        for (const ImVec2& b : poly) {
            float db = distance(b);

            if ((da >= 0.0f) != (db >= 0.0f)) {
                float t = da / (da - db);

                result.emplace_back(
                    a.x + (b.x - a.x) * t,
                    a.y + (b.y - a.y) * t);
            }

            if (db >= 0.0f)
                result.push_back(b);

            a = b;
            da = db;
        }

        return result;
    };

    // The rectangle's x-y range is [-height, width].
    // Divide that range into three equal diagonal bands.
    const float minValue = 0.0f;
    const float maxValue = width + height;
    const float bandWidth = (maxValue - minValue) / 3.0f;

    const float rounding = std::min(ImGui::GetStyle().FrameRounding, height * 0.5f);

    std::vector<ImVec2> rect;

    auto addArc = [&](ImVec2 center, float a0, float a1) {
        constexpr int segments = 6;

        for (int i = 0; i <= segments; ++i) {
            float a = a0 + (a1 - a0) * (float)i / segments;

            rect.emplace_back(
                center.x + cosf(a) * rounding,
                center.y + sinf(a) * rounding);
        }
    };

    const float pi = PI;

    addArc(ImVec2(p.x + width - rounding, p.y + rounding), -pi * 0.5f, 0.0f);
    addArc(ImVec2(p.x + width - rounding, p.y + height - rounding), 0.0f, pi * 0.5f);
    addArc(ImVec2(p.x + rounding, p.y + height - rounding), pi * 0.5f, pi);
    addArc(ImVec2(p.x + rounding, p.y + rounding), pi, pi * 1.5f);

    auto drawBand = [&](int index, ImU32 color) {
        float lo = minValue + bandWidth * index;
        float hi = lo + bandWidth;

        auto poly = clipPolygon(rect, lo, true);
        poly = clipPolygon(poly, hi, false);

        if (poly.size() >= 3)
            dl->AddConvexPolyFilled(poly.data(), static_cast<int>(poly.size()), color);
    };

    drawBand(0, ImGui::GetColorU32(mod1Color));
    drawBand(2, ImGui::GetColorU32(mod2Color));

    const ImVec2 textPos(p.x + (width - textSize.x) * 0.5f, p.y + (height - textSize.y) * 0.5f);
    dl->AddText(textPos, ImGui::GetColorU32(ImGuiCol_Text), label);

    return width;
}


static float DrawBox(ImDrawList* dl, ImVec2 p, float height, const ImVec4& color, const char* text) {
    constexpr float paddingX = 5.0f;

    ImVec2 textSize = ImGui::CalcTextSize(text);
    float width = textSize.x + paddingX * 2.0f;

    ImVec2 max(p.x + width, p.y + height);

    float rounding = ImGui::GetStyle().FrameRounding;

    dl->AddRectFilled(p, max, ImGui::GetColorU32(color), rounding);

    ImVec2 textPos(p.x + (width - textSize.x) * 0.5f, p.y + (height - textSize.y) * 0.5f);

    dl->AddText(textPos, ImGui::GetColorU32(ImGuiCol_Text), text);

    return width;
};

void GraphWizard::DrawModifier(WizardConfig::Modifier value, ImVec2 min, ImVec2 max) {
    constexpr float paddingX = 5.0f;

    float size = ImGui::GetTextLineHeight();
    float gap = 4.0f;
    float plusWidth = ImGui::CalcTextSize("+").x;

    float noneWidth = ImGui::CalcTextSize("None").x + paddingX * 2.0f;
    float mod1Width = ImGui::CalcTextSize("Mod1").x + paddingX * 2.0f;
    float mod2Width = ImGui::CalcTextSize("Mod2").x + paddingX * 2.0f;
    float anyWidth  = ImGui::CalcTextSize("Any").x  + paddingX * 2.0f;

    float width = 0.0f;

    switch (value) {
        case WizardConfig::Modifier::None:
            width = noneWidth;
            break;
        case WizardConfig::Modifier::Mod1:
            width = mod1Width;
            break;
        case WizardConfig::Modifier::Mod2:
            width = mod2Width;
            break;
        case WizardConfig::Modifier::Mod12:
        case WizardConfig::Modifier::Mod1then2:
        case WizardConfig::Modifier::Mod2then1:
            width = mod1Width + mod2Width + plusWidth + gap * 2.0f;
            break;
        case WizardConfig::Modifier::Any:
            width = anyWidth;
            break;
    }

    float x = min.x + (max.x - min.x - width) * 0.5f;
    float y = min.y + (max.y - min.y - size) * 0.5f;

    ImDrawList* dl = ImGui::GetWindowDrawList();

    if (value == WizardConfig::Modifier::None) {
        DrawBox(dl, ImVec2(x, y), size, ImVec4(0, 0, 0, 0), "None");
    }

    if (value == WizardConfig::Modifier::Mod1 || value == WizardConfig::Modifier::Mod12 || value == WizardConfig::Modifier::Mod1then2 || value == WizardConfig::Modifier::Mod2then1) {
        float w = DrawBox(dl, ImVec2(x, y), size, wcfg.mod1.color, "Mod1");
        x += w;
    }

    if (value == WizardConfig::Modifier::Mod12) {
        dl->AddText(ImVec2(x + gap, y), ImGui::GetColorU32(ImGuiCol_Text), "+");
        x += gap + plusWidth + gap;
    }
    if (value == WizardConfig::Modifier::Mod1then2) {
        dl->AddText(ImVec2(x + gap, y), ImGui::GetColorU32(ImGuiCol_Text), ">");
        x += gap + plusWidth + gap;
    }
    if (value == WizardConfig::Modifier::Mod2then1) {
        dl->AddText(ImVec2(x + gap, y), ImGui::GetColorU32(ImGuiCol_Text), "<");
        x += gap + plusWidth + gap;
    }

    if (value == WizardConfig::Modifier::Mod2 || value == WizardConfig::Modifier::Mod12 || value == WizardConfig::Modifier::Mod1then2 || value == WizardConfig::Modifier::Mod2then1) {
        DrawBox(dl, ImVec2(x, y), size, wcfg.mod2.color, "Mod2");
    }
    if (value == WizardConfig::Modifier::Any) {
        DrawStripedBox(dl, ImVec2(x, y), size, "Any", wcfg.mod1.color, wcfg.mod2.color);
    }
}

static void DrawModifier(const char *label, const WizardConfig::ModifierBinding *mod)
{
    constexpr float paddingX = 8.0f;
    constexpr float paddingY = 4.0f;

    ImVec2 textSize = ImGui::CalcTextSize(label);

    ImVec2 buttonSize(textSize.x + paddingX * 2.0f, textSize.y + paddingY * 2.0f);

    ImGui::ColorButton("##Color", mod->color, ImGuiColorEditFlags_NoTooltip | ImGuiColorEditFlags_NoBorder, buttonSize);

    if (ImGui::IsItemClicked())
        ImGui::OpenPopup("ColorPicker");

    if (ImGui::BeginPopup("ColorPicker")) {
        ImGui::ColorPicker3("##Picker", (float*)&mod->color, ImGuiColorEditFlags_PickerHueBar | ImGuiColorEditFlags_NoSidePreview | ImGuiColorEditFlags_NoInputs | ImGuiColorEditFlags_NoAlpha);
        ImGui::EndPopup();
    }

    ImVec2 min = ImGui::GetItemRectMin();
    ImVec2 max = ImGui::GetItemRectMax();
    ImVec2 textPos(
        min.x + (max.x - min.x - textSize.x) * 0.5f,
        min.y + (max.y - min.y - textSize.y) * 0.5f
    );

    ImGui::GetWindowDrawList()->AddText(textPos, ImGui::GetColorU32(ImGuiCol_Text), label);
}
static bool CenteredCheckbox(const char *id, bool *value)
{
    // A checkbox without a visible label is a square of frame height
    const float offset = (ImGui::GetContentRegionAvail().x - ImGui::GetFrameHeight()) * 0.5f;
    if (offset > 0.0f)
        ImGui::SetCursorPosX(ImGui::GetCursorPosX() + offset);

    return ImGui::Checkbox(id, value);
}
static bool CenteredButton(const char *label)
{
    // A checkbox without a visible label is a square of frame height
    const float offset = (ImGui::GetContentRegionAvail().x - ImGui::CalcTextSize(label).x) * 0.5f;
    if (offset > 0.0f)
        ImGui::SetCursorPosX(ImGui::GetCursorPosX() + offset);

    return ImGui::Button(label);
}

void GraphWizard::ModifierCombo(WizardConfig::Modifier &modifier)
{
    if (TableCombo("##Modifier", " ")) {
        for (int j = 0; j < 7; ++j) {
            ImGui::PushID(j);

            if (ImGui::Selectable("##Modifier", modifier == (WizardConfig::Modifier)j, 0, ImVec2(0, ImGui::GetTextLineHeightWithSpacing()))) {
                modifier = (WizardConfig::Modifier)j;
            }

            DrawModifier((WizardConfig::Modifier)j, ImGui::GetItemRectMin(), ImGui::GetItemRectMax());

            if (modifier == (WizardConfig::Modifier)j)
                ImGui::SetItemDefaultFocus();

            ImGui::PopID();
        }

        ImGui::EndCombo();
    }

    DrawModifier(modifier, ImGui::GetItemRectMin(), ImGui::GetItemRectMax());
}

void GraphWizard::DrawModifierList()
{
    ImGuiTableFlags tflags = ImGuiTableFlags_Resizable | ImGuiTableFlags_RowBg | ImGuiTableFlags_BordersOuter | ImGuiTableFlags_BordersV;

    ImGui::SeparatorText("Action modifiers");

    if (ImGui::BeginTable("ModifiersTable", 3, tflags)) {
        ImGui::TableSetupColumn("Modifier", ImGuiTableColumnFlags_WidthFixed, 100.0f);
        ImGui::TableSetupColumn("Button", ImGuiTableColumnFlags_WidthFixed, 100.0f);
        ImGui::TableSetupColumn("Controller", ImGuiTableColumnFlags_WidthStretch);

        ImGui::TableHeadersRow();

        int id = 0;
        for (auto* mod : { &wcfg.mod1, &wcfg.mod2 }) {
            ImGui::PushID(id);

            ImGui::TableNextRow();
            ImGui::TableSetColumnIndex(0);
            ::DrawModifier(id == 0 ? "Mod1" : "Mod2", mod);

            ImGui::TableSetColumnIndex(1);
            AssignButton("##assign", mod->input);

            ImGui::TableSetColumnIndex(2);
            ImGui::TextUnformatted(mod->input.GetControllerName());

            ImGui::PopID();
            ++id;
        }

        ImGui::EndTable();
    }
}

void GraphWizard::DrawActionMappings(ControllerGraph *graph)
{
    ImGuiTableFlags tflags = ImGuiTableFlags_Resizable | ImGuiTableFlags_RowBg | ImGuiTableFlags_BordersOuter | ImGuiTableFlags_BordersV;

    ImGui::SeparatorText("Actions mapping");

    if (ImGui::BeginTable("ActionsTable", 9, tflags)) {
        ImGui::TableSetupColumn("Modifier", ImGuiTableColumnFlags_WidthFixed, 110.0f);
        ImGui::TableSetupColumn("Mode", ImGuiTableColumnFlags_WidthStretch);
        ImGui::TableSetupColumn("Action group", ImGuiTableColumnFlags_WidthStretch);
        ImGui::TableSetupColumn("Action", ImGuiTableColumnFlags_WidthStretch);
        ImGui::TableSetupColumn("Control", ImGuiTableColumnFlags_WidthFixed, 110.0f);
        ImGui::TableSetupColumn("Hold", ImGuiTableColumnFlags_WidthFixed, 20.f);
        ImGui::TableSetupColumn("Invert", ImGuiTableColumnFlags_WidthFixed, 20.f);
        ImGui::TableSetupColumn("Controller", ImGuiTableColumnFlags_WidthFixed);
        ImGui::TableSetupColumn("Delete", ImGuiTableColumnFlags_WidthFixed, 30.0f);

        ImGui::TableHeadersRow();

        // Always keep an "empty" entry at the end of the table
        if (wcfg.actions.empty() || !wcfg.actions.back().IsEmpty())
            wcfg.actions.emplace_back();

        auto &actionsMap = graph->GetActionsMap();
        for (size_t i = 0; i < wcfg.actions.size(); ) {
            auto &binding = wcfg.actions[i];

            ImGui::PushID(i);
            ImGui::TableNextRow();

            // Modifier
            ImGui::TableSetColumnIndex(0);
            ModifierCombo(binding.modifier);

            // Mode condition (optional): the binding only applies while the selected mode output is active
            ImGui::TableSetColumnIndex(1);
            {
                auto &modesMap = graph->GetModesMap();
                const bool hasCondition = !binding.condition.nodeType.empty() && !binding.condition.pinName.empty();
                const std::string preview = hasCondition
                    ? ConditionName(graph, binding.condition.nodeType, binding.condition.pinName)
                    : std::string("Always");

                if (TableCombo("##Mode", preview.c_str())) {
                    if (ImGui::Selectable("Always", !hasCondition)) {
                        binding.condition.nodeType.clear();
                        binding.condition.pinName.clear();
                    }

                    for (auto &[group, modes] : modesMap) {
                        ImGui::SeparatorText(graph->GetActionNode(group)->displayname.c_str());
                        for (auto &mode : modes) {
                            const bool selected = binding.condition.nodeType == group
                                               && binding.condition.pinName == mode.stablename;
                            const std::string label = mode.displayname + "##" + group + "/" + mode.stablename;
                            if (ImGui::Selectable(label.c_str(), selected)) {
                                binding.condition.nodeType = group;
                                binding.condition.pinName = mode.stablename;
                            }
                        }
                    }

                    ImGui::EndCombo();
                }
            }

            // Action group
            ImGui::TableSetColumnIndex(2);
            const auto nodeName = [this, graph](const std::string& type) {
                return graph->GetActionNode(type)->displayname.c_str();
            };

            const char* groupPreview = binding.action.nodeType.empty() ? "Select group..." : nodeName(binding.action.nodeType);

            if (TableCombo("##Group", groupPreview)) {
                for (auto &[group, actions] : actionsMap) {
                    if (ImGui::Selectable(nodeName(group), binding.action.nodeType == group)) {
                        binding.action.nodeType = group;
                        binding.action.pinName.clear();
                    }
                }

                ImGui::EndCombo();
            }

            // Action
            ImGui::TableSetColumnIndex(3);
            Pin::type pinType = Pin::type::Any; // Used in the next column

            auto groupIt = actionsMap.find(binding.action.nodeType);
            if (groupIt != actionsMap.end()) {
                auto &groupActions = groupIt->second;

                // binding uses a stable pinName. Recover the display name
                // and take that opportunity to get the pin type for the action as well
                const char *displayname = binding.action.pinName.c_str();
                for (auto &action : groupActions) {
                    if(action.stablename == binding.action.pinName) {
                        displayname = action.displayname.c_str();
                        pinType = action.type;
                        break;
                    }
                }

                const char* actionPreview = binding.action.pinName.empty() ? "Select action..." : displayname;

                if (TableCombo("##Action", actionPreview)) {
                    for (auto &action : groupActions) {
                        if (ImGui::Selectable(action.displayname.c_str(), binding.action.pinName == action.stablename)) {
                            binding.action.pinName = action.stablename;
                        }
                    }

                    ImGui::EndCombo();
                }
            } else {
                ImGui::BeginDisabled();

                if (TableCombo("##Action", "Select action..."))
                    ImGui::EndCombo();

                ImGui::EndDisabled();
            }

            // Assignment
            ImGui::TableSetColumnIndex(4);
            auto namer = [graph](const WizardConfig::ActionBinding &b) { return ActionName(graph, b); };
//            ConflictIcon(WizardConflicts::Describe(wcfg, binding.input, namer));

            switch(pinType) {
                case Pin::type::Button:
                case Pin::type::ButtonPressed:
                case Pin::type::ButtonReleased:
                    AssignButton("##Button", binding.input);
                    break;
                case Pin::type::Hat:
                    AssignHat("##Hat", binding.input);
                    break;
                case Pin::type::Axis:
                    AssignAxis("##Axis", binding.input);
                    break;
                case Pin::type::Any:
                    // Do nothing here, we use Any when no action is selected
                    break;
            }

            // Hold
            ImGui::TableSetColumnIndex(5);
            ImGui::BeginDisabled(binding.modifier == WizardConfig::Modifier::Any);
            CenteredCheckbox("##Hold", &binding.hold);
            ImGui::EndDisabled();

            // Invert
            ImGui::TableSetColumnIndex(6);
            CenteredCheckbox("##Invert", &binding.invert);

            // Controller name
            ImGui::TableSetColumnIndex(7);
            ImGui::TextUnformatted(binding.input.GetControllerName());

            // Deletion
            ImGui::TableSetColumnIndex(8);

            if (ImGui::SmallButton(ICON_FA_TRASH_CAN)) {
                wcfg.actions.erase(wcfg.actions.begin() + i);
            } else {
                i++;
            }

            ImGui::PopID();
        }

        ImGui::EndTable();
    }
}

void GraphWizard::DrawKeyBindings(ControllerGraph *graph)
{
    ImGuiTableFlags tflags = ImGuiTableFlags_Resizable | ImGuiTableFlags_RowBg | ImGuiTableFlags_BordersOuter | ImGuiTableFlags_BordersV;

    auto isEmptyKeybind = [](const WizardConfig::KeyBinding& kb) {
        return kb.bind.key == 0
            && !kb.bind.alt
            && !kb.bind.shift
            && !kb.bind.ctrl
            && !kb.input.IsAssigned()
            && kb.modifier == WizardConfig::Modifier::None
            && !kb.hold;
    };

    ImGui::SeparatorText("Key bindings");

    if (ImGui::BeginTable("KeyBindsTable", 6, tflags)) {

        ImGui::TableSetupColumn("Modifier", ImGuiTableColumnFlags_WidthFixed, 110.0f);
        ImGui::TableSetupColumn("Key", ImGuiTableColumnFlags_WidthStretch);
        ImGui::TableSetupColumn("Button", ImGuiTableColumnFlags_WidthFixed, 110.0f);
        ImGui::TableSetupColumn("Hold", ImGuiTableColumnFlags_WidthStretch);
        ImGui::TableSetupColumn("Controller", ImGuiTableColumnFlags_WidthFixed);
        ImGui::TableSetupColumn("Delete", ImGuiTableColumnFlags_WidthFixed, 30.0f);

        ImGui::TableHeadersRow();

        // Always keep an "empty" entry at the end of the table
        if (wcfg.keybinds.empty() || !isEmptyKeybind(wcfg.keybinds.back()))
            wcfg.keybinds.emplace_back();

        int id = 0;
        const Keymap &keymap = g_pOrbiter->keymap;
        for (size_t i = 0; i < wcfg.keybinds.size(); ) {
            auto &keybind = wcfg.keybinds[i];
            ImGui::PushID(id);
            ImGui::TableNextRow();

            // Modifier
            ImGui::TableSetColumnIndex(0);
            ModifierCombo(keybind.modifier);

            // Key
            ImGui::TableSetColumnIndex(1);
            WORD key = (WORD)(keybind.bind.key);
            char buf[32];
            keymap.PrintStr(buf, key);

            ImGui::SetNextItemWidth(60);
            if(ImGui::InputText("##keybind",buf, 32)) {
                uint16_t val;
                if(keymap.ScanStr(buf, val)) {
                    keybind.bind.key = (int)val;
                }
            }
            ImGui::SameLine();
            ImGui::Checkbox("Ctrl", &keybind.bind.ctrl);
            ImGui::SameLine();
            ImGui::Checkbox("Alt", &keybind.bind.alt);
            ImGui::SameLine();
            ImGui::Checkbox("Shift", &keybind.bind.shift);

            // Button
            ImGui::TableSetColumnIndex(2);
            auto namer = [graph](const WizardConfig::ActionBinding &b) { return ActionName(graph, b); };
//            ConflictIcon(WizardConflicts::Describe(wcfg, keybind.input, namer));
            AssignButton("##Button", keybind.input);

            // Hold
            ImGui::TableSetColumnIndex(3);
            ImGui::BeginDisabled(keybind.modifier == WizardConfig::Modifier::Any);
            CenteredCheckbox("##Hold", &keybind.hold);
            ImGui::EndDisabled();

            // Controller name
            ImGui::TableSetColumnIndex(4);
            ImGui::TextUnformatted(keybind.input.GetControllerName());

            // Deletion
            ImGui::TableSetColumnIndex(5);
            if (ImGui::SmallButton(ICON_FA_TRASH_CAN)) {
                wcfg.keybinds.erase(wcfg.keybinds.begin() + i);
            } else {
                ++i;
            }

            ImGui::PopID();

            ++id;
        }

        ImGui::EndTable();
    }
}

void GraphWizard::DrawWizardActions(ControllerGraph *graph)
{
    DrawModifierList();
    
    // Make tables compact and combos look like in a sheet editor
    ImGui::PushStyleVar(ImGuiStyleVar_CellPadding, ImVec2(0.0f, 0.0f));

    DrawActionMappings(graph);
    DrawKeyBindings(graph);

    ImGui::PopStyleVar(1);
}

static void DrawPinName(Pin *pin)
{
    char name[128];
    snprintf(name, sizeof(name), "%s", pin->displayname.c_str());

    ImGui::SetNextItemWidth(-FLT_MIN);
    if (ImGui::InputText("##Name", name, sizeof(name))) {
        pin->displayname = name;
    }
}

static void DrawAxisMeter(float value)
{
    value = std::clamp(value, -1.0f, 1.0f);

    const float height = 7.0f;
    const float width = ImGui::GetContentRegionAvail().x;
    const ImVec2 pos = ImGui::GetCursorScreenPos();

    ImGui::Dummy(ImVec2(width, height));

    ImDrawList *dl = ImGui::GetWindowDrawList();
    const ImVec2 end(pos.x + width, pos.y + height);
    const float center = pos.x + width * 0.5f;

    dl->AddRectFilled(pos, end, ImGui::GetColorU32(ImGuiCol_FrameBg), ImGui::GetStyle().FrameRounding);

    const float extent = value * width * 0.5f;
    const ImVec2 fillMin(value < 0.0f ? center + extent : center, pos.y);
    const ImVec2 fillMax(value < 0.0f ? center : center + extent, end.y);

    if (value != 0.0f) {
        dl->AddRectFilled(fillMin, fillMax, IM_COL32(40, 180, 80, 255), ImGui::GetStyle().FrameRounding);
    }

    dl->AddLine(ImVec2(center, pos.y - 1.0f), ImVec2(center, end.y + 1.0f), ImGui::GetColorU32(ImGuiCol_TextDisabled));
}

static void DrawControllerSetup(NodeJoystick *jsnode)
{
    if (!jsnode || !jsnode->IsAttached())
        return;

    Joystick *joy = jsnode->GetJoystick();
    auto *state = joy->GetState();

    auto normalize = [](int v) {
        return v < 0 ? v / 32768.0f : v / 32767.0f;
    };

    ImGui::PushID(jsnode->id);

    ImGui::SeparatorText("Axes");
    if (ImGui::BeginTable("AxesTable", 3, ImGuiTableFlags_SizingStretchSame | ImGuiTableFlags_NoPadOuterX)) {
        for (int i = 0; i < (int)state->axis.size(); ++i) {
            Pin *pin = jsnode->PinFromAxis(i);
            if (!pin)
                continue;

            const float raw = normalize(state->axis[i]);
            const float calibrated = NodeJoystick::TransformAxisValue(&pin->context, raw);

            ImGui::TableNextColumn();
            ImGui::PushID(i);

            char name[64];
            snprintf(name, sizeof(name), "%s", pin->displayname.c_str());

            const float wrenchWidth = ImGui::GetFrameHeight();
            ImGui::SetNextItemWidth(ImGui::GetContentRegionAvail().x - wrenchWidth - ImGui::GetStyle().ItemSpacing.x);

            if (ImGui::InputText("##AxisName", name, sizeof(name), ImGuiInputTextFlags_AutoSelectAll))
                pin->displayname = name;

            ImGui::SameLine(0.0f, ImGui::GetStyle().ItemSpacing.x);
            if (ImGui::SmallButton(ICON_FA_WRENCH))
                ImGui::OpenPopup("AxisCalibration");

            if (ImGui::BeginPopup("AxisCalibration")) {
                NodeJoystick::TransferFunctionEditor(ImVec2(320, 320), "Calibration", &pin->context, raw, true);
                ImGui::EndPopup();
            }

            DrawAxisMeter(calibrated);
            ImGui::PopID();
        }
        ImGui::EndTable();
    }

    ImGui::SeparatorText("Buttons");
    if (ImGui::BeginTable("ButtonsTable", 6, ImGuiTableFlags_SizingStretchSame | ImGuiTableFlags_NoPadOuterX)) {
        for (int i = 0; i < (int)state->btns.size(); ++i) {
            Pin *pin = jsnode->PinFromButton(i);
            if (!pin)
                continue;

            ImGui::TableNextColumn();
            ImGui::PushID(i);

            char name[64];
            if (pin->displayname.empty())
                snprintf(name, sizeof(name), "%d", i + 1);
            else
                snprintf(name, sizeof(name), "%s", pin->displayname.c_str());

            const bool pressed = state->btns[i];
            if (pressed) {
                ImGui::PushStyleColor(ImGuiCol_FrameBg, ImVec4(0.10f, 0.55f, 0.18f, 1.0f));
                ImGui::PushStyleColor(ImGuiCol_FrameBgHovered, ImVec4(0.14f, 0.65f, 0.22f, 1.0f));
            }

            ImGui::SetNextItemWidth(-FLT_MIN);
            if (ImGui::InputText("##ButtonName", name, sizeof(name), ImGuiInputTextFlags_AutoSelectAll))
                pin->displayname = name;

            if (pressed)
                ImGui::PopStyleColor(2);

            ImGui::PopID();
        }
        ImGui::EndTable();
    }

    ImGui::SeparatorText("Hats");
    if (ImGui::BeginTable("HatsTable", 6, ImGuiTableFlags_SizingStretchSame | ImGuiTableFlags_NoPadOuterX)) {
        for (int i = 0; i < (int)state->hats.size(); ++i) {
            Pin *pin = jsnode->PinFromHat(i);
            if (!pin)
                continue;

            ImGui::TableNextColumn();
            ImGui::PushID(i);

            char name[64];
            if (pin->displayname.empty())
                snprintf(name, sizeof(name), "%d", i + 1);
            else
                snprintf(name, sizeof(name), "%s", pin->displayname.c_str());

            const bool active = state->hats[i] != Pin::hat::CENTERED;
            if (active) {
                ImGui::PushStyleColor(ImGuiCol_FrameBg, ImVec4(0.10f, 0.55f, 0.18f, 1.0f));
                ImGui::PushStyleColor(ImGuiCol_FrameBgHovered, ImVec4(0.14f, 0.65f, 0.22f, 1.0f));
            }

            ImGui::SetNextItemWidth(-FLT_MIN);
            if (ImGui::InputText("##HatName", name, sizeof(name), ImGuiInputTextFlags_AutoSelectAll))
                pin->displayname = name;

            if (active)
                ImGui::PopStyleColor(2);

            ImGui::PopID();
        }
        ImGui::EndTable();
    }

    ImGui::PopID();
}

static void DrawControllerTab(ControllerGraph *graph) {
    if (ImGui::BeginTabBar("##ControllerTabs")) {
        for (const auto& node : graph->nodes) {
            auto *jsnode = dynamic_cast<NodeJoystick*>(node.get());
            if (!jsnode || !jsnode->IsAttached())
                continue;

            ImGui::PushID(jsnode->id);
            if (ImGui::BeginTabItem(jsnode->displayname.c_str())) {
                ImGui::Text("You can calibrate each axis by clicking the %s icon next to it.", ICON_FA_WRENCH);
                ImGui::Text("It's possible to rename the different inputs to help identifying them later.");
                DrawControllerSetup(jsnode);
                ImGui::EndTabItem();
            }
            ImGui::PopID();
        }
        ImGui::EndTabBar();
    }
}

// Side of two squares placed side by side in the remaining space.
// Also centers the pair horizontally.
static ImVec2 FitDisplays(float reservedHeight)
{
    const ImVec2 avail = ImGui::GetContentRegionAvail();
    const float spacing = ImGui::GetStyle().ItemSpacing.x;

    float side = std::min((avail.x - spacing) * 0.5f, avail.y - reservedHeight);
    side = std::max(side, ImGui::GetFontSize() * 8.0f);   // minimum readable size

    const float offset = (avail.x - (side * 2.0f + spacing)) * 0.5f;
    if (offset > 0.0f)
        ImGui::SetCursorPosX(ImGui::GetCursorPosX() + offset);

    return ImVec2(side, side);
}

static bool DrawEndwizard()
{
    const char *line1 = "This ends the configuration of basic controls for Orbiter";
    const char *line2 = "The next steps are for advanced configuration and can be skipped";

    const ImGuiStyle& style = ImGui::GetStyle();
    ImGui::PushFont(NULL, style.FontSizeBase * 1.5f);

    const ImVec2 avail = ImGui::GetContentRegionAvail();
    const float startX = ImGui::GetCursorPosX();
    const float blockHeight = ImGui::GetTextLineHeightWithSpacing() * 4.0f; // 2 lines + newline + button

    ImGui::SetCursorPosY(ImGui::GetCursorPosY() + std::max(0.0f, (avail.y - blockHeight) * 0.5f));

    auto centeredText = [&](const char *text) {
        const float offset = (avail.x - ImGui::CalcTextSize(text).x) * 0.5f;
        ImGui::SetCursorPosX(startX + std::max(0.0f, offset));
        ImGui::TextUnformatted(text);
    };

    centeredText(line1);
    centeredText(line2);

    ImGui::NewLine();

    bool done = CenteredButton("I'm done");

    ImGui::PopFont();

    return done;
}

bool GraphWizard::DrawWizard(ControllerGraph *graph)
{
    bool hasController = false;
    for(const auto& node : graph->nodes) {
        auto *jsnode = dynamic_cast<NodeJoystick*>(node.get());
        if (jsnode && jsnode->IsAttached()) {
            hasController = true;
            break;
        }
    }

    if(!hasController) {
        const char *title = ICON_FA_TRIANGLE_EXCLAMATION "  No controller detected";
        const char *hint  = "Connect an input device to continue.";

        const ImGuiStyle& style = ImGui::GetStyle();
        ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);

        const ImVec2 avail = ImGui::GetContentRegionAvail();
        const float startX = ImGui::GetCursorPosX();
        const float blockHeight = ImGui::GetTextLineHeightWithSpacing() * 2.0f;

        ImGui::SetCursorPosY(ImGui::GetCursorPosY() + std::max(0.0f, (avail.y - blockHeight) * 0.5f));

        auto centeredText = [&](const char *text) {
            const float offset = (avail.x - ImGui::CalcTextSize(text).x) * 0.5f;
            ImGui::SetCursorPosX(startX + std::max(0.0f, offset));
            ImGui::TextUnformatted(text);
        };

        centeredText(title);
        centeredText(hint);

        ImGui::PopFont();

        assignActiveId = 0;        // cancel any pending detection
        return false;
    }

    const std::vector<std::unique_ptr<Node>> &nodes = graph->nodes;
    auto configureAxis = [this, &nodes](const char *title, const char *axisDetectText, const char *pinName, int axis) {
        auto action = GetLegacyAction(pinName);
        InputAssignment *ia = action ? &action->input : NULL;

        const ImGuiStyle& style = ImGui::GetStyle();

        ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);
        ImGui::SeparatorText(title);
        ImGui::PopFont();
        if(ia && ia->IsAssigned()) {
            AxisAssignment &aa = ia->As<AxisAssignment>();
            if(ImGui::Button("Reset axis assignment")) {
                detector.Reset(nodes);
                ia->Reset();
                return;
            }
            ImGui::SameLine();
            ImGui::Checkbox("Invert axis", &action->invert);

            NodeJoystick *jsnode = aa.jsnode;
            Pin *pin = jsnode->PinFromAxis(aa.axis);
            if(axis == CONFIGURE_ENGINE) {
                ImGui::SameLine();
                if(ImGui::Checkbox("Rescale axis", &pin->context.rescale)) {
                    if(pin->context.rescale) {
                        pin->context.deadzone = 0.0f;
                    }
                }
            }

            if(!jsnode->IsAttached()) {
                detector.Reset(nodes);
                ia->Reset();
                return;
            }

            Joystick *joy = jsnode->GetJoystick();
            auto *jstate = joy->GetState();
            auto normalize = [](int v) { return  v < 0 ? v / 32768.0f : v / 32767.0f; };
            float rawVal = normalize(jstate->axis[aa.axis]);

            float calibratedVal = NodeJoystick::TransformAxisValue(&pin->context, rawVal);
            if(action->invert) calibratedVal = -calibratedVal;

            const ImVec2 ctrlSize = FitDisplays(0.0f);
            switch(axis) {
                case CONFIGURE_PITCH:
                    DrawADI(ctrlSize, calibratedVal, 0.0f, 0.0f);
                    break;
                case CONFIGURE_BANK:
                    DrawADI(ctrlSize, 0.0f, calibratedVal, 0.0f);
                    break;
                case CONFIGURE_YAW:
                    DrawADI(ctrlSize, 0.0f, 0.0f, calibratedVal);
                    break;
                case CONFIGURE_ENGINE:
                    DrawEngineIndicator(ctrlSize, calibratedVal);
                    break;
            }
            ImGui::SameLine();
            NodeJoystick::TransferFunctionEditor(ctrlSize, "Calibration", &pin->context, rawVal, false);
        } else {
            const float side = FitDisplays(0.0f).x;
            ImVec2 size = ImVec2(side * 2.0f + style.ItemSpacing.x, side);
            ImGui::Dummy(size);

            const ImGuiStyle& style = ImGui::GetStyle();
            ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);

            ImVec2 pos = ImGui::GetItemRectMin();
            ImVec2 textSize = ImGui::CalcTextSize(axisDetectText);

            ImGui::GetWindowDrawList()->AddText(pos + (size - textSize) * 0.5f, ImGui::GetColorU32(ImGuiCol_Text), axisDetectText);

            ImGui::PopFont();
            auto detected = detector.DetectAxis();
            if(detected) {
                if(!ia) {
                    WizardConfig::ActionBinding binding;
                    binding.action.nodeType = NodeTraits<NodeLegacyControls>::TypeName;
                    binding.action.pinName = pinName;
                    binding.modifier = WizardConfig::Modifier::Any;
                    binding.input = *detected;
                    binding.hold = false;
                    binding.invert = false;
                    wcfg.AddAction(binding);
                } else {
                    *ia = *detected;
                }
            }
        }
    };

    auto configureCamera = [this, &nodes](const char *title, const char *axisDetectText, const char *hatPinName, const char *altPinName) {
        const ImGuiStyle& style = ImGui::GetStyle();

        auto action = GetLegacyAction(hatPinName);
        InputAssignment *iaHat = action ? &action->input : NULL;
        action = GetLegacyAction(altPinName);
        InputAssignment *iaAltBtn = action ? &action->input : NULL;

        ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);
        ImGui::SeparatorText(title);
        ImGui::PopFont();
        if(iaHat && iaHat->IsAssigned()) {
            HatAssignment &ha = iaHat->As<HatAssignment>();
            const ImVec2 ctrlSize = FitDisplays(ImGui::GetFrameHeightWithSpacing());
            ImGui::BeginGroup();
            if(ImGui::Button("Reset camera assignment")) {
                detector.Reset(nodes);
                iaHat->Reset();
                ImGui::EndGroup();
                return;
            }
//            ImGui::SameLine();
//            if(ImGui::Button("Invert axis")) {
//                ha->flip = !ha->flip;
//            }
            NodeJoystick *jsnode = ha.jsnode;
            if(!jsnode->IsAttached()) {
                detector.Reset(nodes);
                iaHat->Reset();
                if(iaAltBtn)
                    iaAltBtn->Reset();
                ImGui::EndGroup();
                return;
            }
            Joystick *joy = jsnode->GetJoystick();
            auto *jstate = joy->GetState();
            Pin::hat hat = jstate->hats[ha.hat];

            static float yaw = 0.0f;
            static float pitch = 0.0f;
            if(hat & Pin::hat::DOWN)  pitch -= td.SysDT;
            if(hat & Pin::hat::UP)    pitch += td.SysDT;
            if(hat & Pin::hat::RIGHT) yaw += td.SysDT;
            if(hat & Pin::hat::LEFT)  yaw -= td.SysDT;
            DrawStarfield(ctrlSize, yaw, pitch);
            ImGui::EndGroup();
            ImGui::SameLine();

            if(iaAltBtn && iaAltBtn->IsAssigned()) {
                if(ImGui::Button("Reset alternative button assignment")) {
                    detector.Reset(nodes);
                    iaAltBtn->Reset();
                    return;
                }

                const char *configuredText = "Alternative button configured";

                ImVec2 pos = ImGui::GetItemRectMin();
                ImVec2 textSize = ImGui::CalcTextSize(configuredText);

                ImGui::GetWindowDrawList()->AddText(pos + (ctrlSize - textSize) * 0.5f, ImGui::GetColorU32(ImGuiCol_Text), configuredText);

            } else if(hat == Pin::hat::CENTERED) {
                // We don't allow hat buttons here because they would instantly be detected after the camera hat
                const char *btnDetectText = "Press the button for input alternative mode";
                ImGui::Dummy(ctrlSize);

                ImVec2 pos = ImGui::GetItemRectMin();
                ImVec2 textSize = ImGui::CalcTextSize(btnDetectText);

                ImGui::GetWindowDrawList()->AddText(pos + (ctrlSize - textSize) * 0.5f, ImGui::GetColorU32(ImGuiCol_Text), btnDetectText);

                auto detected = detector.DetectButton();
                if(detected) {
                    if(!iaAltBtn) {
                        WizardConfig::ActionBinding binding;
                        binding.action.nodeType = NodeTraits<NodeLegacyControls>::TypeName;
                        binding.action.pinName = altPinName;
                        binding.modifier = WizardConfig::Modifier::Any;
                        binding.input = *detected;
                        binding.hold = false;
                        binding.invert = false;
                        wcfg.AddAction(binding);
                    } else {
                        *iaAltBtn = *detected;
                    }
                }
            }
        } else {
            const float side = FitDisplays(0.0f).x;
            ImVec2 size = ImVec2(side * 2.0f + style.ItemSpacing.x, side);
            ImGui::Dummy(size);

            const ImGuiStyle& style = ImGui::GetStyle();
            ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);

            ImVec2 pos = ImGui::GetItemRectMin();
            ImVec2 textSize = ImGui::CalcTextSize(axisDetectText);

            ImGui::GetWindowDrawList()->AddText(pos + (size - textSize) * 0.5f, ImGui::GetColorU32(ImGuiCol_Text), axisDetectText);

            ImGui::PopFont();

            auto detected = detector.DetectHat();
            if(detected) {
                if(!iaHat) {
                    WizardConfig::ActionBinding binding;
                    binding.action.nodeType = NodeTraits<NodeLegacyControls>::TypeName;
                    binding.action.pinName = hatPinName;
                    binding.modifier = WizardConfig::Modifier::Any;
                    binding.input = *detected;
                    binding.hold = false;
                    binding.invert = false;
                    wcfg.AddAction(binding);
                } else {
                    *iaHat = *detected;
                }
            }
        }
    };


    struct WizardTab
    {
        const char* name;
        std::function<void()> configure;
    };

    bool applyConfig = false;
    const WizardTab tabs[] =  {
        { "Pitch",  [&](){ configureAxis("Pitch configuration", "Move your pitch control", "PitchVert", CONFIGURE_PITCH); } },
        { "Bank",   [&](){ configureAxis("Bank configuration", "Move your bank control", "BankYaw", CONFIGURE_BANK); } },
        { "Yaw",    [&](){ configureAxis("Yaw configuration", "Move your yaw control", "YawLat", CONFIGURE_YAW); } },
        { "Engine", [&](){ configureAxis("Engine throttle", "Move your thrust control", "MainEngine", CONFIGURE_ENGINE); } },
        { "Camera", [&](){ configureCamera("Camera configuration", "Touch the hat/dpad that controls the camera", "CamPanel", "ModKey"); } },
        { "Done",   [&](){ applyConfig = DrawEndwizard(); } },
        { "Controllers", [&](){ DrawControllerTab(graph); } },
        { "Actions", [&](){ DrawWizardActions(graph); } }
    };

    static int selectedTab = 0;
    const int previousTab = selectedTab;
    static bool selectFromButton = false;
    const float buttonHeight = ImGui::GetFrameHeight();
    const float bottomMargin = ImGui::GetStyle().WindowPadding.y;
    const float reservedHeight = buttonHeight + bottomMargin + ImGui::GetStyle().ItemSpacing.y;

    if(ImGui::BeginTabBar("WizardTabs")) {
        for(int i = 0; i < IM_ARRAYSIZE(tabs); ++i) {
            // Programatically select the tab when changed via the Prev/Next buttons
            const ImGuiTabItemFlags flags = (selectedTab == i && selectFromButton) ? ImGuiTabItemFlags_SetSelected : ImGuiTabItemFlags_None;

            if(ImGui::BeginTabItem(tabs[i].name, nullptr, flags)) {
                if(!selectFromButton) {
                    selectedTab = i;

                    if(selectedTab != previousTab) {
                        ResetDetectors(nodes);
                    }
                }

                // Use a child to keep room for navigation buttons at the bottom
                ImGui::BeginChild("WizardTabContent", ImVec2(0, -reservedHeight), false);
                tabs[i].configure();
                ImGui::EndChild();
                ImGui::EndTabItem();
            }
        }

        ImGui::EndTabBar();
    }

    if(applyConfig) {
        ImGui::OpenPopup("Apply configuration?");
    }

    // Prev/Next buttons centerd at the bottom of the window
    float bottomY = ImGui::GetWindowHeight() - bottomMargin - buttonHeight;

    ImGui::SetCursorPosY(bottomY);


    const char *prev  = "Previous";
    const char *next  = "Next";
    const char *apply = "Apply";

    float prevWidth  = ImGui::CalcTextSize(prev).x  + ImGui::GetStyle().FramePadding.x * 2;
    float nextWidth  = ImGui::CalcTextSize(next).x  + ImGui::GetStyle().FramePadding.x * 2;
    float applyWidth = ImGui::CalcTextSize(apply).x + ImGui::GetStyle().FramePadding.x * 2;

    float btnWidth = std::max(prevWidth, std::max(nextWidth, applyWidth)) * 2.0f;
    ImVec2 btnSize(btnWidth, ImGui::GetFrameHeight());

    float totalWidth = ImGui::GetStyle().ItemSpacing.x + btnWidth * 2.0;
    float startX = (ImGui::GetWindowWidth() - totalWidth) * 0.5f;

    ImGui::SetCursorPosX(startX);

    selectFromButton = false;
    ImGui::BeginDisabled(selectedTab == 0);
    if(ImGui::Button(prev, btnSize)) {
        selectFromButton = true;
        selectedTab--;
        ResetDetectors(nodes);
    }
    ImGui::EndDisabled();

    ImGui::SameLine();

    if(selectedTab != IM_ARRAYSIZE(tabs) - 1) {
        if(ImGui::Button(next, btnSize)) {
            selectFromButton = true;
            selectedTab++;
            ResetDetectors(nodes);
        }
    } else {
        if(ImGui::Button(apply, btnSize)) {
            ImGui::OpenPopup("Apply configuration?");
        }
    }

    bool applied = false;

    if(ImGui::BeginPopupModal("Apply configuration?", nullptr, ImGuiWindowFlags_AlwaysAutoResize)) {
        ImGui::TextUnformatted("Applying this configuration will replace your current controller graph.");
        ImGui::TextUnformatted("Do you want to continue?");

        const char *apply = "Apply";
        const char *cancel = "Cancel";

        const float spacing = ImGui::GetStyle().ItemSpacing.x;
        const float padding = ImGui::GetStyle().FramePadding.x * 2.0f;

        // Same size for both, based on the wider label, with some breathing room
        const float width = std::max(ImGui::CalcTextSize(apply).x,
                                     ImGui::CalcTextSize(cancel).x) * 2.0f + padding;
        const float totalWidth = width * 2.0f + spacing;

        const float offset = (ImGui::GetContentRegionAvail().x - totalWidth) * 0.5f;
        if (offset > 0.0f) {
            ImGui::SetCursorPosX(ImGui::GetCursorPosX() + offset);
        }

        if (ImGui::Button(apply, ImVec2(width, 0.0f))) {
            CreateGraphFromWizard(graph);
            graph->Save("graph.json");
            applied = true;
            ImGui::CloseCurrentPopup();
        }

        ImGui::SameLine();

        if (ImGui::Button(cancel, ImVec2(width, 0.0f))) {
            ImGui::CloseCurrentPopup();
        }

        ImGui::EndPopup();
    }

    return applied;
}

template <typename... T>
bool IsNodeType(Node *node)
{
    return ((dynamic_cast<T *>(node) != nullptr) || ...);
}

// For simplicity we create every possible node upfront and
// clean up the ones that are not necessary at the end
void GraphWizard::CreateGraphFromWizard(ControllerGraph *graph)
{
    graph->Reset();

    NodeLegacyControls *legacy = dynamic_cast<NodeLegacyControls *>(graph->GetActionNode(NodeTraits<NodeLegacyControls>::TypeName));
    legacy->enabled = true;

    // Create an inverter for inverted assignments
    NodeInvert *inverter = graph->AddDefaultNode<NodeInvert>();
    std::unordered_map<Pin *, Pin *> invertedPins;
    auto GetPossiblyInvertedPin = [&](Pin *in, bool invert) {
        if(!invert) return in;

        auto it = invertedPins.find(in);
        if (it != invertedPins.end())
            return it->second;

        Pin *inverterIn = inverter->CreateNewInput(in->ptype);
        graph->LinkPins(inverterIn, in);
        graph->UpdatePinMapping(inverter);
        invertedPins[in] = &inverter->outputs.back();
        return &inverter->outputs.back();
    };

    // Keep tabs on the Hat2Btn nodes we created because we don't want duplicates
    std::unordered_map<Pin *, NodeHat2Buttons *> hat2btns;
    // Same for the Axis2Btn nodes (one per axis, shared by its high and low ends)
    std::unordered_map<Pin *, NodeAxis2Btn *> axis2btns;

    // From an input assignment, return the Pin that provides the button signal
    // If it's a normal button, directly return the NodeJoystick pin
    // If it's an axis end, create the Axis2Btn node and link it to the NodeJoystick if required
    // If it's a hat direction, create the Hat2Buttons node and link it to the NodeJoystick if required
    // and return the correct output pin from the conversion node
    auto GetInputAssignmentPin = [&hat2btns, &axis2btns, graph](InputAssignment &ia) -> Pin * {
        if(!ia.IsAssigned()) return NULL;

        if(ia.IsButton()) {
            ButtonAssignment &ba = ia.As<ButtonAssignment>();
            if(std::holds_alternative<ButtonAssignment::HatButton>(ba.button)) {
                ButtonAssignment::HatButton &hb = std::get<ButtonAssignment::HatButton>(ba.button);
                Pin *hatpin = ba.jsnode->PinFromHat(hb.hat);

                NodeHat2Buttons *convertor;
                auto it = hat2btns.find(hatpin);
                if(it == hat2btns.end()) {
                    // Create the node if not existing and put it in the map
                    convertor = graph->AddDefaultNode<NodeHat2Buttons>();

                    assert(convertor->inputs.size() == 1);
                    graph->LinkPins(&convertor->inputs[0], hatpin);
                    hat2btns[hatpin] = convertor;
                } else {
                    convertor = it->second;
                }

                Pin *pin;
                switch(hb.button) {
                    case Pin::hat::UP:    pin = convertor->GetPinUp(); break;
                    case Pin::hat::DOWN:  pin = convertor->GetPinDown(); break;
                    case Pin::hat::LEFT:  pin = convertor->GetPinLeft(); break;
                    case Pin::hat::RIGHT: pin = convertor->GetPinRight(); break;
                    default: assert(0);
                }

                graph->UpdatePinMapping(convertor);

                return pin;
            } else if(std::holds_alternative<ButtonAssignment::AxisButton>(ba.button)) {
                ButtonAssignment::AxisButton &ab = std::get<ButtonAssignment::AxisButton>(ba.button);
                Pin *axispin = ba.jsnode->PinFromAxis(ab.axis);
                if(!axispin) return NULL;

                NodeAxis2Btn *convertor;
                auto it = axis2btns.find(axispin);
                if(it == axis2btns.end()) {
                    convertor = graph->AddDefaultNode<NodeAxis2Btn>();

                    assert(convertor->inputs.size() == 1);
                    graph->LinkPins(&convertor->inputs[0], axispin);
                    axis2btns[axispin] = convertor;
                } else {
                    convertor = it->second;
                }

                graph->UpdatePinMapping(convertor);

                return ab.high ? convertor->GetPinHigh() : convertor->GetPinLow();
            } else {
                return ba.jsnode->PinFromButton(std::get<int>(ba.button));
            }
        } else if(ia.IsHat()) {
            HatAssignment &ha = ia.As<HatAssignment>();
            return ha.jsnode->PinFromHat(ha.hat);
        } else if(ia.IsAxis()) {
            AxisAssignment &aa = ia.As<AxisAssignment>();
            return aa.jsnode->PinFromAxis(aa.axis);
        }
        return NULL;
    };

    // Create a decoder for the selection by modifiers
    NodeModSelector *sel = graph->AddDefaultNode<NodeModSelector>();
    // Create a sequence detector to detect in which order the modifiers have been pressed
    NodeSequence *seq = graph->AddDefaultNode<NodeSequence>();
    
    // Link the decoder to the modifier buttons
    if(wcfg.mod1.input.IsAssigned()) {
        Pin *output = GetInputAssignmentPin(wcfg.mod1.input);
        assert(output);

        Pin *input = sel->GetInputPinFromName("iMod1");
        assert(input);
        graph->LinkPins(input, output);

        input = seq->GetInputPinFromName("iMod1");
        assert(input);
        graph->LinkPins(input, output);
    }
    if(wcfg.mod2.input.IsAssigned()) {
        Pin *output = GetInputAssignmentPin(wcfg.mod2.input);
        assert(output);

        Pin *input = sel->GetInputPinFromName("iMod2");
        assert(input);
        graph->LinkPins(input, output);

        input = seq->GetInputPinFromName("iMod2");
        assert(input);
        graph->LinkPins(input, output);
    }

    // Create filter nodes for each modifier arrangement
    // Any bindings are linked directly from the controller to the action pin
    NodeFilter *mod1filter  = graph->AddDefaultNode<NodeFilter>();
    NodeFilter *mod2filter  = graph->AddDefaultNode<NodeFilter>();
    NodeFilter *mod12filter = graph->AddDefaultNode<NodeFilter>();
    NodeFilter *nonefilter  = graph->AddDefaultNode<NodeFilter>();
    NodeFilter *mod1then2filter = graph->AddDefaultNode<NodeFilter>();
    NodeFilter *mod2then1filter = graph->AddDefaultNode<NodeFilter>();

    // Link decoder to the filters
    Pin *dst = nonefilter->GetInputPinFromName("enable");
    Pin *src = sel->GetOutputPinFromName("oNone");
    graph->LinkPins(dst, src);

    dst = mod1filter->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("oMod1");
    graph->LinkPins(dst, src);

    dst = mod2filter->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("oMod2");
    graph->LinkPins(dst, src);

    dst = mod12filter->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("oMod12");
    graph->LinkPins(dst, src);

    dst = mod1then2filter->GetInputPinFromName("enable");
    src = seq->GetOutputPinFromName("oMod1then2");
    graph->LinkPins(dst, src);

    dst = mod2then1filter->GetInputPinFromName("enable");
    src = seq->GetOutputPinFromName("oMod2then1");
    graph->LinkPins(dst, src);


    // Create filter nodes for each modifier arrangement
    // Any bindings are linked directly from the controller to the action pin
    NodeDLatch *mod1latch  = graph->AddDefaultNode<NodeDLatch>();
    NodeDLatch *mod2latch  = graph->AddDefaultNode<NodeDLatch>();
    NodeDLatch *mod12latch = graph->AddDefaultNode<NodeDLatch>();
    NodeDLatch *nonelatch  = graph->AddDefaultNode<NodeDLatch>();
    NodeDLatch *mod1then2latch = graph->AddDefaultNode<NodeDLatch>();
    NodeDLatch *mod2then1latch = graph->AddDefaultNode<NodeDLatch>();

    // Link decoder to the latches
    dst = nonelatch->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("oNone");
    graph->LinkPins(dst, src);

    dst = mod1latch->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("oMod1");
    graph->LinkPins(dst, src);

    dst = mod2latch->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("oMod2");
    graph->LinkPins(dst, src);

    dst = mod12latch->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("oMod12");
    graph->LinkPins(dst, src);

    dst = mod1then2latch->GetInputPinFromName("enable");
    src = seq->GetOutputPinFromName("oMod1then2");
    graph->LinkPins(dst, src);

    dst = mod2then1latch->GetInputPinFromName("enable");
    src = seq->GetOutputPinFromName("oMod2then1");
    graph->LinkPins(dst, src);

    // Filters for mode gating
    std::map<Pin *, NodeFilter *> modeGates;
    auto ResolveCondition = [&](const WizardConfig::ActionBinding *b, Pin *&modePin) {
        modePin = NULL;
        if(!b || (b->condition.nodeType.empty() && b->condition.pinName.empty())) return true;

        Node *modeNode = NULL;
        if(!b->condition.nodeType.empty() && !b->condition.pinName.empty() && graph->HasActionNode(b->condition.nodeType)) {
            modeNode = graph->GetActionNode(b->condition.nodeType);
            if(modeNode->IsMode()) {
                modePin = modeNode->GetOutputPinFromName(b->condition.pinName.c_str());
            }
        }
        if(!modePin) {
            oapiAddNotification(OAPINOTIF_WARNING, "Mode condition not found, binding ignored",
                                ConditionName(graph, b->condition.nodeType, b->condition.pinName).c_str());
            return false;
        }
        modeNode->enabled = true;
        return true;
    };


    // From a modifier and input assignment, return the pin that provides the value
    // It will either return the joystick output pin or
    // link the joystick output to a filtering node and return the filtered pin
    // When binding is not NULL and has a mode condition, the value is also gated by that mode
    auto GetFilteredPinSrc = [&](WizardConfig::Modifier modifier, bool hold, bool invert, InputAssignment &ia, const WizardConfig::ActionBinding *binding) -> Pin * {
        if(!ia.IsAssigned()) return NULL;

        // Resolve the condition first so nothing is created for a binding that won't be applied
        Pin *modePin = NULL;
        if(!ResolveCondition(binding, modePin)) return NULL;

        Pin::type ptype = Pin::type::Button;
        if(ia.IsAxis()) ptype = Pin::type::Axis;
        if(ia.IsHat()) ptype = Pin::type::Hat;

        // Gate a value with the mode condition (no-op without condition)
        auto Gate = [&](Pin *value) -> Pin * {
            if(!modePin) return value;

            NodeFilter *&gate = modeGates[modePin];
            if(!gate) {
                gate = graph->AddDefaultNode<NodeFilter>();
                graph->LinkPins(gate->GetInputPinFromName("enable"), modePin);
                modeGates[modePin] = gate;
            }
            Pin *in = gate->CreateNewInput(ptype);
            graph->LinkPins(in, value);
            graph->UpdatePinMapping(gate);
            return &gate->outputs.back();
        };


        Pin *joyout = GetInputAssignmentPin(ia);
        joyout = GetPossiblyInvertedPin(joyout, invert);

        NodeFilter *filter = NULL;
        NodeDLatch *latch = NULL;
        switch(modifier) {
            case WizardConfig::Modifier::None:
                filter = nonefilter;
                latch = nonelatch;
                break;
            case WizardConfig::Modifier::Mod1:
                filter = mod1filter;
                latch = mod1latch;
                break;
            case WizardConfig::Modifier::Mod2:
                filter = mod2filter;
                latch = mod2latch;
                break;
            case WizardConfig::Modifier::Mod12:
                filter = mod12filter;
                latch = mod12latch;
                break;
            case WizardConfig::Modifier::Mod1then2:
                filter = mod1then2filter;
                latch = mod1then2latch;
                break;
            case WizardConfig::Modifier::Mod2then1:
                filter = mod2then1filter;
                latch = mod2then1latch;
                break;
            case WizardConfig::Modifier::Any:
                // Ignore hold with Any modifier since it wouldn't do anything
                return Gate(joyout);
                break;
            default: assert(0);
        }
        
//        Pin::type ptype = Pin::type::Button;
//        if(ia.IsAxis()) ptype = Pin::type::Axis;
//        if(ia.IsHat()) ptype = Pin::type::Hat;

        Pin *in = filter->CreateNewInput(ptype);
        graph->LinkPins(in, joyout);
        graph->UpdatePinMapping(filter);
        Pin *out = &filter->outputs.back();

        // Mode gate
        out = Gate(out);

        // Route through DLatch node for hold buttons
        if(hold) {
            latch->CreateNewInput(ptype);
            graph->UpdatePinMapping(latch);
   
            graph->LinkPins(&latch->inputs.back(), out);
            out = &latch->outputs.back();
        }

        return out;
    };

    for(auto &binding: wcfg.actions) {
        if(binding.action.nodeType.empty() || binding.action.pinName.empty()) continue;
        if(!graph->HasActionNode(binding.action.nodeType)) continue;

        Pin *src = GetFilteredPinSrc(binding.modifier, binding.hold, binding.invert, binding.input, &binding);
        if(src) {
            Node *node = graph->GetActionNode(binding.action.nodeType);
            node->enabled = true;
            Pin *dst = node->GetInputPinFromName(binding.action.pinName.c_str());
            graph->LinkPins(dst, src);
        }
    }

    // Key bindings
    NodeKeyBinds *kb = graph->AddDefaultNode<NodeKeyBinds>();

    for(auto &keybind: wcfg.keybinds) {
        if(keybind.bind.key == 0) continue;

        // TODO: add mode to key bindings
        Pin *src = GetFilteredPinSrc(keybind.modifier, keybind.hold, false, keybind.input, NULL);
        if(src) {
            kb->enabled = true;
            Pin *dst = kb->CreateNewKeyBinding(keybind.bind);
            graph->LinkPins(dst, src);
        }
    }
    graph->UpdatePinMapping(kb);

    // Clean up unused Nodes
    auto IsPinLinkedFrom = [&](ed::PinId id) {
        return std::any_of(graph->links.begin(), graph->links.end(),
            [id](const Link& link) {
                return link.OutputId == id;
            });
    };

    bool keepgoing = false;
    do {
        keepgoing = false;
        for(auto &node: graph->nodes) {
            // Remove filters/latches that don't link to further nodes
            if(IsNodeType<NodeFilter, NodeDLatch>(node.get())) {
                if(node->outputs.size() == 0) {
                    graph->DeleteNode(node.get());
                    keepgoing = true;
                    break;
                }
            }

            // Remove modifier detectors not linked to further nodes
            // Since there output nodes always exist we must check if a pin is linked 
            // to any output pin.
            if(IsNodeType<NodeSequence, NodeModSelector>(node.get())) {
                bool nooutputlinks = true;
                for(auto &output: node->outputs) {
                    if(IsPinLinkedFrom(output.id)) {
                        nooutputlinks = false;
                        break;
                    }
                }
                if(nooutputlinks) {
                    graph->DeleteNode(node.get());
                    keepgoing = true;
                    break;
                }
            }

            // Delete keybind Node if no keybinds defined
            if(IsNodeType<NodeKeyBinds, NodeInvert>(node.get())) {
                if(node->inputs.size() == 0) {
                    graph->DeleteNode(node.get());
                    keepgoing = true;
                    break;
                }
            }
        }
    } while(keepgoing);

    graph->UpdatePinMappings();

    graph->dirty = true;
    graph->TopologicalSort();
}
