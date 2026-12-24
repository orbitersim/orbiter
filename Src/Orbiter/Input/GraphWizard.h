#pragma once
#include "crude_json.h"
#include "imgui.h"
#include <optional>
#include <vector>
#include <string>
#include <list>
#include <map>
#include <memory>
#include <functional>
#include <chrono>
#include <variant>
#include <algorithm>

#include "Pin.h"
#include "Node/NodeKeyBinds.h"
#include "Node/NodeJoystick.h"

//class NodeJoystick;
class Node;

class AxisAssignment {
public:
    NodeJoystick *jsnode;
    int axis = 0;

    void ToJSON(crude_json::value &out);
    bool FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId);
};

class HatAssignment {
public:
    NodeJoystick *jsnode;
    int hat = 0;
    bool flip;

    void ToJSON(crude_json::value &out);
    bool FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId);
};

// A button assignment can either be a basic button, a hat direction,
// or one end of an axis
struct ButtonAssignment {
    struct HatButton {
        int hat = 0;
        Pin::hat button;
    };
    struct AxisButton {
        int axis = 0;
        bool high = true; // true: axis pushed towards +1, false: towards -1
    };

    NodeJoystick *jsnode = NULL;
    std::variant<int, HatButton, AxisButton> button;

    void ToJSON(crude_json::value &out);
    bool FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId);
};

class InputDetector {

    struct AxisRange {
        int min;
        int max;
        AxisRange(int val) {
            min = val;
            max = val;
        }
        int Update(int val) {
            if(val>max) max = val;
            if(val<min) min = val;
            return max - min;
        }
    };

    struct AxisCandidate {
        NodeJoystick *jsnode = NULL;
        int bestRange = 0;
        int axis = -1;
        std::chrono::steady_clock::time_point when{};
        bool found = false;

        void Reset() { *this = AxisCandidate{}; }
        void Update(NodeJoystick *js, int best, int ax);
        bool Found() const { return found; }
    };

    // Used ignore buttons that stay pressed
    struct Snapshot {
        std::vector<bool> buttons;
        std::vector<Pin::hat> buttonHats;
        std::vector<Pin::hat> hats;
        std::vector<bool> axisHigh;
        std::vector<bool> axisLow;
    };

    std::unordered_map<NodeJoystick *, Snapshot> previous;
    std::vector<Node *> nodes;
    std::unordered_map<NodeJoystick *, std::vector<AxisRange>> axisRanges;
    std::optional<ButtonAssignment> detectedButton;
    std::optional<HatAssignment> detectedHat;
    std::optional<AxisAssignment> detectedAxis;

    AxisCandidate bestCandidate;
public:
    void Reset();
    void Reset(const std::vector<std::unique_ptr<Node>> &n);
    std::optional<ButtonAssignment> DetectButton();
    std::optional<HatAssignment>    DetectHat();
    std::optional<AxisAssignment>   DetectAxis();
};

// From cppreference.com
// helper type for the visitor #4
template<class... Ts>
struct overloaded : Ts... { using Ts::operator()...; };
// explicit deduction guide (not needed as of C++20)
template<class... Ts>
overloaded(Ts...) -> overloaded<Ts...>;

class InputAssignment {
public:
    struct None {};
    std::variant<None, AxisAssignment, HatAssignment, ButtonAssignment> assignment;
    InputAssignment() { Reset(); }

    InputAssignment(const AxisAssignment &a) : assignment(a) {}
    InputAssignment(const HatAssignment &a) : assignment(a) {}
    InputAssignment(const ButtonAssignment &a) : assignment(a) {}

    InputAssignment(AxisAssignment &&a) : assignment(std::move(a)) {}
    InputAssignment(HatAssignment &&a) : assignment(std::move(a)) {}
    InputAssignment(ButtonAssignment &&a) : assignment(std::move(a)) {}

    void Reset() {
        assignment = None{};
    }

    template<typename T>
    T &As() {
        return std::get<T>(assignment);
    }

    bool IsAssigned() const { return !std::holds_alternative<None>(assignment); }
    bool IsButton() const { return std::holds_alternative<ButtonAssignment>(assignment); }
    bool IsAxis() const { return std::holds_alternative<AxisAssignment>(assignment); }
    bool IsHat() const { return std::holds_alternative<HatAssignment>(assignment); }

    const char *GetControllerName() {
        return std::visit(overloaded{
            [](None &) { return "-"; },
            [](AxisAssignment &arg)   { return arg.jsnode->displayname.c_str(); },
            [](ButtonAssignment &arg) { return arg.jsnode->displayname.c_str(); },
            [](HatAssignment &arg)    { return arg.jsnode->displayname.c_str(); },
        }, assignment);
    }

    void ToJSON(crude_json::value &out) {
        if(std::holds_alternative<ButtonAssignment>(assignment)) {
            out["assignmenttype"] = "button";
            ButtonAssignment &ba = std::get<ButtonAssignment>(assignment);
            ba.ToJSON(out);
        }
        if(std::holds_alternative<HatAssignment>(assignment)) {
            out["assignmenttype"] = "hat";
            HatAssignment &ha = std::get<HatAssignment>(assignment);
            ha.ToJSON(out);
        }
        if(std::holds_alternative<AxisAssignment>(assignment)) {
            out["assignmenttype"] = "axis";
            AxisAssignment &aa = std::get<AxisAssignment>(assignment);
            aa.ToJSON(out);
        }
        if(std::holds_alternative<None>(assignment)) {
            out["assignmenttype"] = "none";
        }
    }

    bool FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
        std::string type = in["assignmenttype"].get<std::string>();
        if(type == "axis") {
            AxisAssignment tmp;
            if(!tmp.FromJSON(in, nodeFromId))
                return false;

            assignment = std::move(tmp);
        } else if(type == "hat") {
            HatAssignment tmp;
            if(!tmp.FromJSON(in, nodeFromId))
                return false;

            assignment = std::move(tmp);
        } else if(type == "button") {
            ButtonAssignment tmp;
            if(!tmp.FromJSON(in, nodeFromId))
                return false;

            assignment = std::move(tmp);
        } else if(type == "none") {
            assignment = None{};
        } else {
            return false;
        }
        return true;
    }


};

class WizardConfig {
public:
    struct ModifierBinding {
        ImVec4 color;
        InputAssignment input;
    };

    ModifierBinding mod1{ImVec4(0.000f, 0.447f, 0.698f, 1.0f)};
    ModifierBinding mod2{ImVec4(0.902f, 0.624f, 0.000f, 1.0f)};

    enum class Modifier {
        None,
        Mod1,
        Mod2,
        Mod12,
        Any,
        Mod1then2,
        Mod2then1,
    };

    // Mode and vessel class that an action may be filtered on.
    struct BindingCondition {
        // Mode node/pin used as a condition for the binding
        struct {
            std::string nodeType;
            std::string pinName;
        } condition;
        // Vessel class this binding is restricted to (empty = all classes)
        std::string vesselClass;

        bool HasCondition() const {
            return !condition.nodeType.empty() && !condition.pinName.empty();
        }
    };

    struct ActionBinding : BindingCondition {
        // Action node/pin activated by this binding
        struct {
            std::string nodeType;
            std::string pinName;
        } action;
        Modifier modifier;
        InputAssignment input;
        bool hold = false;
        bool invert = false;

        bool IsEmpty() {
            return action.nodeType.empty()
            && action.pinName.empty()
            && condition.nodeType.empty()
            && condition.pinName.empty()
            && !input.IsAssigned()
            && modifier == Modifier::None
            && !hold
            && !invert;
        }
    };
    std::vector<ActionBinding> actions;

    std::vector<std::string> vesselClasses;
    void AddVesselClass(const std::string &vclass) {
        if(vclass.empty()) return;
        if(std::find(vesselClasses.begin(), vesselClasses.end(), vclass) == vesselClasses.end())
            vesselClasses.push_back(vclass);
    }

    struct KeyBinding : BindingCondition {
        Modifier modifier;
        InputAssignment input;
        NodeKeyBinds::KeyBind bind;
        bool hold = false;
    };

    std::vector<KeyBinding> keybinds;

    void AddAction(const ActionBinding &binding) {
        // Prevent creating empty entries in the middle of the list
        if(!actions.empty() && actions.back().IsEmpty()) actions.pop_back();
        actions.emplace_back(binding);
    }

    // Custom modes
    std::vector<std::string> customModes;
    Modifier modeModifier = Modifier::Any;
    InputAssignment modeOpenMenu;
    InputAssignment modeNext;
    InputAssignment modePrev;

    void ToJSON(crude_json::value &out);
    bool FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId);
};

class ControllerGraph;

class GraphWizard {
public:
    // "Basic" controls configured from the first wizard tabs
    enum class BasicControl {
        Pitch,
        Bank,
        Yaw,
        Engine,
        Camera
    };
    WizardConfig::ActionBinding *GetBasicBinding(BasicControl control);
    bool GetBasicInvert(BasicControl control);
    void SetBasicInvert(BasicControl control, bool invert);
    void SetBasicInput(BasicControl control, const InputAssignment &input);
    void ResetBasicInput(BasicControl control);

    InputDetector detector;
    void ResetDetectors(const std::vector<std::unique_ptr<Node>> &nodes) {
        detector.Reset(nodes);
    }

    WizardConfig wcfg;
    std::string actionsVesselClass; // current vessel class filter
    void DrawModifier(WizardConfig::Modifier value, ImVec2 min, ImVec2 max);
    void ModifierCombo(const char *str_id, WizardConfig::Modifier &modifier);
    bool DrawWizard(ControllerGraph *graph); // returns true on apply
    void DrawModifierList();
    void DrawCustomModes();
    void DrawVesselClassSelector(const char *str_id, ControllerGraph *graph);
    void DrawActionMappings(ControllerGraph *graph);
    void DrawKeyBindings(ControllerGraph *graph);
    void DrawWizardActions(ControllerGraph *graph);
    void CreateGraphFromWizard(ControllerGraph *graph);
    bool AssignButton(const char *str_id, InputAssignment &assignment);
    bool AssignHat(const char *str_id, InputAssignment &assignment);
    bool AssignAxis(const char *str_id, InputAssignment &assignment);
};
