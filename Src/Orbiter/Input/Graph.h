#pragma once
#include <vector>
#include <string>
#include <list>
#include <map>
#include <memory>
#include <optional>
#include <chrono>
#include <imgui_node_editor.h>
#include <functional>
#include "crude_json.h"
#include "NodeKeyBinds.h"

namespace ed = ax::NodeEditor;

struct Link
{
    ed::LinkId Id;
    ed::PinId  InputId;
    ed::PinId  OutputId;
};

class Node;
class Pin;
class Joystick;
class NodeJoystick;

class NodeFactory {
public:
    struct NodeInfo {
        std::function<Node *()> maker;
        bool isAction;
    };
    std::map<std::string, NodeInfo> types;

    template <typename T> void Register() {
        types[NodeTraits<T>::TypeName]={[]()->Node * { return new T(); }, NodeTraits<T>::IsAction};
    }

    Node *MakeNode(const char *type) {
        auto it = types.find(type);
        if(it == types.end()) return NULL;
        return it->second.maker();
    }

    template <typename T>
    Node *MakeNode() {
        auto it = types.find(NodeTraits<T>::TypeName);
        if(it == types.end()) return NULL;
        return it->second.maker();
    }
};

class AxisAssignment {
public:
    NodeJoystick *jsnode;
    int axis = 0;
    bool invert = false;
    bool rescale = false;
    float deadzone = 0.0f;
    float saturation = 1.0f;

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

struct ButtonAssignment {
    NodeJoystick *jsnode;
    int button = 0;

    void ToJSON(crude_json::value &out);
    bool FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId);
};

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

struct Candidate {
    NodeJoystick *jsnode = NULL;
    int bestRange = 0;
    int axis;
    std::chrono::steady_clock::time_point when;
    bool found = false;

    void Update(NodeJoystick *js, int best, int ax);
    bool Found() { return found; }
};

class AxisDetector {
    Candidate bestCandidate;
    std::unordered_map<NodeJoystick*, std::vector<AxisRange>> axisRanges;
public:
    void Reset(const std::vector<std::unique_ptr<Node>> &nodes);
    std::optional<Candidate> Update();
};

class ButtonDetector {
    std::vector<Node *> nodes;
    std::optional<ButtonAssignment> detected;
public:
    void Reset() { detected.reset(); }
    void Reset(const std::vector<std::unique_ptr<Node>> &n);
    std::optional<ButtonAssignment> Update();
};

class HatDetector {
    std::vector<Node *> nodes;
    std::optional<HatAssignment> detected;
public:
    void Reset(const std::vector<std::unique_ptr<Node>> &n);
    std::optional<HatAssignment> Update();
};

class WizardConfig {
public:
    std::optional<AxisAssignment> pitch;
    std::optional<AxisAssignment> bank;
    std::optional<AxisAssignment> yaw;
    std::optional<AxisAssignment> thrusters;
    std::optional<HatAssignment> camera;
    std::optional<ButtonAssignment> modkey;

    struct ModifierBinding {
        ImVec4 color;
        std::optional<ButtonAssignment> button;
    };

    ModifierBinding mod1{ImVec4(0.000f, 0.447f, 0.698f, 1.0f)};
    ModifierBinding mod2{ImVec4(0.902f, 0.624f, 0.000f, 1.0f)};

    struct ActionBinding {
        std::string nodeType;
        std::string pinName;
        int modifier;  // 0 = none, 1 = mod1, 2 = mod2, 3 = mod1 + mod2, 4 = any
        std::optional<ButtonAssignment> button;
    };
    std::vector<ActionBinding> actions;

    struct KeyBinding {
        int modifier;  // 0 = none, 1 = mod1, 2 = mod2, 3 = mod1 + mod2, 4 = any
        std::optional<ButtonAssignment> button;
        NodeKeyBinds::KeyBind bind;
    };

    std::vector<KeyBinding> keybinds;

    void ToJSON(crude_json::value &out);
    bool FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId);

    // Not serialized
    struct ActionName {
        std::string displayname;
        std::string internalname;
    };
    std::map<std::string, std::vector<ActionName>> actionsMap;
};


// The graph owns the Nodes and the links
// The Nodes own the Pins
class ControllerGraph final {
public:
    AxisDetector axisDetector;
    ButtonDetector btnDetector;
    HatDetector hatDetector;
    void ResetDetectors() {
        axisDetector.Reset(nodes);
        btnDetector.Reset(nodes);
        hatDetector.Reset(nodes);
    }
    WizardConfig wcfg;
    ed::EditorContext* m_Context = NULL;
    std::vector<Link> links;
    std::vector<std::unique_ptr<Node>> nodes;
    std::unordered_map<void *, Pin *> pins; // Map between ed::PinId and Pins
    std::list<Node *> nodesSorted;
    Pin *draggedPin = NULL;
    int linkidgen = 1;
    int nodeidgen = 1;
    bool dirty = true;
    ControllerGraph();
    ~ControllerGraph();
    void Update(bool dryrun);
    void DrawEditor();
    bool DrawWizard(); // returns true on apply
    void DrawWizardActions();
    void AddNode(std::unique_ptr<Node> node);
    void DeleteNode(Node *node);
    bool NodeHasRoom(ImVec2 pos, ImVec2 size);
    void UpdatePinMapping(Node *node);
    Pin *PinFromId(ed::PinId id) {
        auto it = pins.find(id.AsPointer());
        if(it == pins.end()) return NULL;
        return it->second;
    }
    bool CanLink(const Pin *a, const Pin *b);
    void TopologicalSort();
    bool Load(const char *path);
    void Save(const char *path);
    void AttachJoystick(Joystick *joystick);
    void DetachJoystick(Joystick *joystick);
    void GetJoystickCtrl(float ctrl[15]);
    static inline NodeFactory nodeFactory;
    static void GlobalInit();
    bool HasActionNode(const std::string &type);
    Node *GetActionNode(const std::string &type);
    Node *GetNodeFromId(int id);
    void CreateActionNodes();
    void CreateGraphFromWizard();
};
