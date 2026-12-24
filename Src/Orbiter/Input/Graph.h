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
#include "Node/NodeKeyBinds.h"
#include "Node/NodeCustomActionGroup.h"
#include "GraphWizard.h"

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
        std::function<const char *()> name;
        NodeRole role;
    };
    std::map<std::string, NodeInfo> types;

    template <typename T> void Register() {
        types[NodeTraits<T>::TypeName]={[]()->Node * { return new T(); }, []() -> const char * { return T::GetDisplayName(); }, NodeTraits<T>::Role };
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


// The graph owns the Nodes and the links
// The Nodes own the Pins
class ControllerGraph final {
public:
    GraphWizard wizard;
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
    void AddNode(std::unique_ptr<Node> node);
    void DeleteNode(Node *node);
    bool NodeHasRoom(ImVec2 pos, ImVec2 size) const;
    void UpdatePinMapping(Node *node);
    void UpdatePinMappings();
    Pin *PinFromId(ed::PinId id) const {
        auto it = pins.find(id.AsPointer());
        if(it == pins.end()) return NULL;
        return it->second;
    }
    bool CanLink(const Pin *a, const Pin *b) const;
    void LinkPins(const Pin *to, const Pin *from) {
        assert(to->pkind == Pin::kind::Input);
        assert(from->pkind == Pin::kind::Output);
        links.push_back({ ed::LinkId(linkidgen++), to->id, from->id });
    }
    void TopologicalSort();
    void Reset();
    bool Load(const char *path);
    void Save(const char *path);
    void AttachJoystick(Joystick *joystick);
    void DetachJoystick(Joystick *joystick);
    void GetJoystickCtrl(float ctrl[15], float airfoils[6]);
    static inline NodeFactory nodeFactory;
    static void GlobalInit();
    bool HasActionNode(const std::string &type) const;
    Node *GetActionNode(const std::string &type) const;
    Node *GetNodeFromId(int id) const;
    void CreateActionNodes();
    NodeCustomActionGroup *CreateCustomActionGroup(const char *stablename, const char *name, ActionDesc *desc);
    template <typename T>
    T *AddDefaultNode(const char *displayname = NULL) {
        Node *node = nodeFactory.MakeNode<T>();
        node->InitDefault(nodeidgen++);
        if(displayname)
            node->SetDisplayname(displayname);
        AddNode(std::unique_ptr<Node>(node));
        return dynamic_cast<T *>(node);
    }

    struct ActionName {
        std::string displayname;
        std::string stablename;
        Pin::type type;
    };
    std::map<std::string, std::vector<ActionName>> actionsMap;
    std::map<std::string, std::vector<ActionName>> &GetActionsMap() { return actionsMap; }
    std::map<std::string, std::vector<ActionName>> modesMap;
    std::map<std::string, std::vector<ActionName>> &GetModesMap() { return modesMap; }
    void UpdateActionsMap();

    std::unordered_map<Node*, int> nodeGeneration;
    int ControllerGraph::GetGeneration(Node *node) const {
        auto it = nodeGeneration.find(node);
        return it != nodeGeneration.end() ? it->second : -1;
    }
    void ArrangeNodes(float horizontalSpacing = 80.0f, float verticalSpacing = 20.0f);

    void SetFocus(Vessel *);
};
