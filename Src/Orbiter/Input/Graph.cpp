#include "Graph.h"
#include "Node.h"
#include "Pin.h"
#include "Node/NodeJoystick.h"
#include "Node/NodeCamera.h"
#include "Node/NodeRCSPrograms.h"
#include "Node/NodeModSelector.h"
#include "Node/NodeTimeAccel.h"
#include "Node/NodeRCSMode.h"
#include "Node/NodeFilter.h"
#include "Node/NodeKeyBinds.h"
#include "Node/NodeHat2Buttons.h"
#include "Node/NodeSequence.h"
#include "Node/NodeHUDCtl.h"
#include "Node/NodeCustomActionGroup.h"
#include "Node/NodeDLatch.h"
#include "Node/NodeInvert.h"
#include "Node/NodeSplitter.h"
#include "Node/NodeThrusters.h"
#include "Node/NodeAirfoils.h"
#include "Node/NodePanelCtl.h"
#include "Node/NodeMode.h"
#include "Node/NodeAxis2Btn.h"
#include "Node/NodeVesselClass.h"
#include "Joystick.h"
#include <set>
#include <algorithm>
#include <unordered_set>
#include "OrbiterAPI.h"
#include "crude_json.h"
#include "Controller.h"
#include <IconsFontAwesome6.h>
#include "imgui_extras.h"

static ImVec4 GetStateColor(const Pin *pin) {
    ImVec4 color = {0.5,0.5,0.5,1.0};
    switch(pin->ptype) {
        case Pin::type::Axis:
            if(pin->fVal > 0.0f) {
                color.x = 0.5f * (1.0f - pin->fVal) + 0.902 * pin->fVal;
                color.y = 0.5f * (1.0f - pin->fVal) + 0.624 * pin->fVal;
                color.z = 0.5f * (1.0f - pin->fVal) + 0.000 * pin->fVal;
            } else {
                color.x = 0.5f * (1.0f + pin->fVal) - 0.337 * pin->fVal;
                color.y = 0.5f * (1.0f + pin->fVal) - 0.706 * pin->fVal;
                color.z = 0.5f * (1.0f + pin->fVal) - 0.914 * pin->fVal;
            }
            break;
//        case Pin::type::HalfAxis:
//            color.x = 0.5f * (1.0f - pin->fVal) + 0.902 * pin->fVal;
//            color.y = 0.5f * (1.0f - pin->fVal) + 0.624 * pin->fVal;
//            color.z = 0.5f * (1.0f - pin->fVal) + 0.000 * pin->fVal;
//            break;
        case Pin::type::Button:
            if(pin->bVal) {
                color = {0.902, 0.624, 0.000, 1.0};
            }
            break;
        case Pin::type::Hat:
            if(pin->hVal != Pin::hat::CENTERED) {
                color = {0.902, 0.624, 0.000, 1.0};
            }
            break;
    }
    return color;
}

ControllerGraph::ControllerGraph()
{
    ed::Config config;
    config.SettingsFile = NULL;
    m_Context = ed::CreateEditor(&config);

    ed::SetCurrentEditor(m_Context);
    Load("graph.json");
}

ControllerGraph::~ControllerGraph()
{
    ed::DestroyEditor(m_Context);
}

void ControllerGraph::UpdatePinMapping(Node *node)
{
    for(Pin &pin: node->inputs) {
        pins[pin.id.AsPointer()] = &pin;
    }
    for(Pin &pin: node->outputs) {
        pins[pin.id.AsPointer()] = &pin;
    }

    if(node->newIn) {
        pins[node->newIn->id.AsPointer()] = &*node->newIn;
    }
    if(node->newOut) {
        pins[node->newOut->id.AsPointer()] = &*node->newOut;
    }
}

void ControllerGraph::UpdatePinMappings()
{
    pins.clear();
    for(auto &node: nodes) {
        UpdatePinMapping(node.get());
    }
}

void ControllerGraph::AddNode(std::unique_ptr<Node> node) {
    assert(node->initialized);
    UpdatePinMapping(node.get());
    nodes.emplace_back(std::move(node));
    dirty = true;
}

void ControllerGraph::DeleteNode(Node *node) {

    const auto eraseLinks = [this](ed::PinId id) {
        links.erase(std::remove_if(links.begin(), 
                        links.end(),
                        [&](Link &x){return x.InputId == id || x.OutputId == id;}),
                        links.end());
    };
    
    for(Pin &pin: node->inputs) {
        assert(pins.count(pin.id.AsPointer()) == 1);
        eraseLinks(pin.id);
        pins.erase(pin.id.AsPointer());
    }
    for(Pin &pin: node->outputs) {
        assert(pins.count(pin.id.AsPointer()) == 1);
        eraseLinks(pin.id);
        pins.erase(pin.id.AsPointer());
    }

    auto it = std::find_if(nodes.begin(), nodes.end(), [node](const std::unique_ptr<Node>& p) { return p.get() == node; });
    assert(it != nodes.end());

    nodes.erase(it);

    dirty = true;
}

void ControllerGraph::UpdateActionsMap() {
    actionsMap.clear();
    modesMap.clear();

    for(auto &node: nodes) {
        if(node->IsAction()) {
            for(auto &i: node->inputs) {
                actionsMap[node->GetTypeName()].push_back({i.displayname, i.stablename, i.ptype});
            }
        }
        if(node->IsMode()) {
            for(auto &o: node->outputs) {
                modesMap[node->GetTypeName()].push_back({o.displayname, o.stablename, o.ptype});
            }
        }
    }
}


// TODO: profile this thing when we have more nodes to play with
bool ControllerGraph::CanLink(const Pin *a, const Pin *b) const {
    const Pin *in = a;
    const Pin *out = b;

    // Same node
    if(a->parent == b->parent) return false;

    if(a->pkind == Pin::kind::Output) {
        in = b;
        out = a;
    }

    // Check if adding a link would create a cycle
    // i.e. if the input node can already reach the output node.
    // Adapted from https://en.wikipedia.org/wiki/Depth-first_search
    auto createsCycle = [this](const Pin *in, const Pin *out) {
        std::vector<Node*> pending = { in->parent };
        std::unordered_set<Node*> visited;

        while(!pending.empty()) {
            Node *node = pending.back();
            pending.pop_back();

            if(node == out->parent) return true;
            if(!visited.insert(node).second) continue;

            for(const auto& link : links) {
                Pin *from = PinFromId(link.OutputId);
                if(from->parent != node) continue;

                Pin *to = PinFromId(link.InputId);
                pending.push_back(to->parent);
            }
        }
        return false;
    };

    // Reject input<->input and output<->output links
    if(in->pkind == out->pkind) return false;

    // Handle "New" pins
    if(in->newPin && out->newPin) return false;
    if(in->newPin) {
        if(in->ptype == Pin::type::Any) return !createsCycle(in, out);

        bool btn = ((in->ptype == Pin::type::Button || in->ptype == Pin::type::ButtonPressed || in->ptype == Pin::type::ButtonReleased) && out->ptype == Pin::type::Button);
        if(btn) return true;

        if(in->ptype == out->ptype) return !createsCycle(in, out);
        return false;
    }
    if(out->newPin) {
        if(out->ptype == Pin::type::Any) return !createsCycle(in, out);
        if(in->ptype == out->ptype) return !createsCycle(in, out);
        return false;
    }

    // Button press/released can only be hooks to a Button source
    bool trigger = ((in->ptype == Pin::type::ButtonPressed || in->ptype == Pin::type::ButtonReleased) && out->ptype == Pin::type::Button);

    if(!trigger && in->ptype != out->ptype) return false;

    // Duplicate link
    if(std::any_of(links.begin(), links.end(),
        [&](const auto& link) {
            return link.InputId == in->id && link.OutputId == out->id;
        }))
        return false;

    if(createsCycle(in, out)) return false;

    return true;
}

bool ControllerGraph::NodeHasRoom(ImVec2 pos, ImVec2 size) const
{
    const float spacing = 10.0f;
    for(auto &node: nodes) {
        if(node->placed) {
            ImVec2 otherPos = ed::GetNodePosition(node->id);
            ImVec2 otherSize = ed::GetNodeSize(node->id);

            if(pos.x < otherPos.x + otherSize.x + spacing &&
                pos.x + size.x + spacing > otherPos.x &&
                pos.y < otherPos.y + otherSize.y + spacing &&
                pos.y + size.y + spacing > otherPos.y) {
                return false;
            }
        }
    }
    return true;
}

void ControllerGraph::DrawEditor()
{
    ed::SetCurrentEditor(m_Context);

    if(ImGui::Button("Save")) {
        Save("graph.json");
    }
    ImGui::SameLine();
    if(ImGui::Button("Reload")) {
        if(!Load("graph.json")) {
            oapiAddNotification(OAPINOTIF_ERROR, "Error loading file", "graph.json");
        }
    }
    ImGui::SameLine();
    if(ImGui::Button("Arrange")) {
        ArrangeNodes();
    }
    ImGui::SameLine();
    ImGui::SetNextItemWidth(160.0f);
    if(ImGui::BeginAnimatedCombo("##joysticks", ICON_FA_GAMEPAD" Joysticks", ImGuiComboFlags_HeightLargest)) {
        for(auto &n: nodes) {
            if(dynamic_cast<NodeJoystick *>(n.get())) {
                if(ImGui::Checkbox(n->displayname.c_str(), &n->enabled)) {
                    // Don't take into account for free room checks
                    if(!n->enabled) n->placed = false;
                }
            }
        }
        ImGui::EndAnimatedCombo();
    }
    ImGui::SameLine();
	ImGui::SetNextItemWidth(160.0f);
	if(ImGui::BeginAnimatedCombo("##actions", ICON_FA_SLIDERS" Actions", ImGuiComboFlags_HeightLargest)) {
        for(auto &n: nodes) {
            if(n->IsAction()) {
                if(ImGui::Checkbox(n->displayname.c_str(), &n->enabled)) {
                    // Don't take into account for free room checks
                    if(!n->enabled) n->placed = false;
                }
            }
        }
        ImGui::EndAnimatedCombo();
    }

    ImGui::SameLine();
	ImGui::SetNextItemWidth(160.0f);
	if(ImGui::BeginAnimatedCombo("##modes", ICON_FA_SLIDERS" Modes", ImGuiComboFlags_HeightLargest)) {
        for(auto &n: nodes) {
            if(n->IsMode()) {
                if(ImGui::Checkbox(n->displayname.c_str(), &n->enabled)) {
                    // Don't take into account for free room checks
                    if(!n->enabled) n->placed = false;
                }
            }
        }
        ImGui::EndAnimatedCombo();
    }

    ImGui::Separator();

    ed::Begin("My Editor", ImVec2(0.0, 0.0f));

    const auto filter = [this](const Pin *pin) {
        if(!draggedPin) return true;
        return CanLink(draggedPin, pin);
    };

    // By default, all nodes are created at {0,0}
    // In order not to have a bunch of nodes on top of each other
    // we do a conic sweep until we find enough room to place a new node.
    // Output only nodes are placed on the left, input only to the right
    // and the remaining at the top.
    // It's not great but better than everything being piled up.
    bool allplaced = true;
    ImVec2 barycenter{0.0f,0.0f};
    int npoints = 0;
    for(auto &n: nodes) {
        if(n->enabled) {
            ImVec2 pos = ed::GetNodePosition(n->id);
            n->Draw(filter);
            if(n->placed) {
                npoints++;
                barycenter.x += pos.x;
                barycenter.y += pos.y;
            } else {
                allplaced = false;
            }
        }
    }

    if(!allplaced) {
        if(npoints) {
            barycenter.x /= npoints;
            barycenter.y /= npoints;
        }

        auto findPosition = [&](ImVec2 origin, ImVec2 size, float startAngle) {
            const float angleStep = 5.0f * RAD;
            const float radiusStep = 40.0f;

            for(float radius = 40.0f;; radius += radiusStep) {
                for(float angle = startAngle - 30.0f * RAD;
                     angle <= startAngle + 30.0f * RAD;
                     angle += angleStep) {
                    ImVec2 pos(origin.x + radius * cosf(angle), origin.y + radius * sinf(angle));

                    if(NodeHasRoom(pos, size)) {
                        return pos;
                    }
                }
            }
        };

        for(auto &n : nodes) {
            if(!n->enabled || n->placed)
                continue;

            bool hasOutputs = !n->outputs.empty();
            bool hasInputs  = !n->inputs.empty();

            float angle;

            if(!hasInputs && hasOutputs)
                angle = PI;     // Left
            else if(hasInputs && !hasOutputs)
                angle = 0.0f;   // Right
            else
                angle = -PI05;  // Above

            ImVec2 size = ed::GetNodeSize(n->id);
            ImVec2 pos = findPosition(barycenter, size, angle);

            ed::SetNodePosition(n->id, pos);
            n->placed = true;
        }
        ed::NavigateToContent();
    }

    for(const Link& link : links) {
        Pin *pin = PinFromId(link.OutputId);
        if(!pin) {
            // Protection against invalid JSON
            ed::DeleteLink(link.Id);
        } else {
            ImVec4 color = GetStateColor(pin);
            ed::Link(link.Id, link.InputId, link.OutputId, color);
        }
    }

    if(ed::BeginCreate()) {
        ed::PinId newnodepin;
        if(ed::QueryNewNode(&newnodepin)) {
             draggedPin = PinFromId(newnodepin);
        }

        ed::PinId startPinId, endPinId;
        if(ed::QueryNewLink(&startPinId, &endPinId)) {
            if(startPinId != ed::PinId::Invalid && endPinId != ed::PinId::Invalid) {
                Pin *ip = PinFromId(startPinId);
                Pin *op = PinFromId(endPinId);
                // We need startPinId/ip to be the input pin
                if(ip->pkind != Pin::kind::Input) {
                    std::swap(ip, op);
                    std::swap(startPinId, endPinId);
                }

                if(!CanLink(ip, op)) {
                    ed::RejectNewItem(ImColor(255, 0, 0), 2.0f);
                } else if(ed::AcceptNewItem(ImColor(128, 255, 128), 2.0f)) {
                    if(ip->newPin) {
                        // "Any" types pins get the type of the other pin
                        Pin::type type = ip->ptype;
                        if(type == Pin::type::Any) type = op->ptype;

                        Pin *np = ip->parent->CreateNewInput(type);
                        UpdatePinMapping(np->parent);
                        startPinId = np->id;
                    } else if(op->newPin) {
                        Pin::type type = op->ptype;
                        if(type == Pin::type::Any) type = ip->ptype;

                        Pin *np = op->parent->CreateNewOutput(ip->ptype);
                        UpdatePinMapping(np->parent);
                        endPinId = np->id;
                    }
                    links.push_back({ ed::LinkId(linkidgen++), startPinId, endPinId });
                    ed::Link(links.back().Id, links.back().InputId, links.back().OutputId);
                    TopologicalSort();
                }
            }
        }
    } else {
        draggedPin = NULL;
    }
    ed::EndCreate(); // Wraps up object creation action handling.

    if(ed::BeginDelete()) {
        ed::LinkId linkId = 0;
        while(ed::QueryDeletedLink(&linkId)) {
            if(ed::AcceptDeletedItem()) {
                auto id = std::find_if(links.begin(), links.end(), [linkId](auto& link) { return link.Id == linkId; });
                if(id != links.end()) {
                    dirty = true;
                    links.erase(id);
                }
            }
        }
    }
    ed::EndDelete();


    static ed::LinkId contextLinkId;
    static ed::PinId contextPinId;
    static ImVec2 openPopupPosition;

    // We must call GetMousePos() *before* ed::Suspend() or the position will be wrong
    ImVec2 mousePos = ImGui::GetMousePos();

    ed::Suspend();
    if(ed::ShowPinContextMenu(&contextPinId)) {
        Pin *pin = PinFromId(contextPinId);
        if(pin->cbContextMenu) {
            ImGui::OpenPopup("Pin Context Menu");
        }
    } else if(ed::ShowLinkContextMenu(&contextLinkId)) {
        ImGui::OpenPopup("Link Context Menu");
    } else if(ed::ShowBackgroundContextMenu()) {
        openPopupPosition = mousePos;
        ImGui::OpenPopup("Create New Node");
    }

    if(ImGui::BeginPopup("Link Context Menu"))
    {
        if(ImGui::MenuItem("Delete link")) {
            ed::DeleteLink(contextLinkId);
            dirty = true;
        }
        ImGui::EndPopup();
    }
    if(ImGui::BeginPopup("Pin Context Menu"))
    {
        Pin *pin = PinFromId(contextPinId);

        if(pin->cbContextMenu) pin->cbContextMenu(pin);

        ImGui::EndPopup();
    }
    if(ImGui::BeginPopup("Create New Node"))
    {
        Node *node = nullptr;
        ImGui::TextUnformatted("New Node");
        ImGui::Separator();

        for(auto &ni: nodeFactory.types) {
            const std::string &name = ni.first;
            NodeRole role = ni.second.role;
            if(role == NodeRole::Default && name != NodeTraits<NodeJoystick>::TypeName) {
                if(ImGui::MenuItem(ni.second.name())) {
                    node = ni.second.maker();
                    node->InitDefault(nodeidgen++);
                    node->placed = true;
                    ed::SetNodePosition(node->id, openPopupPosition);
                    AddNode(std::unique_ptr<Node>(node));
                }
            }
        }

        ImGui::EndPopup();
    }

    ed::Resume();
    ed::End();

    ed::SetCurrentEditor(NULL);
}

void ControllerGraph::Update(bool dryrun)
{
    if(dirty) TopologicalSort();

    for(Node *n: nodesSorted) {
        if(n->enabled) {
            n->UpdateInputs();
            n->UpdateOutputs(dryrun);
        }
    }
}

void ControllerGraph::SetFocus(Vessel *vessel)
{
    for(auto &node: nodes) {
        if(NodeVesselClass *n = dynamic_cast<NodeVesselClass *>(node.get())) {
            n->SwitchVessel(vessel);
        }
    }
}
void ControllerGraph::ArrangeNodes(float horizontalSpacing, float verticalSpacing)
{
    if(dirty)
        TopologicalSort();

    // Group nodes by generation, preserving their original order.
    std::map<int, std::vector<Node*>> columns;

    for(auto &n : nodes) {
        if(!n->enabled)
            continue;

        columns[nodeGeneration[n.get()]].push_back(n.get());
    }

    if(columns.empty())
        return;

    // Determine the initial position and maximum width of each column.
    std::map<int, float> columnWidths;

    ImVec2 origin = ed::GetNodePosition(columns.begin()->second.front()->id);

    for(auto &[generation, column] : columns) {
        for(Node *node : column) {
            ImVec2 pos = ed::GetNodePosition(node->id);
            ImVec2 size = ed::GetNodeSize(node->id);

            origin.x = std::min(origin.x, pos.x);
            origin.y = std::min(origin.y, pos.y);

            columnWidths[generation] =
                std::max(columnWidths[generation], size.x);
        }
    }

    // Position nodes column by column.
    float x = origin.x;

    for(auto &[generation, column] : columns) {
        float y = origin.y;

        for(Node *node : column) {
            ImVec2 pos(x, y);

            ed::SetNodePosition(node->id, pos);
            node->placed = true;

            y += ed::GetNodeSize(node->id).y + verticalSpacing;
        }

        x += columnWidths[generation] + horizontalSpacing;
    }

    ed::NavigateToContent();
}

void ControllerGraph::GetJoystickCtrl(float ctrl[15], float airfoils[6])
{
    for(int i = 0; i < 15; i++) {
        ctrl[i] = 0.0f;
    }
    for(int i = 0; i < 6; i++) {
        airfoils[i] = 0.0f;
    }

    for(Node *n: nodesSorted) {
        if(!n->enabled) continue;
        if(IThrusters *th = dynamic_cast<IThrusters *>(n)) {
            th->AddThrustersCtrl(ctrl);
        }
        if(IAirfoil *af = dynamic_cast<IAirfoil *>(n)) {
            af->AddAFCtrl(airfoils);
        }
    }
    for(int i = 0; i < 15; i++) {
        ctrl[i] = std::clamp(ctrl[i], -1.0f, 1.0f);
    }
    for(int i = 0; i < 6; i++) {
        airfoils[i] = std::clamp(airfoils[i], -1.0f, 1.0f);
    }
}

// Kahn's algorithm from https://en.wikipedia.org/wiki/Topological_sorting
void ControllerGraph::TopologicalSort()
{
retry:
    // For the algorithm we need the incoming/outgoing edges for each node
    // but we only know links between pins from the links container.
    // We temporarily reconstruct that information here because we only
    // need it when updating the graph and it's not used anywhere else.
    // We also update here the list of predecessors for each input Pin
    // since the information is handy.

    nodesSorted.clear();
    nodeGeneration.clear();
    std::set<Node *> noincoming;

    struct NodeInfo {
        std::set<Node*> children;
        std::set<Node*> parents;
    };

    std::unordered_map<Node*, NodeInfo> nodeInfo;
    std::unordered_map<Pin*, Node*> pinOwners;

    for(auto &n: nodes) {
        for(Pin& i : n->inputs) {
            i.inputs.clear();
            pinOwners[&i] = n.get();
        }

        for(Pin& o : n->outputs) {
            pinOwners[&o] = n.get();
        }
    
    }
    for(const Link &l: links) {
        Pin *to = PinFromId(l.InputId);
        Pin *from = PinFromId(l.OutputId);

        // Protects against JSON files containing links to pins no longer exposed by a Node
        if(!to || !from) {
            continue;
        }

        Node *parent = pinOwners[from];
        Node *child = pinOwners[to];
        nodeInfo[parent].children.insert(child);
        nodeInfo[child].parents.insert(parent);
        to->inputs.emplace_back(from);
    }

    // Actual algorithm
    for(auto &n: nodes) {
        nodeGeneration[n.get()] = 0;
        if(nodeInfo[n.get()].parents.empty())
            noincoming.insert(n.get());
    }

    while(!noincoming.empty()) {
        const auto &n = noincoming.begin();
        Node *node = *n;
        noincoming.erase(n);
        nodesSorted.push_back(node);
        for(Node *child: nodeInfo[node].children) {
            nodeGeneration[child] = std::max(nodeGeneration[child], nodeGeneration[node] + 1);

            nodeInfo[child].parents.erase(node);
            if(nodeInfo[child].parents.empty())
                noincoming.insert(child);
        }
    }

    // This should not happen but just in case...
    if(nodesSorted.size() != nodes.size()) {
        oapiAddNotification(OAPINOTIF_ERROR, "Cycle detected in controller graph, removing last link");
        links.pop_back();
        goto retry;
    }
    dirty = false;
}

void ControllerGraph::AttachJoystick(Joystick *js)
{
    for(auto& node : nodes) {
        NodeJoystick *jsnode = dynamic_cast<NodeJoystick*>(node.get());

        if(jsnode && !jsnode->IsAttached() && jsnode->CanAttach(js)) {
            jsnode->Attach(js);
            oapiAddNotification(OAPINOTIF_INFO, "Joystick reconnected", js->name.c_str());
            wizard.ResetDetectors(nodes);
            return;
        }
    }

    oapiAddNotification(OAPINOTIF_INFO, "New joystick connected", js->name.c_str());
    auto node = std::make_unique<NodeJoystick>();
    node->InitFromJoystick(js, nodeidgen++);
    AddNode(std::move(node));
    wizard.ResetDetectors(nodes);
}

void ControllerGraph::DetachJoystick(Joystick *js)
{
    for(auto& node : nodes) {
        NodeJoystick *jsnode = dynamic_cast<NodeJoystick*>(node.get());

        if(jsnode && jsnode->GetJoystick() == js) {
            jsnode->Detach();
            oapiAddNotification(OAPINOTIF_INFO, "Joystick disconnected", js->name.c_str());
            wizard.ResetDetectors(nodes);
            return;
        }
    }
}

bool ControllerGraph::HasActionNode(const std::string &type) const
{
    for(auto &n: nodes) {
        if(type == n->GetTypeName()) {
            return true;
        }
    }
    return false;
}

Node *ControllerGraph::GetActionNode(const std::string &type) const
{
    for(auto &n: nodes) {
        if(type == n->GetTypeName()) {
            return n.get();
        }
    }
    assert(0);
    return NULL;
}

Node *ControllerGraph::GetNodeFromId(int id) const
{
    for(auto &n: nodes) {
        if(id == n->id) {
            return n.get();
        }
    }
    return NULL;
}

// Action/Mode nodes always exist. Create the ones missing from the JSON file.
void ControllerGraph::CreateActionNodes()
{
    for(auto &nodeinfo: nodeFactory.types) {
        NodeFactory::NodeInfo ni = nodeinfo.second;
        if((ni.role == NodeRole::Action || ni.role == NodeRole::Mode) && !HasActionNode(nodeinfo.first)) {
            Node *node = ni.maker();
            node->InitDefault(nodeidgen++);
            node->enabled = false;
            AddNode(std::unique_ptr<Node>(node));
        }
    }

    UpdateActionsMap();
}

NodeCustomActionGroup *ControllerGraph::CreateCustomActionGroup(const char *stablename, const char *name, ActionDesc *desc)
{
    for(auto &node: nodes) {
        NodeCustomActionGroup *ag = dynamic_cast<NodeCustomActionGroup *>(node.get());
        if(ag && ag->stablename == stablename) {
            ag->ReconcileDesc(name, desc);
            return ag;
        }
    }

    auto node = std::make_unique<NodeCustomActionGroup>();
    node->InitFromDesc(name, stablename, desc, nodeidgen++);
    NodeCustomActionGroup *ret = node.get();
    AddNode(std::move(node));

    UpdateActionsMap();

    return ret;
}

void ControllerGraph::Save(const char *path)
{
    crude_json::value out;
    for(auto &n: nodes) {
        crude_json::value node;
        n->ToJSON(node);
        out["nodes"].push_back(node);
    }
    for(auto &l: links) {
        crude_json::value link;
        link["id"] = std::to_string((ptrdiff_t)l.Id.AsPointer());
        link["in"] = std::to_string((ptrdiff_t)l.InputId.AsPointer());
        link["out"] = std::to_string((ptrdiff_t)l.OutputId.AsPointer());
        out["links"].push_back(link);
    }

    out["linkidgen"] = std::to_string(linkidgen);
    out["nodeidgen"] = std::to_string(nodeidgen);

    crude_json::value wz;
    wizard.wcfg.ToJSON(wz);
    out["wizard"] = wz;

    out.save(path, 4);
}

void ControllerGraph::Reset()
{
    // Start with a fresh node editor
    ed::DestroyEditor(m_Context);
    ed::Config config;
    config.SettingsFile = NULL;
    m_Context = ed::CreateEditor(&config);
    ed::SetCurrentEditor(m_Context);

    // Remove Nodes that are neither NodeJoysticks, NodeCustomActionGroup or action/mode nodes
    nodes.erase(
        std::remove_if(nodes.begin(), nodes.end(),
            [this](const std::unique_ptr<Node>& node) {
                if(dynamic_cast<NodeJoystick*>(node.get()))
                    return false;
                if(dynamic_cast<NodeCustomActionGroup*>(node.get()))
                    return false;

                auto it = nodeFactory.types.find(node->GetTypeName());
                return it == nodeFactory.types.end() || !(it->second.role == NodeRole::Action || it->second.role == NodeRole::Mode);
            }),
        nodes.end()
    );

    // Reset position of remaining nodes
    for(auto &node: nodes) {
        node->placed = false;
    }

    links.clear();
    linkidgen = 1;

    // Reset node ids just above the highest one still in use.
    nodeidgen = 1;
    for(auto &node: nodes) {
        if(node->id >= nodeidgen) {
            nodeidgen = node->id + 1;
        }
    }
}

bool ControllerGraph::Load(const char *path)
{
    std::pair<crude_json::value, bool> ret = crude_json::value::load(path);
    if(ret.second) {
        // Save attached joysticks so we can reattach them after the graph is recreated
        std::vector<Joystick *> joysticks;
        for(auto &node: nodes) {
            NodeJoystick *njs = dynamic_cast<NodeJoystick *>(node.get());
            if(njs && njs->js) {
                joysticks.push_back(njs->js);
            }
        }

        crude_json::value &json = ret.first;
        nodes.clear();
        links.clear();
        pins.clear();
        nodesSorted.clear();
        linkidgen = std::stoi(json["linkidgen"].get<std::string>());
        nodeidgen = std::stoi(json["nodeidgen"].get<std::string>());
        if(json.contains("nodes")) {
            for(auto &n: json["nodes"].get<crude_json::array>()) {
                const std::string &name = n["typename"].get<std::string>();
                Node *node = nodeFactory.MakeNode(name.c_str());
                if(node == NULL) {
                    oapiAddNotification(OAPINOTIF_ERROR, "Unknown node", name.c_str());
                    continue;
                }
                node->InitFromJSON(n);
                if(n.contains("xpos")) {
                    ImVec2 pos;
                    pos.x = n["xpos"].get<crude_json::number>();
                    pos.y = n["ypos"].get<crude_json::number>();
                    ed::SetNodePosition(node->id, pos);
                    node->placed = true;
                }
                AddNode(std::unique_ptr<Node>(node));
                dirty = true;

            }
        }

        if(json.contains("links")) {
            for(auto &l: json["links"].get<crude_json::array>()) {
                ed::LinkId id = std::stoi(l["id"].get<std::string>());
                ed::PinId inputPinId = std::stoi(l["in"].get<std::string>());
                ed::PinId outputPinId = std::stoi(l["out"].get<std::string>());
                if(PinFromId(inputPinId) && PinFromId(outputPinId)) {
                    links.push_back({ id, inputPinId, outputPinId });
                    dirty = true;
                } else {
                    oapiAddNotification(OAPINOTIF_ERROR, "Invalid link in JSON file");
                }
            }
        }

        if(json.contains("wizard")) {
            wizard.wcfg.FromJSON(json["wizard"], [this](int id) { return GetNodeFromId(id); });
        }

        CreateActionNodes();

        TopologicalSort();

        for(Joystick *js: joysticks) {
            AttachJoystick(js);
        }

        ed::NavigateToContent();
        return true;
    } else {
        CreateActionNodes();
        TopologicalSort();
        return false;
    }

}

void ControllerGraph::GlobalInit()
{
    nodeFactory.Register<NodeJoystick>();
    nodeFactory.Register<NodeCamera>();
    nodeFactory.Register<NodeFilter>();
    nodeFactory.Register<NodeRCSPrograms>();
    nodeFactory.Register<NodeModSelector>();
    nodeFactory.Register<NodeTimeAccel>();
    nodeFactory.Register<NodeRCSCtl>();
    nodeFactory.Register<NodeRCSMode>();
    nodeFactory.Register<NodeKeyBinds>();
    nodeFactory.Register<NodeHat2Buttons>();
    nodeFactory.Register<NodeSequence>();
    nodeFactory.Register<NodeHUDCtl>();
    nodeFactory.Register<NodeHUDMode>();
    nodeFactory.Register<NodeCustomActionGroup>();
    nodeFactory.Register<NodeDLatch>();
    nodeFactory.Register<NodeInvert>();
    nodeFactory.Register<NodeSplitter>();
    nodeFactory.Register<NodeThrusters>();
    nodeFactory.Register<NodeAFCtl>();
    nodeFactory.Register<NodeAFMode>();
    nodeFactory.Register<NodePanelCtl>();
    nodeFactory.Register<NodeMode>();
    nodeFactory.Register<NodeAxis2Btn>();
    nodeFactory.Register<NodeVesselClass>();
}
