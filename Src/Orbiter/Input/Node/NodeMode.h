#pragma once

#include "Node.h"
#include "Orbiter.h"

DECLARE_NODE(NodeMode)

class NodeMode;
class NodeMenu: public ImGuiDialog
{
    NodeMode *nm = NULL;
public:
    NodeMenu(NodeMode *n):ImGuiDialog("NodeMenu"),nm(n) {}
    void OnDraw() override {}
    void Display() override;
};

class NodeMode : public Node
{
    bool isOpen = false;
    std::unique_ptr<NodeMenu> menu;
    int selection = 0;
    std::function<void(Pin *)> cbPin; // for renaming
public:
    DECLARE_NODE_TRAITS(NodeMode, "Mode")

    InputPin<Pin::type::Button> open;
    InputPin<Pin::type::ButtonPressed> prev;
    InputPin<Pin::type::ButtonPressed> next;

    void ToJSON(crude_json::value &out) override;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    Pin *CreateNewOutput(Pin::type t) override;
    Pin *AddNewMode(const char *mode) {
        Pin *pin = CreateNewOutput(Pin::type::Button);
        pin->displayname = mode;
        return pin;
    }

    void DrawMenu();
};
