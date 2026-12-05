#pragma once

#include "Node.h"

DECLARE_NODE(NodeKeyBinds)

class NodeKeyBinds : public Node
{
public:
    struct KeyBind {
        KeyBind(int k = 0, bool c = false, bool a = false, bool s = false) {
            key = k;
            ctrl = c;
            alt = a;
            shift =s;
        }
        int key;
        bool ctrl;
        bool alt;
        bool shift;
    };

    std::vector<KeyBind> keybinds;
public:
    NodeKeyBinds():Node("Key Bindings") {}
    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    void Draw(std::function<bool(const Pin *)> filter) override;
    Pin *CreateNewInput(Pin::type t) override;
    Pin *CreateNewKeyBinding(const KeyBind &kb);

    void ToJSON(crude_json::value &out) override;

    DECLARE_NODE_TRAITS(NodeKeyBinds)
};
