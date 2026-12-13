#pragma once

#include "Node.h"

DECLARE_NODE(NodeSequence)

class NodeSequence : public Node
{
    enum class FirstPressed {
        None,
        Mod1,
        Mod2
    };

    FirstPressed firstPressed = FirstPressed::None;

public:
    DECLARE_NODE_TRAITS(NodeSequence, "Sequence detector")

    InputPin<Pin::type::Button> iMod1;
    InputPin<Pin::type::Button> iMod2;
    OutputPin<Pin::type::Button> oMod1then2;
    OutputPin<Pin::type::Button> oMod2then1;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

};
