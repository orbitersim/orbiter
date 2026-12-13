#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodeRCSMode)

class NodeRCSMode : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeRCSMode, "RCS mode")

    InputPin<Pin::type::Button> select;
    InputPin<Pin::type::ButtonPressed> translation;
    InputPin<Pin::type::ButtonPressed> rotation;
    InputPin<Pin::type::ButtonPressed> off;
    InputPin<Pin::type::ButtonPressed> toggle;
    OutputPin<Pin::type::Button> outTranslation;
    OutputPin<Pin::type::Button> outRotation;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

};
