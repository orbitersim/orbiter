#pragma once

#include "Node.h"

DECLARE_NODE(NodeHat2Buttons)

class NodeHat2Buttons : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeHat2Buttons, "Hat > Buttons")

    InputPin<Pin::type::Hat> in;
    OutputPin<Pin::type::Button> up;
    OutputPin<Pin::type::Button> down;
    OutputPin<Pin::type::Button> left;
    OutputPin<Pin::type::Button> right;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

    Pin *GetPinUp();
    Pin *GetPinDown();
    Pin *GetPinLeft();
    Pin *GetPinRight();

};
