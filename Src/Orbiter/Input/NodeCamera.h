#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodeCamera)

class NodeCamera : public Node
{
public:
    InputPin<Pin::type::Button> select;
    InputPin<Pin::type::Hat> hat;
    InputPin<Pin::type::Axis> rotX;
    InputPin<Pin::type::Axis> rotY;
    InputPin<Pin::type::ButtonPressed> reset;
    InputPin<Pin::type::ButtonPressed> toggleView;

    NodeCamera():Node("Camera movement") {}
    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

    DECLARE_NODE_TRAITS(NodeCamera)
};
