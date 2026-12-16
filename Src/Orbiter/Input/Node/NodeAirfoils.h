#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodeAirfoils)

class NodeAirfoils : public Node, public IAirfoil
{
public:
    DECLARE_NODE_TRAITS(NodeAirfoils, "Control surfaces")

    InputPin<Pin::type::Axis> elevator;
    InputPin<Pin::type::Axis> rudder;
    InputPin<Pin::type::Axis> aileron;
    InputPin<Pin::type::Axis> flap;
    InputPin<Pin::type::Axis> elevTrim;
    InputPin<Pin::type::Axis> rudderTrim;
    InputPin<Pin::type::Button> elevTrimUp;
    InputPin<Pin::type::Button> elevTrimDown;
    InputPin<Pin::type::Button> rudderTrimLeft;
    InputPin<Pin::type::Button> rudderTrimRight;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    void AddAFCtrl(float ctrl[6]) override;
};
