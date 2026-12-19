#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodeAFCtl)

class NodeAFCtl : public Node, public IAirfoil
{
public:
    DECLARE_NODE_TRAITS(NodeAFCtl, "Control surfaces")

    InputPin<Pin::type::Button> select;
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
    InputPin<Pin::type::ButtonPressed> afmodeoff;
    InputPin<Pin::type::ButtonPressed> afmodepitch;
    InputPin<Pin::type::ButtonPressed> afmodeon;
    InputPin<Pin::type::ButtonPressed> afmodetoggle;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    void AddAFCtrl(float ctrl[6]) override;
};

DECLARE_MODE_NODE(NodeAFMode)

class NodeAFMode : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeAFMode, "AF mode")

    OutputPin<Pin::type::Button> elevator;
    OutputPin<Pin::type::Button> rudder;
    OutputPin<Pin::type::Button> aileron;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
};
