#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodeThrusters)

class NodeThrusters : public Node, public IThrusters
{
public:
    DECLARE_NODE_TRAITS(NodeThrusters, "Thrusters")

    InputPin<Pin::type::Button> select;
    InputPin<Pin::type::Axis> mainretro;
    InputPin<Pin::type::Axis> hover;
    InputPin<Pin::type::Axis> pitch;
    InputPin<Pin::type::Axis> yaw;
    InputPin<Pin::type::Axis> bank;
    InputPin<Pin::type::Axis> transH;
    InputPin<Pin::type::Axis> transV;
    InputPin<Pin::type::Axis> transFB;
    InputPin<Pin::type::Button> fullMainThrust;
    InputPin<Pin::type::Button> fullRetroThrust;
    InputPin<Pin::type::Button> incMainThrust;
    InputPin<Pin::type::Button> decMainThrust;
    InputPin<Pin::type::Button> incHoverThrust;
    InputPin<Pin::type::Button> decHoverThrust;
    InputPin<Pin::type::ButtonPressed> killMainRetro;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    void AddThrustersCtrl(float ctrl[15]) override;
};
