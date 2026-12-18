#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodeHUDCtl)

class NodeHUDCtl : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeHUDCtl, "HUD control")

    InputPin<Pin::type::Button> Show;
    InputPin<Pin::type::ButtonPressed> Toggle;
    InputPin<Pin::type::ButtonPressed> Switch;
    InputPin<Pin::type::ButtonPressed> Orbit;
    InputPin<Pin::type::ButtonPressed> Surface;
    InputPin<Pin::type::ButtonPressed> Docking;
    InputPin<Pin::type::ButtonPressed> ToggleColour;
    InputPin<Pin::type::Axis> Intensity;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

};

DECLARE_MODE_NODE(NodeHUDMode)

class NodeHUDMode : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeHUDMode, "HUD mode")

    OutputPin<Pin::type::Button> OutOrbit;
    OutputPin<Pin::type::Button> OutSurface;
    OutputPin<Pin::type::Button> OutDocking;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
};
