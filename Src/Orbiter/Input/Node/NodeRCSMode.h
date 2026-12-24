#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodeRCSCtl)

class NodeRCSCtl : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeRCSCtl, "RCS control")

    InputPin<Pin::type::Button> select;
    InputPin<Pin::type::ButtonPressed> translation;
    InputPin<Pin::type::ButtonPressed> rotation;
    InputPin<Pin::type::ButtonPressed> off;
    InputPin<Pin::type::ButtonPressed> toggle;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

};

DECLARE_MODE_NODE(NodeRCSMode)

class NodeRCSMode : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeRCSMode, "RCS mode")

    OutputPin<Pin::type::Button> off;
    OutputPin<Pin::type::Button> translation;
    OutputPin<Pin::type::Button> rotation;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
};
