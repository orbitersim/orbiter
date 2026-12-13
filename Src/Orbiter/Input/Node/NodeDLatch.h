#pragma once

#include "Node.h"

DECLARE_NODE(NodeDLatch)

class NodeDLatch : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeDLatch, "D Latch")

    InputPin<Pin::type::Button> enable;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

    Pin *CreateNewInput(Pin::type t) override;
    Pin *CreateNewOutput(Pin::type t) override;
    void ToJSON(crude_json::value &out) override;

};
