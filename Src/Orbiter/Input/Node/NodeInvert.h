#pragma once

#include "Node.h"

DECLARE_NODE(NodeInvert)

class NodeInvert : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeInvert, "Inverter")

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

    Pin *CreateNewInput(Pin::type t) override;
    Pin *CreateNewOutput(Pin::type t) override;
    void ToJSON(crude_json::value &out) override;

};
