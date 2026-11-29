#pragma once

#include "Node.h"

DECLARE_NODE(NodeFilter)

class NodeFilter : public Node
{
public:
    InputPin<Pin::type::Button> enable;

    NodeFilter():Node("Filter") {}
    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

    Pin *CreateNewInput(Pin::type t) override;
    Pin *CreateNewOutput(Pin::type t) override;
    void ToJSON(crude_json::value &out) override;

    DECLARE_NODE_TRAITS(NodeFilter)
};
