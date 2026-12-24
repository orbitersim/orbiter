#pragma once

#include "Node.h"

DECLARE_NODE(NodeSplitter)

class NodeSplitter : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeSplitter, "Axis splitter")

    InputPin<Pin::type::Axis> in;
    OutputPin<Pin::type::Axis> posOut;
    OutputPin<Pin::type::Axis> negOut;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
};
