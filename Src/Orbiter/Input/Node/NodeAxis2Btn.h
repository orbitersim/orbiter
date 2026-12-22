#pragma once

#include "Node.h"

DECLARE_NODE(NodeAxis2Btn)

class NodeAxis2Btn : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeAxis2Btn, "Axis > Buttons")

    InputPin<Pin::type::Axis> in;
    OutputPin<Pin::type::Button> high;
    OutputPin<Pin::type::Button> low;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

    Pin *GetPinHigh();
    Pin *GetPinLow();
};
