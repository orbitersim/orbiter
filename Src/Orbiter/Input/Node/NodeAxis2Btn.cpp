#include "NodeAxis2Btn.h"

void NodeAxis2Btn::RegisterPins()
{
    RegisterPin("Axis", in);
    RegisterPin("High", high);
    RegisterPin("Low", low);
}

Pin *NodeAxis2Btn::GetPinHigh()
{
    return &outputs[0];
}
Pin *NodeAxis2Btn::GetPinLow()
{
    return &outputs[1];
}

void NodeAxis2Btn::UpdateOutputs(bool dryrun)
{
    high = in >  0.6f;
    low  = in < -0.6f;
}
