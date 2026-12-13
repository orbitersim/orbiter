#include "NodeHat2Buttons.h"
#include "IconsFontAwesome6.h"

void NodeHat2Buttons::RegisterPins()
{
    RegisterPin("Hat", in);
    RegisterPin(ICON_FA_ARROW_UP, up);
    RegisterPin(ICON_FA_ARROW_DOWN, down);
    RegisterPin(ICON_FA_ARROW_LEFT, left);
    RegisterPin(ICON_FA_ARROW_RIGHT, right);
}

Pin *NodeHat2Buttons::GetPinUp()
{
    return &outputs[0];
}
Pin *NodeHat2Buttons::GetPinDown()
{
    return &outputs[1];
}
Pin *NodeHat2Buttons::GetPinLeft()
{
    return &outputs[2];
}
Pin *NodeHat2Buttons::GetPinRight()
{
    return &outputs[3];
}

void NodeHat2Buttons::UpdateOutputs(bool dryrun)
{
    up = in & Pin::hat::UP;
    down = in & Pin::hat::DOWN;
    left = in & Pin::hat::LEFT;
    right = in & Pin::hat::RIGHT;
}
