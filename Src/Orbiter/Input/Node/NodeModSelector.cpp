#include "NodeModSelector.h"

void NodeModSelector::RegisterPins()
{
    RegisterPin("A", iMod1);
    RegisterPin("B", iMod2);
    RegisterPin("None", oNone);
    RegisterPin("A only", oMod1);
    RegisterPin("B only", oMod2);
    RegisterPin("Both", oMod12);
}

void NodeModSelector::UpdateOutputs(bool dryrun)
{
    oNone = !iMod1 && !iMod2;
    oMod1 =  iMod1 && !iMod2;
    oMod2 = !iMod1 &&  iMod2;
    oMod12 =  iMod1 &&  iMod2;
}
