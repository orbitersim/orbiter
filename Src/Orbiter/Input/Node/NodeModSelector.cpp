#include "NodeModSelector.h"

void NodeModSelector::RegisterPins()
{
    RegisterPin("Mod1", iMod1);
    RegisterPin("Mod2", iMod2);
    RegisterPin("None", oNone);
    RegisterPin("Mod1", oMod1);
    RegisterPin("Mod2", oMod2);
    RegisterPin("Both", oMod12);
}

void NodeModSelector::UpdateOutputs(bool dryrun)
{
    oNone = !iMod1 && !iMod2;
    oMod1 =  iMod1 && !iMod2;
    oMod2 = !iMod1 &&  iMod2;
    oMod12 =  iMod1 &&  iMod2;
}
