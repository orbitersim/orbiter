#include "NodeSequence.h"

void NodeSequence::RegisterPins()
{
    RegisterPin("Mod1", iMod1);
    RegisterPin("Mod2", iMod2);
    RegisterPin("Mod1>2", oMod1then2);
    RegisterPin("Mod2>1", oMod2then1);
}

void NodeSequence::UpdateOutputs(bool dryrun)
{
    oMod1then2 = false;
    oMod2then1 = false;

    if (!iMod1 && !iMod2) {
        // Both released: reset sequence
        firstPressed = FirstPressed::None;
        return;
    }

    if (iMod1 && !iMod2) {
        // Only Mod1 is held
        firstPressed = FirstPressed::Mod1;
        return;
    }

    if (!iMod1 && iMod2) {
        // Only Mod2 is held
        firstPressed = FirstPressed::Mod2;
        return;
    }

    // Both buttons are held
    switch (firstPressed) {
        case FirstPressed::Mod1:
            oMod1then2 = true;
            break;

        case FirstPressed::Mod2:
            oMod2then1 = true;
            break;

        default:
            // Both pressed simultaneously: no defined order
            break;
    }
}
