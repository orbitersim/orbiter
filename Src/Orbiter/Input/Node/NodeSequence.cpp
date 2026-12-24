#include "NodeSequence.h"

void NodeSequence::RegisterPins()
{
    RegisterPin("A", iMod1);
    RegisterPin("B", iMod2);
    RegisterPin("A>B", oMod1then2);
    RegisterPin("B>A", oMod2then1);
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
