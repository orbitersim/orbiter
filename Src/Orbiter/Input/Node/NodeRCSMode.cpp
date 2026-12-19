#include "NodeRCSMode.h"
#include "Vessel.h"

extern Vessel *g_focusobj;

void NodeRCSCtl::RegisterPins()
{
    RegisterPinWithDefault("Select", select, true);
    RegisterPin("Translation", translation);
    RegisterPin("Rotation", rotation);
    RegisterPin("Off", off);
    RegisterPin("Toggle rotation/translation", toggle);
}

void NodeRCSCtl::UpdateOutputs(bool dryrun)
{
    if(!select || dryrun) return;

    if(translation) g_focusobj->SetAttMode(2);
    if(rotation)    g_focusobj->SetAttMode(1);
    if(off)         g_focusobj->SetAttMode(0);
    if(toggle)      g_focusobj->ToggleAttMode();
}


void NodeRCSMode::RegisterPins()
{
    RegisterPin("Off", off);
    RegisterPin("RCS translation", translation);
    RegisterPin("RCS rotation", rotation);
}

void NodeRCSMode::UpdateOutputs(bool dryrun)
{
    int mode = g_focusobj->AttMode();
    off = mode == 0;
    rotation = (mode & 1) !=0;
    translation = (mode & 2) !=0;
}
