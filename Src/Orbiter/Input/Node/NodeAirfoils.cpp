#include "NodeAirfoils.h"
#include "Vessel.h"

extern Vessel *g_focusobj;

void NodeAFCtl::RegisterPins()
{
    RegisterPinWithDefault("Master select", select, true);
    RegisterPin("Elevator", elevator);
    RegisterPin("Rudder", rudder);
    RegisterPin("Aileron", aileron);
    RegisterPin("Flap", flap);
    RegisterPin("Elevator Trim", elevTrim);
    RegisterPin("Rudder Trim", rudderTrim);
    RegisterPin("Elevator Trim Up", elevTrimUp);
    RegisterPin("Elevator Trim Down", elevTrimDown);
    RegisterPin("Rudder Trim Left", rudderTrimLeft);
    RegisterPin("Rudder Trim Right", rudderTrimRight);

    RegisterPin("Disable control surfaces", afmodeoff);
    RegisterPin("Enable pitch control", afmodepitch);
    RegisterPin("Enable control surfaces", afmodeon);
    RegisterPin("Toggle control surfaces on/off", afmodetoggle);
}

void NodeAFCtl::UpdateOutputs(bool dryrun)
{
    if(dryrun || !select) return;

    if(elevTrimUp)      g_focusobj->IncTrim(AIRCTRL_ELEVATORTRIM);
    if(elevTrimDown)    g_focusobj->DecTrim(AIRCTRL_ELEVATORTRIM);
    if(rudderTrimRight) g_focusobj->IncTrim(AIRCTRL_RUDDERTRIM);
    if(rudderTrimLeft)  g_focusobj->DecTrim(AIRCTRL_RUDDERTRIM);

    if(afmodeoff)    g_focusobj->SetADCtrlMode(0);
    if(afmodepitch)  g_focusobj->SetADCtrlMode(1);
    if(afmodeon)     g_focusobj->SetADCtrlMode(7);
    if(afmodetoggle) g_focusobj->ToggleADCtrlMode();
}

void NodeAFCtl::AddAFCtrl(float ctrl[6])
{
    if(!select) return;

    ctrl[AIRCTRL_ELEVATOR] += elevator;
    ctrl[AIRCTRL_RUDDER]   += rudder;
    ctrl[AIRCTRL_AILERON]  += aileron;
    ctrl[AIRCTRL_FLAP]     += flap;
    ctrl[AIRCTRL_ELEVATORTRIM] += elevTrim;
    ctrl[AIRCTRL_RUDDERTRIM]   += rudderTrim;
}

void NodeAFMode::RegisterPins()
{
    RegisterPin("Elevator enabled", elevator);
    RegisterPin("Rudder enabled", rudder);
    RegisterPin("Aileron enabled", aileron);
}

void NodeAFMode::UpdateOutputs(bool dryrun)
{
    int ctrlsurfmode = g_focusobj->GetADCtrlMode();

    elevator = (ctrlsurfmode & 1) != 0;
    rudder   = (ctrlsurfmode & 2) != 0;
    aileron  = (ctrlsurfmode & 4) != 0;
}
