#include "NodeAirfoils.h"
#include "Vessel.h"

extern Vessel *g_focusobj;

void NodeAirfoils::RegisterPins()
{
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
}

void NodeAirfoils::UpdateOutputs(bool dryrun)
{
    if(dryrun) return;

    if(elevTrimUp)      g_focusobj->IncTrim(AIRCTRL_ELEVATORTRIM);
    if(elevTrimDown)    g_focusobj->DecTrim(AIRCTRL_ELEVATORTRIM);
    if(rudderTrimRight) g_focusobj->IncTrim(AIRCTRL_RUDDERTRIM);
    if(rudderTrimLeft)  g_focusobj->DecTrim(AIRCTRL_RUDDERTRIM);
}

void NodeAirfoils::AddAFCtrl(float ctrl[6])
{
    ctrl[AIRCTRL_ELEVATOR] += elevator;
    ctrl[AIRCTRL_RUDDER]   += rudder;
    ctrl[AIRCTRL_AILERON]  += aileron;
    ctrl[AIRCTRL_FLAP]     += flap;
    ctrl[AIRCTRL_ELEVATORTRIM] += elevTrim;
    ctrl[AIRCTRL_RUDDERTRIM]   += rudderTrim;
}
