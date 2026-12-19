#include "NodeThrusters.h"
#include "Orbiter.h"
#include "Vessel.h"
#include "TimeData.h"

extern Vessel *g_focusobj;
extern TimeData td;

void NodeThrusters::RegisterPins()
{
    RegisterPinWithDefault("Master select", select, true);
    RegisterPin("Main/retro engine", mainretro);
    RegisterPin("Hover engine", hover);
    RegisterPin("Pitch", pitch);
    RegisterPin("Yaw", yaw);
    RegisterPin("Bank", bank);
    RegisterPin("Translate horizontally", transH);
    RegisterPin("Translate vertically", transV);
    RegisterPin("Translate forward/backward", transFB);

    RegisterPin("Full main thrust", fullMainThrust);
    RegisterPin("Full retro thrust", fullRetroThrust);
    RegisterPin("Increase main thrust", incMainThrust);
    RegisterPin("Decrease main thrust", decMainThrust);
    RegisterPin("Increase hover thrust", incHoverThrust);
    RegisterPin("Decrease hover thrust", decHoverThrust);
    RegisterPin("Kill main/retro thrust", killMainRetro);
}

void NodeThrusters::UpdateOutputs(bool dryrun)
{
    if(dryrun || !select) return;

    if(incMainThrust)   g_focusobj->IncMainRetroLevel( 0.2 * td.SimDT);
    if(decMainThrust)   g_focusobj->IncMainRetroLevel(-0.2 * td.SimDT);
    if(fullMainThrust)  g_focusobj->OverrideMainLevel( 1.0);
    if(fullRetroThrust) g_focusobj->OverrideMainLevel(-1.0);
    if(incHoverThrust)  g_focusobj->IncThrusterGroupLevel(THGROUP_HOVER,  0.2 * td.SimDT);
    if(decHoverThrust)  g_focusobj->IncThrusterGroupLevel(THGROUP_HOVER, -0.2 * td.SimDT);
    if(killMainRetro) { g_focusobj->SetThrusterGroupLevel(THGROUP_MAIN,  0.0);
                        g_focusobj->SetThrusterGroupLevel(THGROUP_RETRO, 0.0); }
}

void NodeThrusters::AddThrustersCtrl(float ctrl[15])
{
    if(!select) return;

    auto pos = [](float f) { return f > 0.0f ?  f : 0.0f; };
    auto neg = [](float f) { return f < 0.0f ? -f : 0.0f; };

    ctrl[THGROUP_MAIN]          += pos(mainretro);
    ctrl[THGROUP_RETRO]         += neg(mainretro);
    ctrl[THGROUP_HOVER]         += pos(hover);
    ctrl[THGROUP_ATT_PITCHUP]   += pos(pitch);
    ctrl[THGROUP_ATT_PITCHDOWN] += neg(pitch);
    ctrl[THGROUP_ATT_YAWLEFT]   += neg(yaw);
    ctrl[THGROUP_ATT_YAWRIGHT]  += pos(yaw);
    ctrl[THGROUP_ATT_BANKLEFT]  += neg(bank);
    ctrl[THGROUP_ATT_BANKRIGHT] += pos(bank);
    ctrl[THGROUP_ATT_LEFT]      += neg(transH);
    ctrl[THGROUP_ATT_RIGHT]     += pos(transH);
    ctrl[THGROUP_ATT_UP]        += neg(transV);
    ctrl[THGROUP_ATT_DOWN]      += pos(transV);
    ctrl[THGROUP_ATT_FORWARD]   += pos(transFB);
    ctrl[THGROUP_ATT_BACK]      += neg(transFB);
}
