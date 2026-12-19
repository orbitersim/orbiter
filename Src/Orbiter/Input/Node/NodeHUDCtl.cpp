#include "NodeHUDCtl.h"
#include "Pane.h"

extern Pane *g_pane;

void NodeHUDCtl::RegisterPins()
{
    // /!\ Show must be the first pin registered
    RegisterPinWithDefault("Show (hold)", Show, true);
    RegisterPin("Toggle on/off", Toggle);
    RegisterPin("Switch mode", Switch);
    RegisterPin("Orbit mode", Orbit);
    RegisterPin("Surface mode", Surface);
    RegisterPin("Docking mode", Docking);
    RegisterPin("Cycle colour", ToggleColour);
    RegisterPinWithDefault("Intensity", Intensity, 1.0f);
}

void NodeHUDCtl::UpdateOutputs(bool dryrun)
{
    if(dryrun) return;

    // /!\ Show must be the first pin registered for it to be at index 0
    if(inputs[0].inputs.size() > 0)
        g_pane->ShowHUD(Show);

    if(Toggle) {
        g_pane->ToggleHUD();
    }
    if(Switch) {
        g_pane->SwitchHUDMode();
    }
    if(Orbit) {
        g_pane->SetHUDMode(HUD_ORBIT);
    }
    if(Surface) {
        g_pane->SetHUDMode(HUD_SURFACE);
    }
    if(Docking) {
        g_pane->SetHUDMode(HUD_DOCKING);
    }
    if(ToggleColour) {
        g_pane->ToggleHUDColour();
    }

    double currentIntensity = g_pane->HudIntens();
    if(fabs(Intensity - currentIntensity) > 0.01) {
        g_pane->SetHUDIntens(Intensity);
    }
}


void NodeHUDMode::RegisterPins()
{
    RegisterPin("Orbit", OutOrbit);
    RegisterPin("Surface", OutSurface);
    RegisterPin("Docking", OutDocking);
}

void NodeHUDMode::UpdateOutputs(bool dryrun)
{
    int mode = g_pane->GetHUDMode();
    OutOrbit   = mode == HUD_ORBIT;
    OutDocking = mode == HUD_DOCKING;
    OutSurface = mode == HUD_SURFACE;
}
