#include "NodePanelCtl.h"
#include "Pane.h"
#include "TimeData.h"

extern Pane *g_pane;
extern TimeData td;

void NodePanelCtl::RegisterPins()
{
    RegisterPinWithDefault("Master select", select, true);
    RegisterPin("Move left", switchleft);
    RegisterPin("Move right", switchright);
    RegisterPin("Move up", switchup);
    RegisterPin("Move down", switchdown);
    RegisterPin("Hat movement", switchhat);

    RegisterPin("Horizontal scroll", shiftx);
    RegisterPin("Vertical scroll", shifty);
    RegisterPin("Hat scrolling", shifthat);

    RegisterPin("No panel", nopanel);
    RegisterPin("Glass cockpit", mfdonly);
    RegisterPin("2D panel", panel2d);
    RegisterPin("Virtual cockpit", virtualcockpit);
    RegisterPin("Toggle panel mode", togglepanel);
}

void NodePanelCtl::UpdateOutputs(bool dryrun)
{
    if(!select || dryrun) return;

    float sx = shiftx;
    float sy = shifty;
    if(shifthat != Pin::hat::CENTERED) {
        if(shifthat & Pin::hat::UP)    sy += 1.0f;
        if(shifthat & Pin::hat::DOWN)  sy -= 1.0f;
        if(shifthat & Pin::hat::LEFT)  sx -= 1.0f;
        if(shifthat & Pin::hat::RIGHT) sx += 1.0f;
    }

    if(sx != 0.0 || sy != 0.0) {
    	g_pane->ShiftPanel (sx * td.SysDT * 600.0, sy * td.SysDT * 600.0);
    }


    if(switchleft)     g_pane->SwitchPanel(0);
    if(switchright)    g_pane->SwitchPanel(1);
    if(switchup)       g_pane->SwitchPanel(2);
    if(switchdown)     g_pane->SwitchPanel(3);

    if(switchhat != Pin::hat::CENTERED) {
        if(switchhat & Pin::hat::UP)    g_pane->SwitchPanel(2);
        if(switchhat & Pin::hat::DOWN)  g_pane->SwitchPanel(3);
        if(switchhat & Pin::hat::LEFT)  g_pane->SwitchPanel(0);
        if(switchhat & Pin::hat::RIGHT) g_pane->SwitchPanel(1);
    }

    if(nopanel)        g_pane->SetPanelMode(0);
    if(mfdonly)        g_pane->SetPanelMode(1);
    if(panel2d)        g_pane->SetPanelMode(2);
    if(virtualcockpit) g_pane->SetPanelMode(3);
    if(togglepanel)    g_pane->TogglePanelMode();
}
