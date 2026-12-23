#define STRICT 1
#define OAPI_IMPLEMENTATION

#include "Controller.h"
#include "Orbiter.h"
#include "Config.h"
#include "Graph.h"
#define SDL_DISABLE_OLD_NAMES
#include <SDL3/SDL.h>

static_assert(std::is_same_v<SDL_JoystickID, uint32_t>, "SDL_JoystickID is no longer uint32_t");

extern Orbiter* g_pOrbiter;

static void OpenWizardClbk(void *context)
{
    DlgWizard *wz = (DlgWizard *)context;
    oapiOpenDialog(wz);
}

void DlgWizard::OnDraw()
{
    ControllerGraph *graph = InputController::GetGraph();
    if(graph->wizard.DrawWizard(graph)) {
        active = false;
    }
}

static void OpenEditorClbk(void *context)
{
    DlgEditor *ed = (DlgEditor *)context;
    oapiOpenDialog(ed);
}

void DlgEditor::OnDraw()
{
    ControllerGraph *graph = InputController::GetGraph();
    graph->DrawEditor();
}

void InputController::GlobalInit()
{
    dlgWizard = std::make_unique<DlgWizard>();
    dlgEditor = std::make_unique<DlgEditor>();
    ControllerGraph::GlobalInit();
    graph = std::make_unique<ControllerGraph>();

    m_cmdWizard = oapiRegisterCustomCmd((char*)"Joystick configuration wizard", (char*)"Joystick configuration wizard", OpenWizardClbk, dlgWizard.get());
    m_cmdEditor = oapiRegisterCustomCmd((char*)"Joystick expert configuration", (char*)"Joystick expert configuration", OpenEditorClbk, dlgEditor.get());

}

void InputController::GlobalExit()
{
    dlgWizard.reset();
    dlgEditor.reset();
    graph.reset();
    vesselActionGroups.clear();
    currentVessel = NULL;
}

void InputController::GetJoystickCtrl(float ctrl[15], float airfoils[6])
{
    SDL_UpdateJoysticks();
    ScanControllers();
    graph->Update(false);
    graph->GetJoystickCtrl(ctrl, airfoils);
}

// We scan ourselves for now because we still use the Windows message loop instead of SDL event polling
void InputController::ScanControllers()
{
    int count = 0;
    SDL_JoystickID* ids = SDL_GetJoysticks(&count);

    if(!ids)
        return;

    // Check if a known controller has been removed
    for(auto it = joysticks.begin(); it != joysticks.end(); ) {
        if(std::find(ids, ids + count, it->first) == ids + count) {
            graph->DetachJoystick(it->second.get());
            it = joysticks.erase(it);
        } else {
            ++it;
        }
    }

    // Search for new controllers
    for(int i = 0; i < count; ++i) {
        SDL_JoystickID id = ids[i];

        if(joysticks.find(id) != joysticks.end())
            continue;

        auto js = std::make_unique<Joystick>(id);
        if(!js->IsConnected())
            continue;

        js->HoldAxes();
        Joystick *ptr = js.get();
        joysticks.emplace(id, std::move(js));
        graph->AttachJoystick(ptr);
    }

    SDL_free(ids);
}

void InputController::SessionStarted()
{
    vesselActionGroups.clear();
    for(auto &[id, js]: joysticks)
        js->HoldAxes();
}

void InputController::DeleteVessel(Vessel *vessel)
{
    if(vessel == currentVessel) {
        auto [first, last] = vesselActionGroups.equal_range(vessel);
        for(auto it = first; it != last; ++it)
            it->second.actionGroup->SetAction(NULL, NULL);
        currentVessel = NULL;
    }
    vesselActionGroups.erase(vessel);
}

void InputController::FocusChanged(Vessel *newVessel) {
    oapiAddNotification(OAPINOTIF_INFO, "Switching vessel", newVessel->Name());

    // Disable action groups for the current vessel
    {
        auto [first, last] = vesselActionGroups.equal_range(currentVessel);
        for(auto it = first; it != last; ++it) {
            ActionContext &ac = it->second;
            ac.actionGroup->SetAction(NULL, NULL);
        }
    }

    // Enable action groups for the new vessel
    {
        auto [first, last] = vesselActionGroups.equal_range(newVessel);
        for(auto it = first; it != last; ++it) {
            ActionContext &ac = it->second;
            ac.actionGroup->SetAction(ac.cbAction, ac.context);
        }
    }
    currentVessel = newVessel;
    graph->SetFocus(newVessel);
}

ACTIONGROUP_HANDLE InputController::RegisterActionGroup(const char *stablename, const char *name, ActionDesc *actionDesc)
{
    return graph->CreateCustomActionGroup(stablename, name, actionDesc);
}

void InputController::UnregisterActionGroup(ACTIONGROUP_HANDLE h)
{
    NodeCustomActionGroup *ag = (NodeCustomActionGroup *)h;
    if(!graph || !ag) return;

    bool active = false;
    for(auto it = vesselActionGroups.begin(); it != vesselActionGroups.end(); ) {
        if(it->second.actionGroup == ag) {
            active |= it->first == currentVessel;
            it = vesselActionGroups.erase(it);
        } else {
            ++it;
        }
    }

    if(active)
        ag->SetAction(NULL, NULL);
}

void InputController::SubscribeActionGroup(ACTIONGROUP_HANDLE h, Vessel *vessel, CbAction cbAction, void *context)
{
    NodeCustomActionGroup *ag = (NodeCustomActionGroup *)h;
    ActionContext ac{cbAction, context, ag};
    vesselActionGroups.emplace(vessel, ac);

    // FocusChanged won't be called for a vessel that already has focus
    if(vessel == currentVessel) {
        ag->SetAction(cbAction, context);
    }
}
void InputController::UnsubscribeActionGroup(ACTIONGROUP_HANDLE h, Vessel *vessel)
{
    NodeCustomActionGroup *ag = (NodeCustomActionGroup *)h;
    bool found = false;

    auto [it, last] = vesselActionGroups.equal_range(vessel);
    while(it != last) {
        if(it->second.actionGroup == ag) {
            it = vesselActionGroups.erase(it);
            found = true;
        } else {
            ++it;
        }
    }

    // Unhook the vessel if it's currently used
    if(found && vessel == currentVessel) {
        ag->SetAction(NULL, NULL);
    }
}


DLLEXPORT ACTIONGROUP_HANDLE oapiRegisterActionGroup(const char *stablename, const char *name, ActionDesc *actionDesc)
{
    return InputController::RegisterActionGroup(stablename, name, actionDesc);
}
DLLEXPORT void oapiUnregisterActionGroup(ACTIONGROUP_HANDLE h)
{
    InputController::UnregisterActionGroup(h);
}
