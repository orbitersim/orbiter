#include "NodeCustomActionGroup.h"

#pragma once

void NodeCustomActionGroup::InitFromDesc(const char *n, const char *stable, ActionDesc *desc, int nodeid)
{
    stablename = stable;
    id = nodeid;
    pinidgen = (id << 16) + 1;
    grayed = false;
    initialized = true;
    displayname = n;

    while(desc->name) {
        if(!AddCustomAction(desc)) {
            oapiAddNotification(OAPINOTIF_ERROR, "Error adding custom action", desc->name);
        }
        desc++;
    }
}

bool NodeCustomActionGroup::AddCustomAction(const ActionDesc *desc) {
    if((desc->eventType & 7) == 0) return false;
    if((desc->eventType & ACTION_EVENTTYPE_ALWAYS) && (desc->eventType & ACTION_EVENTTYPE_BUTTON_CHANGED)) return false;
    if((desc->eventType & ACTION_EVENTTYPE_BUTTON_CHANGED) && (desc->inputType != ACTION_INPUTTYPE_BUTTON)) return false;

    Pin::type type;
    switch(desc->inputType) {
        case ACTION_INPUTTYPE_AXIS:   type = Pin::type::Axis;   break;
        case ACTION_INPUTTYPE_BUTTON: type = Pin::type::Button; break;
        case ACTION_INPUTTYPE_HAT:    type = Pin::type::Hat;    break;
        default: return false;
    }
    // Create the internal name (used for serialization) from the ID so it stays valid if the name is modified later
    char stablename[32];
    snprintf(stablename, 32, "Action%d", desc->id);
    Pin *pin = AddInput(stablename, desc->name, type);
    actions.emplace_back(NodeAction{desc->id, desc->eventType, *pin, false});
    return true;
}

void NodeCustomActionGroup::ReconcileDesc(const char *n, ActionDesc *desc)
{
    displayname = n;

    ActionDesc *backup = desc;

    // Update the names if they changed since the last save (e.g. locale change)
    for(; desc->name; ++desc) {
        auto it = std::find_if(actions.begin(), actions.end(), [&](const NodeAction &a) { return a.id == desc->id; });

        if(it == actions.end())
            continue;

        it->pin.displayname = desc->name;
    }

    desc = backup;
    // Add potentially new actions added since the last save
    for(; desc->name; ++desc) {
        auto it = std::find_if(actions.begin(), actions.end(), [&](const NodeAction &a) { return a.id == desc->id; });

        if(it == actions.end()) {
            AddCustomAction(desc);
        }
    }
}

void NodeCustomActionGroup::SetAction(CbAction cbAction, void *context) {
    // Send 0 values / button released events to prevent stuck controls after switching focus
    if(cbAction != vesselAction)
        DisableOutputs();

    grayed = cbAction == NULL;

    vesselAction = cbAction;
    vesselContext = context;
}

void NodeCustomActionGroup::UpdateOutputs(bool dryrun) {
    if(dryrun) return;
    if(!vesselAction) return;

    for(auto &act: actions) {
        if(act.pin.inputs.size() == 0) continue; // don't bother with unlinked pins

        Pin &pin = act.pin;
        if(act.eventType & ACTION_EVENTTYPE_ALWAYS) {
            Action action;
            action.id = act.id;
            action.eventType = ACTION_EVENTTYPE_ALWAYS;
            switch(pin.ptype) {
                case Pin::type::Button: action.btnState  = pin.bVal;      break;
                case Pin::type::Axis:   action.axisState = pin.fVal;      break;
                case Pin::type::Hat:    action.hatState  = (int)pin.hVal; break;
            }
            vesselAction(&action, vesselContext);
        } else {
            if(act.eventType & ACTION_EVENTTYPE_BUTTON_PRESSED) {
                if(!act.bValPrev && pin.bVal) {
                    Action action;
                    action.id = act.id;
                    action.eventType = ACTION_EVENTTYPE_BUTTON_PRESSED;
                    action.btnState = true;
                    vesselAction(&action, vesselContext);
                }
            }
            if(act.eventType & ACTION_EVENTTYPE_BUTTON_RELEASED) {
                if(act.bValPrev && !pin.bVal) {
                    Action action;
                    action.id = act.id;
                    action.eventType = ACTION_EVENTTYPE_BUTTON_RELEASED;
                    action.btnState = false;
                    vesselAction(&action, vesselContext);
                }
            }
            act.bValPrev = pin.bVal;
        }
    }
}

void NodeCustomActionGroup::DisableOutputs() {
    if(!vesselAction) return;

    for(auto &act: actions) {
        if(act.pin.inputs.size() == 0) continue; // don't bother with unlinked pins

        Pin &pin = act.pin;
        if(act.eventType & ACTION_EVENTTYPE_ALWAYS) {
            Action action;
            action.id = act.id;
            action.eventType = ACTION_EVENTTYPE_ALWAYS;
            switch(pin.ptype) {
                case Pin::type::Button: action.btnState  = false; break;
                case Pin::type::Axis:   action.axisState = 0.0f;  break;
                case Pin::type::Hat:    action.hatState  = 0;     break;
            }
            vesselAction(&action, vesselContext);
        } else {
            if(act.eventType & ACTION_EVENTTYPE_BUTTON_RELEASED) {
                if(act.bValPrev) {
                    Action action;
                    action.id = act.id;
                    action.eventType = ACTION_EVENTTYPE_BUTTON_RELEASED;
                    action.btnState = false;
                    vesselAction(&action, vesselContext);
                }
            }
            act.bValPrev = false;
        }
    }
}

void NodeCustomActionGroup::ToJSON(crude_json::value &out)
{
    out["typename"] = "NodeCustomActionGroup";
    out["actiongroupname"] = displayname;
    out["id"] = std::to_string(id);
    out["enabled"] = enabled;
    out["pinidgen"] = std::to_string(pinidgen);
    out["stablename"] = stablename;

    if(placed) {
        ImVec2 pos = ed::GetNodePosition(id);

        if(pos.x == FLT_MAX) pos.x = 0;
        if(pos.y == FLT_MAX) pos.y = 0;

        out["xpos"] = pos.x;
        out["ypos"] = pos.y;
    }

    for(auto &action: actions) {
        Pin &n = action.pin;
        crude_json::value pin;
        pin["id"] = std::to_string((ptrdiff_t)n.id.AsPointer());
        pin["name"] = n.stablename;
        pin["displayname"] = n.displayname;
        pin["type"] = std::to_string((int)n.ptype);
        pin["inputid"] = std::to_string(action.id);
        pin["eventtype"] = std::to_string(action.eventType);
        out["inputs"].push_back(pin);
    }
}

void NodeCustomActionGroup::RegisterPins()
{
    assert(jsonTemplate);

    if(jsonTemplate->contains("inputs")) {
        grayed = true;
        stablename = (*jsonTemplate)["stablename"].get<std::string>();
        displayname = (*jsonTemplate)["actiongroupname"].get<std::string>();
        for(auto &i: (*jsonTemplate)["inputs"].get<crude_json::array>()) {
            std::string stablename = i["name"].get<std::string>();
            std::string displayname = i["displayname"].get<std::string>();
            enum Pin::type jsontype = (enum Pin::type)stoi(i["type"].get<std::string>());
            int inputid = stoi(i["inputid"].get<std::string>());
            int eventtype = stoi(i["eventtype"].get<std::string>());

            ed::PinId id = std::stoi(i["id"].get<std::string>());
            inputs.emplace_back(stablename, displayname, jsontype, Pin::kind::Input, this, id);
            actions.emplace_back(NodeAction{inputid, eventtype, inputs.back(), false});
        }
    }
}
