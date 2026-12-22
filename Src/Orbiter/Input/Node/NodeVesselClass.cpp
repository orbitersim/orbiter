#include "NodeVesselClass.h"
#include "Psys.h"
#include "Vessel.h"

extern PlanetarySystem *g_psys;
extern Vessel *g_focusobj;

void NodeVesselClass::RegisterPins()
{
    // Node::FromJSON saves the template to be able to recover Pin id's, we still need add the Pins
    if(jsonTemplate) {
        if(jsonTemplate->contains("dynout")) {
            for(auto &e: (*jsonTemplate)["dynout"].get<crude_json::array>()) {
                std::string name = e["name"].get<std::string>();
                std::string displayname = e["displayname"].get<std::string>();
                enum Pin::type type = (enum Pin::type)stoi(e["type"].get<std::string>());
                AddOutput(name.c_str(), displayname.c_str(), type);
            }
        }
    }

    if(g_psys) {
        size_t nvessel = g_psys->nVessel();
        for(size_t i = 0; i < nvessel; i++) {
            Vessel *v = g_psys->GetVessel(i);
            // CreateVesselClassPin ignores duplicates and non focusable vessels
            CreateVesselClassPin(v);
        }
    }

    if(g_focusobj) SwitchVessel(g_focusobj);
}


void NodeVesselClass::ToJSON(crude_json::value &out)
{
    Node::ToJSON(out);

    if(outputs.size() > 0) {
        crude_json::value dynOutputs;
        for(auto &output: outputs) {
            crude_json::value entry;
            entry["name"] = output.stablename;
            entry["displayname"] = output.displayname;
            entry["type"] = std::to_string((int)output.ptype);

            dynOutputs.push_back(entry);
        }
        out["dynout"] = dynOutputs;
    }
}

Pin *NodeVesselClass::GetOrCreateClassPin(const char *vclass)
{
    for(auto &output: outputs) {
        if(output.stablename == vclass) return &output;
    }
    Pin *pin = CreateNewOutput(Pin::type::Button);
    pin->displayname = vclass;
    pin->stablename = vclass;
    return pin;
}

Pin *NodeVesselClass::CreateVesselClassPin(Vessel *vessel)
{
    if(!vessel->GetEnableFocus()) return NULL;

    const char *vclass = vessel->ClassName();
    bool found = false;
    for(auto &output: outputs) {
        if(output.stablename == vclass) {
            found = true;
            break;
        }
    }

    if(!found) {
        Pin *pin = CreateNewOutput(Pin::type::Button);
        pin->displayname = vclass;
        pin->stablename = vclass;
        return pin;
    }
    return NULL;
}

void NodeVesselClass::SwitchVessel(Vessel *vessel)
{
    const char *vclass = vessel->ClassName();
    bool found = false;
    for(auto &output: outputs) {
        if(output.stablename == vclass) {
            output.bVal = true;
            found = true;
        } else {
            output.bVal = false;
        }
    }

    if(!found) {
        if(Pin *pin = CreateVesselClassPin(vessel)) {
            pin->displayname = vclass;
            pin->stablename = vclass;
            outputs.back().bVal = true;
        }
    }
}

void NodeVesselClass::UpdateOutputs(bool dryrun)
{
    // Done in SwitchVesselClass
}
