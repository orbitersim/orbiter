#include "NodeKeyBinds.h"
#include "Keymap.h"
#include "Orbiter.h"
#include "Vessel.h"

extern Orbiter *g_pOrbiter;
extern Vessel *g_focusobj;

void NodeKeyBinds::RegisterPins()
{
    RegisterNewInputPin("New binding", Pin::type::ButtonPressed);

    // Node::FromJSON saves the template to be able to recover Pin id's, we still need add the Pins
    if(jsonTemplate) {
        if(jsonTemplate->contains("dynin")) {
            for(auto &e: (*jsonTemplate)["dynin"].get<crude_json::array>()) {
                std::string name = e["name"].get<std::string>();
                std::string displayname = e["displayname"].get<std::string>();
                AddInput(name.c_str(), displayname.c_str(), Pin::type::ButtonPressed);

                int key    = std::stoi(e["key"].get<std::string>());
                bool ctrl  = e["ctrl"].get<bool>();
                bool alt   = e["alt"].get<bool>();
                bool shift = e["shift"].get<bool>();

                keybinds.emplace_back(key, ctrl, alt, shift);
            }
        }
    }
}

void NodeKeyBinds::ToJSON(crude_json::value &out)
{
    Node::ToJSON(out);

    // Save the dynamic pins
    crude_json::value dynInputs;
    int idx = 0;
    for(auto &input: inputs) {
        crude_json::value entry;
        entry["name"] = input.stablename;
        entry["displayname"] = input.displayname;

        KeyBind &kb = keybinds[idx++];
        entry["key"]   = std::to_string(kb.key);
        entry["ctrl"]  = kb.ctrl;
        entry["alt"]   = kb.alt;
        entry["shift"] = kb.shift;

        dynInputs.push_back(entry);
    }
    if(inputs.size() > 0) {
        out["dynin"] = dynInputs;
    }
}

void NodeKeyBinds::Draw(std::function<bool(const Pin *)> filter)
{
    if(!enabled) return;

    if(dirty) {
        ComputeLayout();
    }

    ed::BeginNode(id);
    if(grayed) {
        ImGui::TextDisabled("%s", displayname.c_str());
    } else {
        ImGui::TextUnformatted(displayname.c_str());
    }
    ImGui::Spacing();
    ImVec2 hmin = ImGui::GetItemRectMin();
    ImVec2 hmax = ImGui::GetItemRectMax();

    const Keymap &keymap = g_pOrbiter->keymap;
    int k = 0;
    for(Pin &input:inputs) {
        input.Draw(filter);
        
        // Draw the configuration
        ImGui::SameLine();
        WORD key = (WORD)keybinds[k].key;
        char buf[32];
        keymap.PrintStr(buf, key);
        ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 0.0f);
        ImVec2 nopadding{0,0};
        ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, nopadding);

        ImGui::SetNextItemWidth(60);
        ImGui::PushID(k);
        if(ImGui::InputText("##keybind",buf, 32)) {
            uint16_t val;
            if(keymap.ScanStr(buf, val)) {
                keybinds[k].key = (int)val;
            }
        }
        ImGui::SameLine();
        ImGui::Checkbox("Ctrl", &keybinds[k].ctrl);
        ImGui::SameLine();
        ImGui::Checkbox("Alt", &keybinds[k].alt);
        ImGui::SameLine();
        ImGui::Checkbox("Shift", &keybinds[k].shift);
        ImGui::PopID();
        ImGui::PopStyleVar(2);

        k++;
    }

    newIn->Draw(filter);

    ed::EndNode();
}

Pin *NodeKeyBinds::CreateNewInput(Pin::type t)
{
    assert(t == Pin::type::ButtonPressed);
    Pin *p = Node::CreateNewInput(t);
    keybinds.emplace_back();
    return p;
}

Pin *NodeKeyBinds::CreateNewKeyBinding(const KeyBind &kb)
{
    Pin *p = Node::CreateNewInput(Pin::type::ButtonPressed);
    keybinds.emplace_back(kb);
    return p;
}

static char kstate[256] = {0};

void NodeKeyBinds::UpdateOutputs(bool dryrun)
{
    int idx = 0;
    for(auto &input: inputs) {
        if(input.bVal) {
            KeyBind &kb = keybinds[idx];
            kstate[OAPI_KEY_LCONTROL] = 0;
            kstate[OAPI_KEY_LALT] = 0;
            kstate[OAPI_KEY_LSHIFT] = 0;
            if(kb.ctrl)  kstate[OAPI_KEY_LCONTROL] = 0x80;
            if(kb.alt)   kstate[OAPI_KEY_LALT]     = 0x80;
            if(kb.shift) kstate[OAPI_KEY_LSHIFT]   = 0x80;
            g_focusobj->GetModuleInterface()->SendBufferedKey(kb.key, true, kstate);

        }
        idx++;
    }
}
