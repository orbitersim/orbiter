#include "NodeMode.h"
#include "OrbiterAPI.h"

void NodeMenu::Display() {
    if(!nm) return;
    nm->DrawMenu();
}

void NodeMode::RegisterPins()
{
    menu = std::make_unique<NodeMenu>(this);

    cbPin = [this](Pin *pin) {
        char name[64];
        strncpy(name, pin->displayname.c_str(), 64);
        if(ImGui::InputText("##Name", name, 64, ImGuiInputTextFlags_AutoSelectAll | ImGuiInputTextFlags_EnterReturnsTrue)) {
            pin->displayname = name;
            pin->parent->ComputeLayout();
            ImGui::CloseCurrentPopup();
        }
    };

    RegisterPin("Open menu (hold)", open);
    RegisterPin("Next", next);
    RegisterPin("Previous", prev);
    RegisterNewOutputPin("New out", Pin::type::Button);

    // Node::FromJSON saves the template to be able to recover Pin id's, we still need add the Pins
    if(jsonTemplate) {
        if(jsonTemplate->contains("dynout")) {
            for(auto &e: (*jsonTemplate)["dynout"].get<crude_json::array>()) {
                std::string name = e["name"].get<std::string>();
                std::string displayname = e["displayname"].get<std::string>();
                enum Pin::type type = (enum Pin::type)stoi(e["type"].get<std::string>());
                Pin *out = AddOutput(name.c_str(), displayname.c_str(), type);
                out->cbContextMenu = cbPin;
            }
        }
    }
}

Pin *NodeMode::CreateNewOutput(Pin::type t)
{
    Pin *out =  Node::CreateNewOutput(t);
    out->cbContextMenu = cbPin;
    return out;
}


void NodeMode::ToJSON(crude_json::value &out)
{
    Node::ToJSON(out);

    // Save the dynamic pins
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

void NodeMode::UpdateOutputs(bool dryrun)
{
    if(!open || outputs.size() == 0) return;

    if(open && !isOpen) {
        isOpen = true;
        oapiOpenDialog(menu.get());
    }

    if(isOpen && !open) {
        isOpen = false;
        oapiCloseDialog(menu.get());
    }

    if(next) {
        selection = (selection + 1) % outputs.size();
    }
    if(prev) {
        selection = (selection - 1 + outputs.size()) % outputs.size();
    }

    for(size_t i = 0; i < outputs.size(); i++) {
        outputs[i].bVal = i == selection;
    }
}

void NodeMode::DrawMenu()
{
    if(!open) return;

    const ImGuiStyle& style = ImGui::GetStyle();
    ImGuiViewport* vp = ImGui::GetMainViewport();
    ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);

    ImGui::SetNextWindowPos(vp->GetCenter(), ImGuiCond_Always, ImVec2(0.5f, 0.5f));
    ImGui::SetNextWindowSize(ImVec2(360.0f, 0.0f));
    ImGui::SetNextWindowBgAlpha(0.85f);

    ImGuiWindowFlags flags = ImGuiWindowFlags_NoDecoration | ImGuiWindowFlags_NoMove |
                             ImGuiWindowFlags_NoSavedSettings | ImGuiWindowFlags_NoNav |
                             ImGuiWindowFlags_NoFocusOnAppearing;

    ImGui::PushStyleVar(ImGuiStyleVar_WindowPadding, ImVec2(16, 14));
    ImGui::PushStyleVar(ImGuiStyleVar_ItemSpacing,   ImVec2(8, 8));
    if(ImGui::Begin("Mode selection", NULL, flags)) {
        ImGui::TextDisabled("Mode selection");
        ImGui::Separator();

        for(int i = 0; i < outputs.size(); ++i) {
            ImGui::PushID(i);
            if(ImGui::Selectable(outputs[i].displayname.c_str(), i == selection)) {
                selection = i;
            }
            ImGui::PopID();
        }
    }
    ImGui::End();
    ImGui::PopStyleVar(2);
    ImGui::PopFont();
}
