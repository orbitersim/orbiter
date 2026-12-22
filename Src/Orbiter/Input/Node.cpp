#include "Node.h"

Node::Node(const char *n) {
    dirty = true;
    displayname = n;
}

Pin *Node::AddInput(const char *sname, const char *dname, Pin::type type) {
    dirty = true;

    if(jsonTemplate) {
        if(jsonTemplate->contains("inputs")) {
            for(auto &i: (*jsonTemplate)["inputs"].get<crude_json::array>()) {
                std::string stablename = i["name"].get<std::string>();
                enum Pin::type jsontype = (enum Pin::type)stoi(i["type"].get<std::string>());
                if(type == jsontype && stablename == sname) {
                    ed::PinId id = std::stoi(i["id"].get<std::string>());
                    inputs.emplace_back(sname, dname, type, Pin::kind::Input, this, id);
                    return &inputs.back();
                }
            }
        }
    }

    inputs.emplace_back(sname, dname, type, Pin::kind::Input, this, pinidgen++);
    return &inputs.back();
}
Pin *Node::AddOutput(const char *sname, const char *dname, Pin::type type) {
    dirty = true;

    if(jsonTemplate) {
        if(jsonTemplate->contains("outputs")) {
            for(auto &o: (*jsonTemplate)["outputs"].get<crude_json::array>()) {
                std::string stablename = o["name"].get<std::string>();
                enum Pin::type jsontype = (enum Pin::type)stoi(o["type"].get<std::string>());
                if(type == jsontype && stablename == sname) {
                    ed::PinId id = std::stoi(o["id"].get<std::string>());
                    outputs.emplace_back(sname, dname, type, Pin::kind::Output, this, id);
                    Pin *ret = &outputs.back();
                    if(o.contains("deadzone")) {
                        float deadzone = o["deadzone"].get<crude_json::number>();
                        ret->context.deadzone = deadzone;
                    }
                    if(o.contains("saturation")) {
                        float saturation = o["saturation"].get<crude_json::number>();
                        ret->context.saturation = saturation;
                    }
                    if(o.contains("rescale")) {
                        bool rescale = o["rescale"].get<crude_json::boolean>();
                        ret->context.rescale = rescale;
                    }

                    return ret;
                }
            }
        }
    }

    outputs.emplace_back(sname, dname, type, Pin::kind::Output, this, pinidgen++);
    return &outputs.back();
}

Pin *Node::GetInputPinFromName(const char *sname)
{
    for(auto &pin: inputs) {
        if(pin.stablename == sname)
            return &pin;
    }
    return NULL;
}

Pin *Node::GetOutputPinFromName(const char *sname)
{
    for(auto &pin: outputs) {
        if(pin.stablename == sname)
            return &pin;
    }
    return NULL;
}

void Node::ComputeLayout() {
    // If there are both "New" input and output pins,
    // we want them to be aligned at the bottom of the node
    if(newIn && newOut) {
        int ni = inputs.size();
        int no = outputs.size();
        dummyoutputs = 0;
        dummyinputs = 0;
        if(ni > no) {
            dummyoutputs = ni - no;
        } else if(ni < no) {
            dummyinputs = no - ni;
        }
    }


    bool hasInputs = false;
    bool hasOutputs = false;
    float widthName = ImGui::CalcTextSize(displayname.c_str()).x;

    float maxWidthInput = 0.0f;
    for(Pin &input: inputs) {
        hasInputs = true;
        float sz = ImGui::CalcTextSize(input.displayname.c_str()).x;
        if(sz > maxWidthInput) maxWidthInput = sz;
    }
    if(newIn) {
        hasInputs = true;
        float sz = ImGui::CalcTextSize(newIn->displayname.c_str()).x;
        if(sz > maxWidthInput) maxWidthInput = sz;
    }

    maxWidthOutput = 0.0f;
    for(Pin &output: outputs) {
        hasOutputs = true;
        float sz = ImGui::CalcTextSize(output.displayname.c_str()).x;
        if(sz > maxWidthOutput) maxWidthOutput = sz;
    }
    if(newOut) {
        hasOutputs = true;
        float sz = ImGui::CalcTextSize(newOut->displayname.c_str()).x;
        if(sz > maxWidthOutput) maxWidthOutput = sz;
    }

    ImGuiStyle& style = ImGui::GetStyle();

    extraspacing = widthName - maxWidthInput - maxWidthOutput;

    if(hasInputs && hasOutputs) {
        extraspacing -= 2.0f * ImGui::GetTextLineHeight() + 3.0f * style.ItemSpacing.x;
        extraspacing -= 2.0f * ImGui::GetTextLineHeight() + 3.0f * style.ItemSpacing.x;
    } else if(hasInputs) {
        extraspacing -= ImGui::GetTextLineHeight() + 2.0f * style.ItemSpacing.x;
    }

    extraspacing = std::max(0.0f, extraspacing);

    dirty = false;
}

void Node::UpdateInputs()
{
    for(Pin &input: inputs) {
        input.ReadInputs();
    }
}

void Node::Draw(std::function<bool(const Pin *)> filter) {
    if(!enabled) return;

    if(dirty) {
        ComputeLayout();
    }

    ed::BeginNode(id);

    if(editingName) {
        // Style for seamless transition between text and inputtext
        ImGui::PushStyleColor(ImGuiCol_FrameBg, ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_FrameBgHovered, ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_FrameBgActive, ImVec4(0, 0, 0, 0));
        ImGui::PushStyleVar(ImGuiStyleVar_FramePadding, ImVec2(0, 0));
        ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 0.0f);

        ImGui::SetNextItemWidth(ImGui::CalcTextSize(nameBuf).x + ImGui::GetTextLineHeight());
        if(focusName) {
            ImGui::SetKeyboardFocusHere();
            focusName = false;
        }
        ImGui::InputText("##nodename", nameBuf, sizeof(nameBuf), ImGuiInputTextFlags_AutoSelectAll);

        // Leaving the field (Enter, click elsewhere) commits. Escape restores the original name.
        if(ImGui::IsItemDeactivated()) {
            if(nameBuf[0] != '\0') {
                displayname = nameBuf;
            }
            editingName = false;
            dirty = true;
        }

        ImGui::PopStyleVar(2);
        ImGui::PopStyleColor(3);
    } else {
        if(grayed) {
            ImGui::TextDisabled("%s", displayname.c_str());
        } else {
            ImGui::TextUnformatted(displayname.c_str());
        }

        if(ImGui::IsItemHovered()) {
            ImGui::SetMouseCursor(ImGuiMouseCursor_TextInput);
            if(ImGui::IsMouseClicked(ImGuiMouseButton_Left)) {
                snprintf(nameBuf, sizeof(nameBuf), "%s", displayname.c_str());
                editingName = true;
                focusName = true;
            }
        }
    }




    ImGui::Spacing();
    ImVec2 hmin = ImGui::GetItemRectMin();
    ImVec2 hmax = ImGui::GetItemRectMax();


    if(inputs.size() > 0 || newIn) {
        ImGui::BeginGroup();
        for(int i = 0; i < dummyinputs; i++) {
            ImGui::NewLine();
        }

        for(Pin &input:inputs) {
            input.Draw(filter);
        }
        if(newIn) {
            newIn->Draw(filter);
        }
        ImGui::EndGroup();

        if(outputs.size() > 0 || newOut) ImGui::SameLine();
    }

    ImGui::Dummy(ImVec2(extraspacing, 0));ImGui::SameLine();
    
    ImGui::BeginGroup();
    for(int i = 0; i < dummyoutputs; i++) {
        ImGui::NewLine();
    }
    for(Pin &output:outputs) {
        ImGui::Dummy(ImVec2(maxWidthOutput - ImGui::CalcTextSize(output.displayname.c_str()).x,0));
        ImGui::SameLine();
        output.Draw(filter);
    }
    if(newOut) {
        ImGui::Dummy(ImVec2(maxWidthOutput - ImGui::CalcTextSize(newOut->displayname.c_str()).x,0));
        ImGui::SameLine();
        newOut->Draw(filter);
    }
    ImGui::EndGroup();
        
    ed::EndNode();
}

void Node::ToJSON(crude_json::value &out)
{
    out["typename"] = GetTypeName();
    out["displayname"] = displayname;
    out["id"] = std::to_string(id);
    out["enabled"] = enabled;
    out["pinidgen"] = std::to_string(pinidgen);
    
    if(placed) {
        ImVec2 pos = ed::GetNodePosition(id);

        if(pos.x == FLT_MAX) pos.x = 0;
        if(pos.y == FLT_MAX) pos.y = 0;

        out["xpos"] = pos.x;
        out["ypos"] = pos.y;
    }

    for(auto &n: inputs) {
        crude_json::value pin;
        pin["id"] = std::to_string((ptrdiff_t)n.id.AsPointer());
        pin["name"] = n.stablename;
        pin["displayname"] = n.displayname;
        pin["type"] = std::to_string((int)n.ptype);
        out["inputs"].push_back(pin);
    }
    for(auto &n: outputs) {
        crude_json::value pin;
        pin["id"] = std::to_string((ptrdiff_t)n.id.AsPointer());
        pin["name"] = n.stablename;
        pin["displayname"] = n.displayname;
        pin["type"] = std::to_string((int)n.ptype);
        if(n.context.deadzone != 0.0f)
            pin["deadzone"] = n.context.deadzone;
        if(n.context.saturation != 1.0f)
            pin["saturation"] = n.context.saturation;
        if(n.context.rescale)
            pin["rescale"] = true;
        out["outputs"].push_back(pin);
    }
}

void Node::InitFromJSON(const crude_json::value &json)
{
    assert(!initialized);
    jsonTemplate = &json;
    displayname = json["displayname"].get<std::string>();

    id = std::stoi(json["id"].get<std::string>());
    pinidgen = std::stoi(json["pinidgen"].get<std::string>());
    enabled = json["enabled"].get<bool>();
    RegisterPins();
    initialized = true;

    jsonTemplate = NULL;
}

void Node::InitDefault(int i)
{
    assert(!initialized);
    id = i;
    pinidgen = (id << 16) + 1;
    RegisterPins();
    initialized = true;
}