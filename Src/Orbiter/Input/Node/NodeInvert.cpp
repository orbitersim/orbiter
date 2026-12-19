#include "NodeInvert.h"


void NodeInvert::RegisterPins()
{
    RegisterNewInputPin("New in", Pin::type::Any);
    RegisterNewOutputPin("New out", Pin::type::Any);

    // Node::FromJSON saves the template to be able to recover Pin id's, we still need add the Pins
    if(jsonTemplate) {
        if(jsonTemplate->contains("dynin")) {
            for(auto &e: (*jsonTemplate)["dynin"].get<crude_json::array>()) {
                std::string name = e["name"].get<std::string>();
                std::string displayname = e["displayname"].get<std::string>();
                enum Pin::type type = (enum Pin::type)stoi(e["type"].get<std::string>());
                AddInput(name.c_str(), displayname.c_str(), type);
            }
        }
        if(jsonTemplate->contains("dynout")) {
            for(auto &e: (*jsonTemplate)["dynout"].get<crude_json::array>()) {
                std::string name = e["name"].get<std::string>();
                std::string displayname = e["displayname"].get<std::string>();
                enum Pin::type type = (enum Pin::type)stoi(e["type"].get<std::string>());
                AddOutput(name.c_str(), displayname.c_str(), type);
            }
        }
    }
}

// This node needs to create an output each time an input is created, and vice-versa
Pin *NodeInvert::CreateNewInput(Pin::type t)
{
    Node::CreateNewOutput(t);
    return Node::CreateNewInput(t);
}
Pin *NodeInvert::CreateNewOutput(Pin::type t)
{
    Node::CreateNewInput(t);
    return Node::CreateNewOutput(t);
}

void NodeInvert::ToJSON(crude_json::value &out)
{
    Node::ToJSON(out);

    // Save the dynamic pins
    if(inputs.size() > 0) {
        crude_json::value dynInputs;
        for(auto &input: inputs) {
            if(input.stablename != "enable") {
                crude_json::value entry;
                entry["name"] = input.stablename;
                entry["displayname"] = input.displayname;
                entry["type"] = std::to_string((int)input.ptype);

                dynInputs.push_back(entry);
            }
        }
        out["dynin"] = dynInputs;
    }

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

void NodeInvert::UpdateOutputs(bool dryrun)
{
    // For us, flipping a hat is a vertical flip
    static_assert((int)(Pin::hat::UP)   == 0x01 && (int)(Pin::hat::DOWN) == 0x04, "FlipVertical assumes UP = 0x01 and DOWN = 0x04");
    auto flipHat = [](Pin::hat h) {
        int v = (int)h;
        return (Pin::hat)((v & ~0x05) | ((v & 0x01) << 2) | ((v & 0x04) >> 2));
    };

    int idx = 0;
    for(auto &output: outputs) {
        Pin &input = inputs[idx];
        switch(input.ptype) {
            case Pin::type::Button:
                output.bVal = !input.bVal;
                break;
            case Pin::type::Axis:
                output.fVal = -input.fVal;
                break;
            case Pin::type::Hat:
                output.hVal = flipHat(input.hVal);
                break;
        }
        idx++;
    }
}
