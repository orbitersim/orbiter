#include "NodeFilter.h"


void NodeFilter::RegisterPins()
{
    RegisterPin("Enable", enable);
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
Pin *NodeFilter::CreateNewInput(Pin::type t)
{
    Node::CreateNewOutput(t);
    return Node::CreateNewInput(t);
}
Pin *NodeFilter::CreateNewOutput(Pin::type t)
{
    Node::CreateNewInput(t);
    return Node::CreateNewOutput(t);
}

void NodeFilter::ToJSON(crude_json::value &out)
{
    Node::ToJSON(out);

    // Save the dynamic pins
    if(inputs.size() > 1) { // There is always the "enable" pin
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

void NodeFilter::UpdateOutputs(bool dryrun)
{
    // There is an offset between inputs and outputs because of the "enable" pin
    constexpr int offset = 1;
    assert(inputs.size() == outputs.size() + offset);

    int idx = 0;
    for(auto &output: outputs) {
        if(enable) {
            Pin &input = inputs[idx + offset];
            output.bVal = input.bVal;
            output.fVal = input.fVal;
            output.hVal = input.hVal;
        } else {
            output.bVal = false;
            output.fVal = 0.0;
            output.hVal = Pin::hat::CENTERED;
        }
        idx++;
    }
}
