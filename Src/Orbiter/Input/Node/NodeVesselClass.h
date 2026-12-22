#pragma once

#include "Node.h"

DECLARE_NODE(NodeVesselClass)

class Vessel;
class NodeVesselClass : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeVesselClass, "Vessel class")

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    void SwitchVessel(Vessel *vessel);
    Pin *CreateVesselClassPin(Vessel *vessel);
    Pin *GetOrCreateClassPin(const char *vclass);
    void ToJSON(crude_json::value &out) override;
};
