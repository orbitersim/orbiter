#pragma once

#include "Node.h"
#include "OrbiterAPI.h"
#include "VesselAPI.h"


DECLARE_CUSTOMACTION_NODE(NodeCustomActionGroup)

class NodeCustomActionGroup : public Node
{
    struct NodeAction {
        int id;
        int eventType;
        Pin &pin;
        bool bValPrev; // We compute edge detection here because we may need to detect both raising and falling edges
    };
    std::vector<NodeAction> actions;
public:
    CbAction vesselAction = NULL;
    void *vesselContext = NULL;
    std::string stablename;
    NodeCustomActionGroup():Node("Custom action group") {}
    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    void ToJSON(crude_json::value &out) override;

    void InitFromDesc(const char *n, const char *stablename, ActionDesc *desc, int nodeid);
    bool AddCustomAction(const ActionDesc *desc);
    void SetAction(CbAction cbAction, void *context);
    void DisableOutputs();
    void ReconcileDesc(const char *n, ActionDesc *desc);

    // Override the typename with the custom stablename
    const char *GetTypeName() const override { return stablename.c_str(); }
    // 
    static const char *GetDisplayName() { return "Custom action group"; }
    bool IsAction() const override { return true; }
    bool IsCustom() const override { return true; }
    bool IsMode() const override { return false; }
};
