#pragma once
#include "Node.h"

DECLARE_ACTION_NODE(NodeLegacyControls)

class NodeLegacyControls : public Node, public IThrusters {
    InputPin<Pin::type::Button> select;
    InputPin<Pin::type::Button> ModKey;
    InputPin<Pin::type::Axis> MainEngine;
    InputPin<Pin::type::Axis> BankYaw;
    InputPin<Pin::type::Axis> PitchVert;
    InputPin<Pin::type::Axis> YawLat;
    InputPin<Pin::type::Hat>  CamPanel;

public:
    DECLARE_NODE_TRAITS(NodeLegacyControls, "Basic controller")

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    void AddThrustersCtrl(float ctrl[15]) override;

};
