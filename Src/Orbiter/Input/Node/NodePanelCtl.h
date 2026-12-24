#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodePanelCtl)

class NodePanelCtl : public Node
{
public:
    DECLARE_NODE_TRAITS(NodePanelCtl, "Panel control")

    InputPin<Pin::type::Button> select;
    InputPin<Pin::type::ButtonPressed> switchleft;
    InputPin<Pin::type::ButtonPressed> switchright;
    InputPin<Pin::type::ButtonPressed> switchup;
    InputPin<Pin::type::ButtonPressed> switchdown;
    InputPin<Pin::type::Hat> switchhat;

    InputPin<Pin::type::Axis> shiftx;
    InputPin<Pin::type::Axis> shifty;
    InputPin<Pin::type::Hat> shifthat;

    InputPin<Pin::type::ButtonPressed> nopanel;
    InputPin<Pin::type::ButtonPressed> mfdonly;
    InputPin<Pin::type::ButtonPressed> panel2d;
    InputPin<Pin::type::ButtonPressed> virtualcockpit;
    InputPin<Pin::type::ButtonPressed> togglepanel;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

};
