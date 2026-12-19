#pragma once

#include "Node.h"

DECLARE_ACTION_NODE(NodeRCSPrograms)

class NodeRCSPrograms : public Node
{
public:
    DECLARE_NODE_TRAITS(NodeRCSPrograms, "RCS autopilots")

    InputPin<Pin::type::Button> select;
    InputPin<Pin::type::ButtonPressed> prograde;
    InputPin<Pin::type::ButtonPressed> retrograde;
    InputPin<Pin::type::ButtonPressed> normal;
    InputPin<Pin::type::ButtonPressed> antinormal;
    InputPin<Pin::type::ButtonPressed> killrot;
    InputPin<Pin::type::ButtonPressed> hlevel;
    InputPin<Pin::type::ButtonPressed> holdalt;
    InputPin<Pin::type::ButtonPressed> off;

    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;

};
