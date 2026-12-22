#include "NodeSplitter.h"

void NodeSplitter::RegisterPins()
{
    RegisterPin("In", in);
    RegisterPin("+", posOut);
    RegisterPin("-", negOut);
}

void NodeSplitter::UpdateOutputs(bool dryrun)
{
    if(in > 0) {
        posOut = in;
        negOut = 0;
    } else {
        posOut = 0.0f;
        negOut = -in;
    }
}
