#pragma once

#include "Node.h"
#include <memory>
#include <string>

class Joystick;
DECLARE_NODE(NodeJoystick)

class NodeJoystick : public Node {
public:
    Joystick *js = NULL;
    std::string guid;
    std::function<void(Pin *)> cbPin;
    NodeJoystick();
    ~NodeJoystick();
    void RegisterPins() override;
    void UpdateOutputs(bool dryrun) override;
    bool IsConnected() const;
    bool IsAttached() const;
    bool CanAttach(Joystick *js) const;
    void Attach(Joystick *id);
    void Detach();
    Joystick *GetJoystick() const { return js; }
    void ToJSON(crude_json::value &out) override;
    void InitFromJoystick(Joystick *, int id);
    Pin *PinFromAxis(int axis);
    Pin *PinFromHat(int hat);
    Pin *PinFromButton(int btn);
    static void TransferFunctionEditor(ImVec2 size, const char *label, Pin::Context *ctx, float currentValue, bool verbose);
    static float TransformAxisValue(Pin::Context *ctx, float f);

    const char* GetTypeName() const override { return NodeTraits<NodeJoystick>::TypeName; }
    bool IsAction() const override { return NodeTraits<NodeJoystick>::IsAction; }
    bool IsCustom() const override { return NodeTraits<NodeJoystick>::IsCustom; }
    static const char* GetDisplayName() { return "Controller"; }

};

