#pragma once

#include <list>
#include <string>
#include <functional>
#include <imgui_node_editor.h>

namespace ed = ax::NodeEditor;

// Pins are interactive elements of a Node
// They can be inputs or outputs
// They have a type that defines what value they can take
// An input Pin knows which other Pins are connected to it, this is
// used to update its value on demand via the ReadInputs method.

class Node;
class Pin final
{
public:
    // The values are mapped to SDL_HAT_xxx macros
    // A static_assert is used in Joystick.cpp to make sure we'd detect a breaking change in SDL
    enum class hat : int {
        CENTERED  =  0x00u,
        UP        =  0x01u,
        RIGHT     =  0x02u,
        DOWN      =  0x04u,
        LEFT      =  0x08u,
        RIGHTUP   =  RIGHT | UP,
        RIGHTDOWN =  RIGHT | DOWN,
        LEFTUP    =  LEFT | UP,
        LEFTDOWN  =  LEFT | DOWN,
    };

    enum class type {
        Button,
//        HalfAxis,    // A pin that takes a value in [0;1]
        Axis,        // A pin that takes a value in [-1;1]
        Hat,
        ButtonPressed,
        ButtonReleased,
        Any,         // Wildcard for "New" pins
    };
    enum class kind {
        Input,
        Output
    };
    Pin() = delete;
    Pin(Pin &) = delete;
    Pin(Pin &&) = delete;
    Pin& operator=(Pin&&) = delete;
    ~Pin();
    Pin(const std::string &sname, const std::string &dname, Pin::type t, Pin::kind k, Node *p, ed::PinId id, bool np = false);
    bool operator==(const Pin &other);
    void ReadInputs();
    void Draw(std::function<bool(const Pin *)> filter);
    void DrawIcon() const;
    std::function<void(Pin *)> cbContextMenu;

    ed::PinId id;
    std::string stablename;  // Name in JSON file
    std::string displayname; // Name in the editor
    Pin::type ptype;
    Pin::kind pkind;
    Node *parent;

    float fVal;     // Axis/HalfAxis
    float fValRaw;  // value before deadzone/flipping/rescaling
    float fValDefault = 0.0f; // Default value when no input is plugged in
    bool bVal;      // Button
    bool bValPrev;  // Previous Button value
    bool bValDefault = false;
    Pin::hat hVal;       // Hat
    Pin::hat hValDefault = Pin::hat::CENTERED;

    bool newPin = false;  // "New" pin used to dynamically add pins to a node

    struct Context {
        float deadzone = 0.05f;
        float saturation = 1.0f;
        bool rescale = false; // Remaps from [-1;1] to [0;1], mainly for gamepad triggers that return -1 when released
    } context;

    std::list<Pin *> inputs;
};

constexpr bool operator&(Pin::hat a, Pin::hat b)
{
    return (static_cast<uint32_t>(a) & static_cast<uint32_t>(b)) != 0;
}

template<Pin::type Type>
class InputPin {
    using ValueType = std::conditional_t<
        Type == Pin::type::Axis, float,
        std::conditional_t<
            Type == Pin::type::Hat, Pin::hat,
            bool // Buttons
        >
    >;

    ValueType *value = NULL;

public:
    InputPin() = default;

    operator ValueType&() { return *value; }
    operator const ValueType&() const { return *value; }

    void Bind(ValueType &v) { value = &v; }
};

template<Pin::type Type>
class OutputPin {
    using ValueType = std::conditional_t<
        Type == Pin::type::Button, bool,
        std::conditional_t<
            Type == Pin::type::Axis, float,
            int // Hat
        >
    >;

    ValueType *value = NULL;

public:
    OutputPin() = default;

    operator ValueType&() { return *value; }
    operator const ValueType&() const { return *value; }
    OutputPin& operator=(const ValueType& v) {
        *value = v;
        return *this;
    }
    void Bind(ValueType &v) { value = &v; }
};
