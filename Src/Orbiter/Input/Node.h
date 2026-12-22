#pragma once

#include <deque>
#include <string>
#include <optional>

#include "Pin.h"
#include "crude_json.h"

#define RegisterPin(name, var) RegisterPinInternal(#var, name, var)
#define RegisterPinWithDefault(name, var, def) RegisterPinInternal(#var, name, var, def)

enum class NodeRole {
    Default,
    Action,
    CustomAction,
    Mode
};

#define DECLARE_ACTION_NODE(T) \
    class T; \
    template <> struct NodeTraits<T> { \
        static constexpr const char* TypeName = #T; \
        static constexpr NodeRole Role = NodeRole::Action; \
    };

#define DECLARE_MODE_NODE(T) \
    class T; \
    template <> struct NodeTraits<T> { \
        static constexpr const char* TypeName = #T; \
        static constexpr NodeRole Role = NodeRole::Mode; \
    };

#define DECLARE_CUSTOMACTION_NODE(T) \
    class T; \
    template <> struct NodeTraits<T> { \
        static constexpr const char* TypeName = #T; \
        static constexpr NodeRole Role = NodeRole::CustomAction; \
    };

#define DECLARE_NODE(T) \
    class T; \
    template <> struct NodeTraits<T> { \
        static constexpr const char* TypeName = #T; \
        static constexpr NodeRole Role = NodeRole::Default; \
    };

#define DECLARE_NODE_TRAITS(T, DISPLAY_NAME) \
    T():Node(GetDisplayName()) {} \
    const char* GetTypeName() const override { return NodeTraits<T>::TypeName; } \
    bool IsAction() const override { return NodeTraits<T>::Role == NodeRole::Action || NodeTraits<T>::Role == NodeRole::CustomAction; } \
    bool IsCustom() const override { return NodeTraits<T>::Role == NodeRole::CustomAction; } \
    bool IsMode() const override { return NodeTraits<T>::Role == NodeRole::Mode; } \
    static const char *GetDisplayName() { return DISPLAY_NAME; }

template <typename T>
struct NodeTraits; // Intentionally undefined


class IAirfoil {
public:
    virtual void AddAFCtrl(float *ctrl) = 0;
};
class IThrusters {
public:
    virtual void AddThrustersCtrl(float *ctrl) = 0;
};


class Node {
protected:
    bool grayed = false;
public:
    std::string displayname;
    // Use deque to make sure pointers to Pins stay valid
    std::deque<Pin> inputs;
    std::deque<Pin> outputs;
    float maxWidthOutput = 0.0f; // For right alignment of the text
    float extraspacing;         // Spacing between input and output groups
    int dummyinputs = 0;        // dummies to align the "New" pins at the bottom
    int dummyoutputs = 0;       // dummies to align the "New" pins at the bottom
    int id;
    bool dirty;
    int pinidgen;
    bool placed = false; // Has been positioned in the editor
    bool initialized = false;
    bool enabled = true; // if false : not shown on editor and ignored when executing the graph
    bool singleton = false;
    bool editingName = false;
    bool focusName = false;
    char nameBuf[64] = {};

    void SetDisplayname(const char *n) {
        displayname = n;
        ComputeLayout();
    }

    // Dynamic pins
    std::optional<Pin> newIn;
    std::optional<Pin> newOut;
    void RegisterNewInputPin(const char *name, Pin::type t) {
        assert(!newIn);
        assert(!initialized);
        newIn.emplace(name, name, t, Pin::kind::Input, this, pinidgen++, true);
    }
    void RegisterNewOutputPin(const char *name, Pin::type t) {
        assert(!newOut);
        assert(!initialized);
        newOut.emplace(name, name, t, Pin::kind::Output, this, pinidgen++, true);
    }
    virtual Pin *CreateNewInput(Pin::type t) {
        char sname[64];
        sprintf(sname, "in%d", pinidgen);
        Pin *p = AddInput(sname, "In", t);
        return p;
    }
    virtual Pin *CreateNewOutput(Pin::type t) {
        char sname[64];
        sprintf(sname, "out%d", pinidgen);
        Pin *p = AddOutput(sname, "Out", t);
        return p;
    }

    Node(const char *n);
    virtual ~Node() = default;
    template<Pin::type Type>
    void RegisterPinInternal(const char *name, const char *displayname, InputPin<Type> &ip) {
        Pin *p = AddInput(name, displayname, Type);

        if constexpr (Type == Pin::type::Button || Type == Pin::type::ButtonPressed || Type == Pin::type::ButtonReleased)
            ip.Bind(p->bVal);
        else if constexpr (Type == Pin::type::Axis)
            ip.Bind(p->fVal);
        else if constexpr (Type == Pin::type::Hat)
            ip.Bind(p->hVal);
    }
    template<Pin::type Type, typename DefaultValue>
    void RegisterPinInternal(const char *name, const char *displayname, InputPin<Type> &ip, DefaultValue def) {
        Pin *p = AddInput(name, displayname, Type);

        if constexpr (Type == Pin::type::Button || Type == Pin::type::ButtonPressed || Type == Pin::type::ButtonReleased) {
            ip.Bind(p->bVal);
            p->bValDefault = def;
        } else if constexpr (Type == Pin::type::Axis) {
            ip.Bind(p->fVal);
            p->fValDefault = def;
        } else if constexpr (Type == Pin::type::Hat) {
            ip.Bind(p->hVal);
            p->hValDefault = def;
        }
    }
    template<Pin::type Type>
    void RegisterPinInternal(const char *name, const char *displayname, OutputPin<Type> &ip) {
        Pin *p = AddOutput(name, displayname, Type);

        if constexpr (Type == Pin::type::Button)
            ip.Bind(p->bVal);
        else if constexpr (Type == Pin::type::Axis)
            ip.Bind(p->fVal);
        else if constexpr (Type == Pin::type::Hat)
            ip.Bind(p->hVal);
    }
    Pin *AddInput(const char *sname, const char *dname, Pin::type type);
    Pin *AddOutput(const char *sname, const char *dname, Pin::type type);
    Pin *GetInputPinFromName(const char *stablename);
    Pin *GetOutputPinFromName(const char *stablename);
    void ComputeLayout();
    void UpdateInputs();
    void InitDefault(int id);
    virtual void RegisterPins() = 0;
    virtual void Draw(std::function<bool(const Pin *)> filter);
    virtual void UpdateOutputs(bool dryrun) = 0;

    virtual const char* GetTypeName() const = 0;
    virtual bool IsAction() const = 0;
    virtual bool IsCustom() const = 0;
    virtual bool IsMode() const = 0;

    // Serialization
    virtual void ToJSON(crude_json::value &out);
    virtual void InitFromJSON(const crude_json::value &in);
    const crude_json::value *jsonTemplate = NULL;
};
