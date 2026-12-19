#pragma once
// FIXME: Disabled because it's getting too complex to handle every combinations
#if 0
#include "GraphWizard.h"
 
#include <functional>
#include <string>
#include <variant>
 
// Tries to detect conflicts between bindings
// This is not trivial with the different modifiers
// We try to detect cases where going from no modifiers pressed to both pressed
// triggers an action when the first modifier is pressed.
// This case can be problematic if the intermediate action has a "hold" attribute
// since it could reset it's value.
// This is clearly suboptimal but it's only called when the wizard is open.

namespace WizardConflicts {
 
using Modifier = WizardConfig::Modifier;
 
// Physical modifier states. "12" means both held, Mod1 pressed first.
enum : unsigned { SNone = 1, S1 = 2, S2 = 4, S12 = 8, S21 = 16 };
 
// States in which a binding with this modifier is active
inline unsigned ActiveStates(Modifier m) {
    switch (m) {
        case Modifier::None:      return SNone;
        case Modifier::Mod1:      return S1;
        case Modifier::Mod2:      return S2;
        case Modifier::Mod12:     return S12 | S21;
        case Modifier::Mod1then2: return S12;
        case Modifier::Mod2then1: return S21;
        case Modifier::Any:       return SNone | S1 | S2 | S12 | S21;
    }
    return 0;
}
 
// Intermediate states crossed while pressing the modifiers to reach 'target'
inline unsigned CrossedStates(unsigned target) {
    return ((target & S12) ? S1 : 0u) | ((target & S21) ? S2 : 0u);
}
 
enum class Kind {
    None,
    Overlap,   // both active at the same time
    ALatches,  // A (hold) latches a value while the user is heading to B
    BLatches   // B (hold) latches a value while the user is heading to A
};
 
inline Kind Check(Modifier a, bool holdA, Modifier b, bool holdB) {
    const unsigned sa = ActiveStates(a), sb = ActiveStates(b);
    if (sa & sb) return Kind::Overlap;   // also covers Any where hold is ignored
    if (holdA && (sa & CrossedStates(sb))) return Kind::ALatches;
    if (holdB && (sb & CrossedStates(sa))) return Kind::BLatches;
    return Kind::None;
}
 
// Do two assignments read the same physical control?
inline bool SameControl(const InputAssignment &a, const InputAssignment &b) {
    const auto &va = a.assignment;
    const auto &vb = b.assignment;
 
    auto *axisA = std::get_if<AxisAssignment>(&va);
    auto *axisB = std::get_if<AxisAssignment>(&vb);
    auto *hatA = std::get_if<HatAssignment>(&va);
    auto *hatB = std::get_if<HatAssignment>(&vb);
    auto *btnA = std::get_if<ButtonAssignment>(&va);
    auto *btnB = std::get_if<ButtonAssignment>(&vb);

    if (axisA && axisB)
        return axisA->jsnode == axisB->jsnode && axisA->axis == axisB->axis;
 
    // A whole axis overlaps with any of its ends used as a button
    auto axisVsButton = [](const AxisAssignment &a, const ButtonAssignment &btn) {
        auto *ab = std::get_if<ButtonAssignment::AxisButton>(&btn.button);
        return ab && a.jsnode == btn.jsnode && a.axis == ab->axis;
    };
    if (axisA && btnB) return axisVsButton(*axisA, *btnB);
    if (axisB && btnA) return axisVsButton(*axisB, *btnA);
 
    if (hatA && hatB)
        return hatA->jsnode == hatB->jsnode && hatA->hat == hatB->hat;
 
    // A whole hat overlaps with any of its directions used as a button
    auto hatVsButton = [](const HatAssignment &h, const ButtonAssignment &btn) {
        auto *hb = std::get_if<ButtonAssignment::HatButton>(&btn.button);
        return hb && h.jsnode == btn.jsnode && h.hat == hb->hat;
    };
    if (hatA && btnB) return hatVsButton(*hatA, *btnB);
    if (hatB && btnA) return hatVsButton(*hatB, *btnA);
 
    if (btnA && btnB) {
        if (btnA->jsnode != btnB->jsnode || btnA->button.index() != btnB->button.index())
            return false;
        if (auto *i = std::get_if<int>(&btnA->button))
            return *i == std::get<int>(btnB->button);

        if (auto *hx = std::get_if<ButtonAssignment::HatButton>(&btnA->button)) {
            const auto &hy = std::get<ButtonAssignment::HatButton>(btnB->button);
            return hx->hat == hy.hat && hx->button == hy.button;
        }
        const auto &ax = std::get<ButtonAssignment::AxisButton>(btnA->button);
        const auto &ay = std::get<ButtonAssignment::AxisButton>(btnB->button);
        return ax.axis == ay.axis && ax.high == ay.high;
    }
 
    return false;
}
 
using ActionNamer = std::function<std::string(const WizardConfig::ActionBinding &)>;
 
// Returns one line per conflict for the input "self". Empty string if no conflict.
inline std::string Describe(const WizardConfig &cfg, const InputAssignment &self,
                            const ActionNamer &actionName) {
    std::string out;
    if (!self.IsAssigned()) return out;
 
    auto add = [&out](const std::string &line) {
        if (!out.empty()) out += '\n';
        out += line;
    };
 
    // Find out what "self" belongs to
    const bool isModifier = &self == &cfg.mod1.input || &self == &cfg.mod2.input;
    Modifier mod = Modifier::Any;
    bool hold = false;
    for (const auto &a : cfg.actions)
        if (&a.input == &self) { mod = a.modifier; hold = a.hold; }
    for (const auto &k : cfg.keybinds)
        if (&k.input == &self) { mod = k.modifier; hold = k.hold; }
 
    // Controls used as modifiers
    if (&self != &cfg.mod1.input && SameControl(self, cfg.mod1.input))
        add("This control is also used as Mod1");
    if (&self != &cfg.mod2.input && SameControl(self, cfg.mod2.input))
        add("This control is also used as Mod2");
 
    auto compare = [&](const InputAssignment &other, Modifier otherMod, bool otherHold, const std::string &name) {
        if (&other == &self || !SameControl(self, other)) return;
 
        if (isModifier) {
            add("This modifier is also used by " + name);
            return;
        }
 
        switch (Check(mod, hold, otherMod, otherHold)) {
            case Kind::Overlap:
                add("Triggers at the same time as " + name);
                break;
            case Kind::ALatches:
                add("Hold may latch a value while pressing the modifiers for " + name);
                break;
            case Kind::BLatches:
                add(name + " (hold) may latch a value while pressing these modifiers");
                break;
            case Kind::None:
                break;
        }
    };
 
    for (const auto &a : cfg.actions)
        if (!a.action.nodeType.empty() && !a.action.pinName.empty())
            compare(a.input, a.modifier, a.hold, actionName(a));
 
    for (size_t i = 0; i < cfg.keybinds.size(); ++i) {
        const auto &k = cfg.keybinds[i];
        if (k.bind.key != 0)
            compare(k.input, k.modifier, k.hold, "key binding #" + std::to_string(i + 1));
    }
 
    return out;
}
 
}
#endif
