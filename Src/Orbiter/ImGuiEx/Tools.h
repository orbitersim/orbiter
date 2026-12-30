#pragma once
#define IMGUI_DEFINE_MATH_OPERATORS
#include <imgui.h>
#include <vector>

// Skinning tools

namespace ImGuiEx {

// The basic shape is always based on a rectangle
// It can be modified to look rounded, slanted or have some corners cut
enum class Shape { Rect, Round, Slant, Cut };

// Custom widgets are drawn in layers over the shape
// The text if any is always drawn last
// Layers:
//   - Fill: fill the shape with a solid color
//   - Gradient: fill the shape with a gradient from color to color2
//   - Outline: draw the shape outline with a solid color
//   - Bevel: draw the top and left sides with color, the bottom and right sides with color2. size pixel wide
//   - Stripes: draw horizontal lines across the shape every size pixel
//   - Edge: draw a vertical bar of width size to the left of the shape (does not honor rounding, cutting or slanting)
//   - Brackets: draw corner marks of length size
// Additionally, an inset can be specified to draw a shrunken version of the shape
// An offset can be specified too
struct Layer {
    enum Type { Fill, Gradient, Outline, Bevel, Stripes, Edge, Brackets } type;
    enum GradientType { Vertical, Horizontal } gradientType;
    ImVec4 color, color2;
    float size;
    float inset;
    ImVec2 offset;
};

// A custom widget has a shape and a list of layers for each of its state
// When hovered, the hover state layers are added on top of the normal layer.
// When active, only the active layer is drawn
struct WidgetSkin {
    bool enabled = false;
    Shape shape;
    // Shape specific parameters
    union {
        float radius;
        float slant;
        float cuts[4];
    };
    ImVec4 textColor;
    ImVec4 activeTextColor;
    ImVec2 textClickOffset{};
    bool hoverFading;
    std::vector<Layer> normal;
    std::vector<Layer> hover;
    std::vector<Layer> active;
};

enum class CustomType { Button, SeparatorText, Count };

void SetCustomSkin(CustomType type, WidgetSkin &);
const WidgetSkin &GetCustomSkin(CustomType type);
void ClearCustomSkins();
void DrawCustomWidget(CustomType type, ImDrawList *, ImVec2 min, ImVec2 max, bool active, float activation);
ImVec2 GetCustomWidgetTextOffset(CustomType type, bool pressed);
ImU32 GetCustomWidgetTextColor(CustomType type, bool pressed);

// Activation level of the last item. Increments/decrements between 0 and 1 when the item is hovered or not
float LastItemActivation();

}
