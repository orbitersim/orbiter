#include "Tools.h"
#include <algorithm>
#include <imgui_internal.h>

namespace ImGuiEx {

static ImGuiStorage activationStorage;
static std::vector<WidgetSkin> skins((int)CustomType::Count);

const WidgetSkin &GetCustomSkin(CustomType type)
{
    return skins[(int)type];
}
void SetCustomSkin(CustomType type, WidgetSkin &from)
{
    skins[(int)type] = from;
}

void ClearCustomSkins()
{
    for(auto &skin: skins)
        skin.enabled = false;
}

float LastItemActivation()
{
    float *amount = activationStorage.GetFloatRef(ImGui::GetItemID(), 0.0f);
    const float step = ImGui::GetIO().DeltaTime * 8.0f;
    const bool hot = ImGui::IsItemHovered();
    *amount = std::clamp(*amount + (hot ? step : -step), 0.0f, 1.0f);
    return *amount;
}

void ShapePath(ImDrawList *dl, const WidgetSkin &skin, ImVec2 a, ImVec2 b, float insetOffset)
{
    dl->PathClear();
    if(skin.shape == Shape::Round) {
        float radius = std::max(0.0f, std::min(skin.radius - insetOffset, std::min(b.x - a.x, b.y - a.y) * 0.5f));
        dl->PathRect(a, b, radius);
    } else if(skin.shape == Shape::Slant && skin.slant > 0.0f) {
        float originalHeight = b.y - a.y + insetOffset;
        float invslope = skin.slant / originalHeight;
        float slant = (b.y - a.y) * invslope;

        const float half = slant * 0.5f;
        dl->PathLineTo(ImVec2(a.x + half, a.y));
        dl->PathLineTo(ImVec2(b.x + half, a.y));
        dl->PathLineTo(ImVec2(b.x - half, b.y));
        dl->PathLineTo(ImVec2(a.x - half, b.y));
    } else if(skin.shape == Shape::Cut) {
        float cuts[4];
        cuts[0] = std::max(0.0f, std::min(skin.cuts[0] - insetOffset, std::min(b.x - a.x, b.y - a.y) * 0.5f));
        cuts[1] = std::max(0.0f, std::min(skin.cuts[1] - insetOffset, std::min(b.x - a.x, b.y - a.y) * 0.5f));
        cuts[2] = std::max(0.0f, std::min(skin.cuts[2] - insetOffset, std::min(b.x - a.x, b.y - a.y) * 0.5f));
        cuts[3] = std::max(0.0f, std::min(skin.cuts[3] - insetOffset, std::min(b.x - a.x, b.y - a.y) * 0.5f));
        dl->PathLineTo              (ImVec2(a.x + cuts[0], a.y));
        dl->PathLineToMergeDuplicate(ImVec2(b.x - cuts[1], a.y));
        dl->PathLineToMergeDuplicate(ImVec2(b.x, a.y + cuts[1]));
        dl->PathLineToMergeDuplicate(ImVec2(b.x, b.y - cuts[2]));
        dl->PathLineToMergeDuplicate(ImVec2(b.x - cuts[2], b.y));
        dl->PathLineToMergeDuplicate(ImVec2(a.x + cuts[3], b.y));
        dl->PathLineToMergeDuplicate(ImVec2(a.x, b.y - cuts[3]));
        if(cuts[0] > 0.0f)
            dl->PathLineTo          (ImVec2(a.x, a.y + cuts[0]));
    } else {
        dl->PathRect(a, b);
    }
}

// ImGui only support gradients on rectangle
// We patch the vertex buffer UVs to obtain the effect
void FillGradient(ImDrawList *dl, const WidgetSkin &skin, ImVec2 a, ImVec2 b, ImU32 first, ImU32 last, bool horizontal)
{
    const int start = dl->VtxBuffer.Size;
    ShapePath(dl, skin, a, b, 0.0f);
    dl->PathFillConvex(IM_COL32_WHITE);

    const ImVec4 c0 = ImGui::ColorConvertU32ToFloat4(first);
    const ImVec4 c1 = ImGui::ColorConvertU32ToFloat4(last);
    const float origin = horizontal ? a.x : a.y;
    const float length = std::max(1.0f, horizontal ? b.x - a.x : b.y - a.y);
    for(int i = start; i < dl->VtxBuffer.Size; ++i) {
        ImDrawVert &v = dl->VtxBuffer[i];
        const float t = ImSaturate(((horizontal ? v.pos.x : v.pos.y) - origin) / length);
        ImVec4 c = ImLerp(c0, c1, t);
        c.w *= (v.col >> IM_COL32_A_SHIFT & 0xFF) / 255.0f;
        v.col = ImGui::ColorConvertFloat4ToU32(c);
    }
}

void DrawLayer(ImDrawList *dl, const WidgetSkin &skin, const Layer &layer, ImVec2 a, ImVec2 b, float opacity)
{
    a += ImVec2(layer.inset, layer.inset);
    b -= ImVec2(layer.inset, layer.inset);

    if(b.x <= a.x || b.y <= a.y)
        return;

    a += layer.offset;
    b += layer.offset;

    auto u32 = [opacity](ImVec4 c) { c.w *= opacity; return ImGui::GetColorU32(c); };
    const ImU32 color = u32(layer.color), color2 = u32(layer.color2);
    const bool plain = skin.shape == Shape::Rect;

    switch(layer.type) {
    case Layer::Fill:
        ShapePath(dl, skin, a, b, 0.0f);
        dl->PathFillConvex(color);
        break;
    case Layer::Gradient:
        FillGradient(dl, skin, a, b, color, color2, layer.gradientType == Layer::GradientType::Horizontal);
        break;
    case Layer::Stripes:
        for(float y = a.y; y + 1.0f <= b.y; y += std::max(2.0f, layer.size))
            dl->AddRectFilled(ImVec2(a.x, y), ImVec2(b.x, y + 1.0f), color);
        break;
    case Layer::Edge:
        dl->AddRectFilled(a, ImVec2(std::min(b.x, a.x + layer.size), b.y), color);
        break;
    case Layer::Brackets: {
        const float n = std::min(layer.size, std::min(b.x - a.x, b.y - a.y) * 0.5f);
        for(int i = 0; i < 4; ++i) {
            const ImVec2 p(i & 1 ? b.x : a.x, i & 2 ? b.y : a.y);
            const float dx = i & 1 ? -1.0f : 1.0f, dy = i & 2 ? -1.0f : 1.0f;
            dl->AddRectFilled(ImMin(p, p + ImVec2(n * dx, 2 * dy)), ImMax(p, p + ImVec2(n * dx, 2 * dy)), color);
            dl->AddRectFilled(ImMin(p, p + ImVec2(2 * dx, n * dy)), ImMax(p, p + ImVec2(2 * dx, n * dy)), color);
        }
        break;
    }
    case Layer::Outline:
    case Layer::Bevel:
        for(float i = 0.0f; i < std::min(layer.size, 8.0f); i += 1.0f) {
            const ImVec2 p(a.x + i, a.y + i), q(b.x - i, b.y - i);
            const ImU32 low = layer.type == Layer::Bevel ? color2 : color;
            if(skin.shape == Shape::Rect) {     // filled lines stay sharp
                dl->AddRectFilled(p, ImVec2(q.x, p.y + 1), color);
                dl->AddRectFilled(ImVec2(p.x, p.y + 1), ImVec2(p.x + 1, q.y), color);
                dl->AddRectFilled(ImVec2(p.x, q.y - 1), q, low);
                dl->AddRectFilled(ImVec2(q.x - 1, p.y), ImVec2(q.x, q.y - 1), low);
                continue;
            }
            if(layer.type == Layer::Outline) {
                ShapePath(dl, skin, p + ImVec2(0.5f, 0.5f), q - ImVec2(0.5f, 0.5f), i);
                dl->PathStroke(color, ImDrawFlags_Closed, 1.0f);
                continue;
            }
            // Bevel on any convex shape: edges facing the top left are lit
            ShapePath(dl, skin, p, q - ImVec2(1.0f, 1.0f), i);   // AddLine() adds half a pixel
            ImVector<ImVec2> points = dl->_Path;
            dl->PathClear();
            for(int n = 0; n < points.Size; ++n) {
                const ImVec2 from = points[n], to = points[(n + 1) % points.Size];
                const bool lit = (to.y - from.y) - (to.x - from.x) < 0.0f;
                dl->AddLine(from, to, lit ? color : low);
            }
        }
        break;
    }
}

void DrawCustomWidget(CustomType type, ImDrawList *dl, ImVec2 min, ImVec2 max, bool active, float activation)
{
    const WidgetSkin &skin = skins[(int)type];
    const ImVec2 a = ImTrunc(min), b = ImTrunc(max);

    const bool pressed = active && !skin.active.empty();
    for(const Layer &layer : (pressed && activation > 0.0f) ? skin.active : skin.normal)
        DrawLayer(dl, skin, layer, a, b, 1.0f);
    if(!pressed && activation > 0.0f)
        for(const Layer &layer : skin.hover)
            DrawLayer(dl, skin, layer, a, b, activation);
    
}

ImVec2 GetCustomWidgetTextOffset(CustomType type, bool pressed)
{
    const WidgetSkin &skin = skins[(int)type];
    return pressed ? skin.textClickOffset : ImVec2(0, 0);
}

ImU32 GetCustomWidgetTextColor(CustomType type, bool pressed)
{
    const WidgetSkin &skin = skins[(int)type];
    return ImGui::GetColorU32(pressed ? skin.activeTextColor : skin.textColor);
}


}
