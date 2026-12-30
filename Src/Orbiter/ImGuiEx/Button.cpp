#define OAPI_IMPLEMENTATION
#define IMGUI_DEFINE_MATH_OPERATORS
#include <imgui.h>
#include <imgui_internal.h>
#include "Tools.h"
#include "Orbiter.h"

namespace ImGuiEx {

DLLEXPORT bool Button(const char *label, const ImVec2 &sz)
{
    ImGuiWindow* window = ImGui::GetCurrentWindow();
    if (window->SkipItems)
        return false;

    const WidgetSkin &skin = GetCustomSkin(CustomType::Button);
    if(!skin.enabled) {
        return ImGui::Button(label, sz);
    }

    ImVec2 size = sz;
    const ImGuiStyle &style = ImGui::GetStyle();
    const ImVec2 textSize = ImGui::CalcTextSize(label, NULL, true);
    if(size.x == 0.0f)
        size.x = textSize.x + style.FramePadding.x * 2.0f + 8.0f;
    if(size.y == 0.0f)
        size.y = ImGui::GetFrameHeight();

    const bool clicked = ImGui::InvisibleButton(label, size);
    const ImVec2 min = ImGui::GetItemRectMin(), max = ImGui::GetItemRectMax();
    const bool active = ImGui::IsItemActive();
    ImDrawList *dl = ImGui::GetWindowDrawList();
    DrawCustomWidget(CustomType::Button, dl, min, max, active, LastItemActivation());

    const ImVec2 offset = GetCustomWidgetTextOffset(CustomType::Button, active);
    dl->PushClipRect(min, max, true);
    dl->AddText(ImVec2(IM_TRUNC((min.x + max.x - textSize.x) * 0.5f + offset.x),
        IM_TRUNC((min.y + max.y - textSize.y) * 0.5f + offset.y)),
        GetCustomWidgetTextColor(CustomType::Button, active), label, ImGui::FindRenderedTextEnd(label));
    dl->PopClipRect();
    return clicked;

}


}
