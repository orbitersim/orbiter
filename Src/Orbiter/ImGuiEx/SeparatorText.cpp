#define OAPI_IMPLEMENTATION
#define IMGUI_DEFINE_MATH_OPERATORS
#include <imgui.h>
#include <imgui_internal.h>
#include <algorithm>
#include "Tools.h"
#include "Orbiter.h"

namespace ImGuiEx {

DLLEXPORT void SeparatorText(const char *label)
{
    ImGuiWindow* window = ImGui::GetCurrentWindow();
    if (window->SkipItems)
        return;

    const WidgetSkin &skin = GetCustomSkin(CustomType::SeparatorText);
    if(!skin.enabled) {
        return ImGui::SeparatorText(label);
    }

    const ImVec2 p = ImGui::GetCursorScreenPos();
    const char *end = ImGui::FindRenderedTextEnd(label);
    const float width = std::max(ImGui::GetContentRegionAvail().x, ImGui::CalcTextSize(label, end).x + 24.0f);
    const float height = ImGui::GetTextLineHeight() + 8.0f;
    ImDrawList *dl = ImGui::GetWindowDrawList();

    DrawCustomWidget(CustomType::SeparatorText, dl, p, ImVec2(p.x + width, p.y + height), false, 0.0f);
    dl->AddText(ImVec2(p.x + 12.0f, p.y + 4.0f), GetCustomWidgetTextColor(CustomType::SeparatorText, true), label, end);
    ImGui::Dummy(ImVec2(width, height + 2.0f));

}

}
