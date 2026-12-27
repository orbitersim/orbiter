#pragma once

#include <vector>
#include <string>
#include <imgui.h>

struct ThemeDesc {
    std::string name;
    std::string desc;
};

void InitTheme();
void ExitTheme();
void LoadTheme(const char *theme);
void SetThemeColor(const ImVec4& hudcolor);
const std::vector<ThemeDesc> &GetThemeList();
const char *GetCurrentTheme();