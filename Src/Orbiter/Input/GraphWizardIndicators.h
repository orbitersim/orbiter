#pragma once
#define IMGUI_DEFINE_MATH_OPERATORS
#include <imgui.h>

void DrawADI(ImVec2 size, float pitch, float bank, float yaw);
void DrawEngineIndicator(ImVec2 size, float val);
void DrawStarfield(ImVec2 size, float yaw, float pitch);
