#include "GraphWizardIndicators.h"
#include <cmath>
#include <algorithm>


static ImVec2 ADIRotate(ImVec2 p, float angle)
{
    const float c = cosf(angle);
    const float s = sinf(angle);
    return ImVec2(p.x * c - p.y * s, p.x * s + p.y * c);
}

static ImVec2 ADITransform(ImVec2 p, ImVec2 center, float angle)
{
    const ImVec2 rp = ADIRotate(p, angle);
    return ImVec2(center.x + rp.x, center.y + rp.y);
}

static void ADIDrawCloud(ImDrawList* dl, ImVec2 center, float scale, float bank, ImU32 color)
{
    const ImVec2 offsets[] = {
        {-12.0f,  0.0f},
        {  0.0f, -5.0f},
        { 12.0f,  0.0f}
    };

    const float radii[] = { 9.0f, 13.0f, 9.0f };

    for(int i = 0; i < 3; ++i) {
        const ImVec2 offset(offsets[i].x * scale, offsets[i].y * scale);
        const ImVec2 p = ADIRotate(offset, bank);

        dl->AddCircleFilled(ImVec2(center.x + p.x, center.y + p.y), radii[i] * scale, color);
    }
}

// pitch/bank/yaw are in [-1;1], just treat them as radian for illustration purposes
void DrawADI(ImVec2 size, float pitch, float bank, float yaw)
{
    ImVec2 cursorPos = ImGui::GetCursorScreenPos();
    ImDrawList *dl  = ImGui::GetWindowDrawList();
    ImVec2 center = cursorPos + size / 2.0f;
    float radius = size.x / 2.0f - 6.0f;

    // Radius plus bezel
    const float extradius = radius + 6.0f;
    const ImVec2 topleft(center.x - extradius, center.y - extradius);
    const ImVec2 bottomright(center.x + extradius, center.y + extradius);
    dl->PushClipRect(topleft, bottomright, true);

    bank = -bank;

    const ImU32 sky       = IM_COL32(45, 145, 205, 255);
    const ImU32 ground    = IM_COL32(135, 85, 48, 255);
    const ImU32 white     = IM_COL32(240, 240, 235, 255);
    const ImU32 bezel     = IM_COL32(35, 38, 42, 255);
    const ImU32 bezelEdge = IM_COL32(100, 105, 110, 255);

    // Background colour used to mask everything outside the instrument.
    const ImGuiStyle& style = ImGui::GetStyle();
    const ImU32 bgCol = ImColor(style.Colors[ImGuiCol_ChildBg]);

    // Pitch moves the horizon vertically.
    float horizon = sinf(pitch) * radius * 1.5f;

    // Yaw moves the scenery horizontally.
    // Positive yaw makes the scenery move left.
    float cloudOffset = -sinf(yaw) * radius * 1.5f;//0.65f;

    // -------------------------------------------------
    // Sky and ground
    // -------------------------------------------------

    const float extent = radius * 2.0f;

    ImVec2 skyPoints[] = {
        {-extent, -extent},
        { extent, -extent},
        { extent, horizon},
        {-extent, horizon}
    };

    ImVec2 groundPoints[] = {
        {-extent, horizon},
        { extent, horizon},
        { extent, extent},
        {-extent, extent}
    };

    for(ImVec2& p: skyPoints)
        p = ADITransform(p, center, bank);

    for(ImVec2& p: groundPoints)
        p = ADITransform(p, center, bank);

    dl->AddConvexPolyFilled(skyPoints, 4, sky);
    dl->AddConvexPolyFilled(groundPoints, 4, ground);

    // -------------------------------------------------
    // Clouds
    // -------------------------------------------------

    struct Cloud {
        float x, y, scale;
    };

    static constexpr Cloud clouds[] = {
        {-0.48f, -0.42f, 0.75f},
        { 0.05f, -0.62f, 0.90f},
        { 0.48f, -0.30f, 0.65f}
    };

    for(const Cloud& cloud: clouds) {
        float x = cloud.x * radius + cloudOffset;
        float y = cloud.y * radius + horizon;

        ImVec2 p = ADITransform(ImVec2(x, y), center, bank);

        ADIDrawCloud(dl, p, cloud.scale, bank, white);
    }

    // -------------------------------------------------
    // Circular mask
    // -------------------------------------------------

    // Hide everything outside the circular instrument.
    dl->AddCircle(center, radius * 1.5f, bgCol, 64, radius);

    // -------------------------------------------------
    // Horizon line
    // -------------------------------------------------

    if(fabsf(horizon) < radius) {
        float x = sqrtf(radius * radius - horizon * horizon);

        ImVec2 p1 = ADITransform(ImVec2(-x, horizon), center, bank);
        ImVec2 p2 = ADITransform(ImVec2( x, horizon), center, bank);

        dl->AddLine(p1, p2, white, 2.0f);
    }

    // -------------------------------------------------
    // Fixed spacecraft reference symbol
    // -------------------------------------------------

    float wing = radius * 0.28f;

    dl->AddLine(ImVec2(center.x - wing, center.y),
                ImVec2(center.x - radius * 0.06f, center.y),
                white, 4.0f);

    dl->AddLine(ImVec2(center.x + radius * 0.06f, center.y),
                ImVec2(center.x + wing, center.y),
                white, 4.0f);

    dl->AddCircle(center, radius * 0.055f, white, 16, 2.0f);

    // -------------------------------------------------
    // Instrument bezel
    // -------------------------------------------------

    dl->AddCircle(center, radius + 5.0f, bezel, 64);
    dl->AddCircle(center, radius + 5.0f, bezelEdge, 64, 2.0f);
    dl->AddCircle(center, radius, bezel, 64, 2.0f);

    dl->PopClipRect();

    ImGui::Dummy(ImVec2(2.0f*extradius, 2.0f*extradius));
}


void DrawEngineIndicator(ImVec2 size, float val)
{
    ImDrawList* dl = ImGui::GetWindowDrawList();
    ImVec2 pos = ImGui::GetCursorScreenPos();

    float mainPower  = std::clamp( val, 0.0f, 1.0f);
    float retroPower = std::clamp(-val, 0.0f, 1.0f);

    const float width = size.x;
    const float height = size.y;

    const float left = pos.x;
    const float right = pos.x + width;
    const float top = pos.y;
    const float bottom = pos.y + height;

    const float mainHeight = height * 0.75f;
    const float retroHeight = height * 0.25f;
    const float centerY = top + mainHeight;

    const float columnWidth = width * 0.45f;
    const float columnLeft = pos.x + (width - columnWidth) * 0.5f;
    const float columnRight = columnLeft + columnWidth;

    const ImU32 background = IM_COL32(35, 38, 42, 255);
    const ImU32 green = IM_COL32(45, 190, 100, 255);
    const ImU32 red = IM_COL32(210, 65, 55, 255);
    const ImU32 tick = IM_COL32(175, 180, 185, 255);
    const ImU32 outline = IM_COL32(100, 105, 110, 255);

    // Background
    dl->AddRectFilled(ImVec2(columnLeft, top), ImVec2(columnRight, bottom), background);

    // Main engine: grows upwards from neutral
    const float mainFill = mainHeight * mainPower;

    if(mainFill > 0.0f) {
        dl->AddRectFilled(ImVec2(columnLeft, centerY - mainFill), ImVec2(columnRight, centerY), green);
    }

    // Retrothrusters: grows downwards from neutral
    const float retroFill = retroHeight * retroPower;

    if(retroFill > 0.0f) {
        dl->AddRectFilled(ImVec2(columnLeft, centerY), ImVec2(columnRight, centerY + retroFill), red);
    }

    // Tick marks
    constexpr int mainTicks = 12;
    constexpr int retroTicks = 4;

    for(int i = 0; i <= mainTicks; ++i) {
        float y = top + mainHeight * i / mainTicks;
        float tickWidth = (i % 3 == 0) ? width * 0.32f : width * 0.18f;

        dl->AddLine(ImVec2(pos.x + (width - tickWidth) * 0.5f, y), ImVec2(pos.x + (width + tickWidth) * 0.5f, y), tick, 1.0f);
    }

    for(int i = 1; i <= retroTicks; ++i) {
        float y = centerY + retroHeight * i / retroTicks;
        float tickWidth = (i % 2 == 0) ? width * 0.32f : width * 0.18f;

        dl->AddLine(ImVec2(pos.x + (width - tickWidth) * 0.5f, y), ImVec2(pos.x + (width + tickWidth) * 0.5f, y), tick, 1.0f);
    }

    // Outline
    dl->AddRect(ImVec2(columnLeft, top), ImVec2(columnRight, bottom), outline);

    // Stronger neutral reference line
    dl->AddLine(ImVec2(left, centerY), ImVec2(right, centerY), tick, 2.0f);

    // Legend
    const float legendX = columnRight + 12.0f;
    const float legendOffset = ImGui::GetTextLineHeight() * 0.5f;

    dl->AddText(ImVec2(legendX, top + mainHeight * 0.5f - legendOffset), green, "MAIN");
    dl->AddText(ImVec2(legendX, centerY + retroHeight * 0.5f - legendOffset), red, "RETRO");

    ImGui::Dummy(size);
}

struct Star {
    float x, y;
    float size;
    float brightness;
};

void DrawStarfield(ImVec2 size, float yaw, float pitch)
{
    ImDrawList* dl = ImGui::GetWindowDrawList();
    ImVec2 pos = ImGui::GetCursorScreenPos();
    ImVec2 center = pos + size * 0.5f;

    float radius = std::min(size.x, size.y) * 0.5f - 5.0f;

    const ImU32 background = IM_COL32(5, 8, 19, 255);
    const ImU32 bezel = IM_COL32(65, 70, 85, 255);

    // Background
    dl->AddCircleFilled(center, radius, background, 64);

    static constexpr Star stars[] = {
        {-0.80f, -0.65f, 1.2f, 180},
        {-0.55f, -0.25f, 1.8f, 255},
        {-0.25f, -0.75f, 1.0f, 160},
        { 0.15f, -0.85f, 1.4f, 210},
        { 0.55f, -0.65f, 1.1f, 180},
        { 0.82f, -0.35f, 1.8f, 255},
        {-0.75f,  0.10f, 1.0f, 170},
        {-0.40f,  0.45f, 1.5f, 220},
        { 0.05f,  0.15f, 2.0f, 255},
        { 0.45f,  0.25f, 1.2f, 180},
        { 0.75f,  0.55f, 1.6f, 230},
        {-0.15f,  0.80f, 1.1f, 190},
        { 0.30f,  0.75f, 1.5f, 230},
        {-0.85f,  0.70f, 1.3f, 200},
        { 0.90f,  0.05f, 1.0f, 160},
    };

    const float shiftX = -yaw * radius * 0.65f;
    const float shiftY =  pitch * radius * 0.65f;

    auto wrap = [](float v, float extent) {
        return v - extent * floorf(v / extent);
    };

    dl->PushClipRect(pos, pos + size, true);

    for(const Star &star: stars)
    {
        // Wrap in a square viewport.
        float x = wrap(star.x * radius + shiftX + radius, 2.0f * radius);
        float y = wrap(star.y * radius + shiftY + radius, 2.0f * radius);

        ImVec2 p(
            center.x + x - radius,
            center.y + y - radius
        );

        // Keep stars inside the circular viewport.
        float dx = p.x - center.x;
        float dy = p.y - center.y;

        if(dx * dx + dy * dy <= radius * radius) {
            ImU32 color = IM_COL32(210, 220, 255, (int)star.brightness);
            dl->AddCircleFilled(p, star.size, color);
        }
    }

    dl->PopClipRect();

    // Fixed centre reference
    const ImU32 reference = IM_COL32(100, 190, 255, 220);

    dl->AddLine(
        ImVec2(center.x - 8, center.y),
        ImVec2(center.x + 8, center.y),
        reference, 1.5f
    );

    dl->AddLine(
        ImVec2(center.x, center.y - 8),
        ImVec2(center.x, center.y + 8),
        reference, 1.5f
    );

    // Bezel
    dl->AddCircle(center, radius, bezel, 64, 2.0f);

    ImGui::Dummy(size);
}
