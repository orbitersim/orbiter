#define IMGUI_DEFINE_MATH_OPERATORS

#include "Graph.h"
#include "OrbiterAPI.h"
#include "NodeJoystick.h"
#include "Joystick.h"
#include "TimeData.h"
#include "NodeLegacyControls.h"
#include "NodeModSelector.h"
#include "NodeFilter.h"
#include "IconsFontAwesome6.h"

#include <chrono>
#include <cmath>
#include <imgui.h>
#include "implot.h"
#include <algorithm>
#include <array>
#include <optional>

extern TimeData td;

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
static void DrawADI(ImVec2 size, float pitch, float bank, float yaw)
{
    ImVec2 cursorPos = ImGui::GetCursorScreenPos();
    ImDrawList *dl  = ImGui::GetWindowDrawList();
    ImVec2 center = cursorPos + size / 2.0f;
    float radius = size.x / 2.0f - 6.0f;

    // Radius plus bezel
    const float extradius = radius + 6.0f;
    const ImVec2 topleft(center.x - extradius, center.y - extradius);
    const ImVec2 bottomright(center.x + extradius, center.y + extradius);
    dl->PushClipRect(topleft, bottomright);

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


static void DrawEngineIndicator(ImVec2 size, float val)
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

static void DrawStarfield(ImVec2 size, float yaw, float pitch)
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

    dl->PushClipRect(pos, pos + size);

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

void AxisAssignment::ToJSON(crude_json::value &out) {
    out["axis"]       = std::to_string(axis);
    out["joystick"]   = std::to_string(jsnode->id);
    out["deadzone"]   = deadzone;
    out["saturation"] = saturation;
    out["invert"]     = invert;
    out["rescale"]    = rescale;
}

bool AxisAssignment::FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
    Node *node = nodeFromId(std::stoi(in["joystick"].get<std::string>()));
    jsnode     = dynamic_cast<NodeJoystick *>(node);
    if(jsnode) {
        axis       = std::stoi(in["axis"].get<std::string>());
        deadzone   = in["deadzone"].get<crude_json::number>();
        saturation = in["saturation"].get<crude_json::number>();
        invert     = in["invert"].get<bool>();
        rescale    = in["rescale"].get<bool>();
        return true;
    } else {
        return false;
    }
}

void HatAssignment::ToJSON(crude_json::value &out) {
    out["hat"] = std::to_string(hat);
    out["joystick"] = std::to_string(jsnode->id);
}

bool HatAssignment::FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
    Node *node = nodeFromId(std::stoi(in["joystick"].get<std::string>()));
    jsnode     = dynamic_cast<NodeJoystick *>(node);
    if(jsnode) {
        hat = std::stoi(in["hat"].get<std::string>());
        return true;
    } else {
        return false;
    }
}

void ButtonAssignment::ToJSON(crude_json::value &out) {
    out["button"] = std::to_string(button);
    out["joystick"] = std::to_string(jsnode->id);
}

bool ButtonAssignment::FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
    Node *node = nodeFromId(std::stoi(in["joystick"].get<std::string>()));
    jsnode     = dynamic_cast<NodeJoystick *>(node);
    if(jsnode) {
        button = std::stoi(in["button"].get<std::string>());
        return true;
    } else {
        return false;
    }
}




void WizardConfig::ToJSON(crude_json::value &out) {
    if(pitch) {
        crude_json::value tmp;
        pitch->ToJSON(tmp);
        out["pitch"] = tmp;
    }
    if(bank) {
        crude_json::value tmp;
        bank->ToJSON(tmp);
        out["bank"] = tmp;
    }
    if(yaw) {
        crude_json::value tmp;
        yaw->ToJSON(tmp);
        out["yaw"] = tmp;
    }
    if(thrusters) {
        crude_json::value tmp;
        thrusters->ToJSON(tmp);
        out["thrusters"] = tmp;
    }
    if(camera) {
        crude_json::value tmp;
        camera->ToJSON(tmp);
        out["camera"] = tmp;
    }
    if(modkey) {
        crude_json::value tmp;
        modkey->ToJSON(tmp);
        out["modkey"] = tmp;
    }

    // Save modifiers configuration

    auto serializeModifier = [](ModifierBinding &modifier) {
        crude_json::value tmp;

        tmp["color"] = crude_json::array({
            modifier.color.x,
            modifier.color.y,
            modifier.color.z,
            modifier.color.w
        });

        if (modifier.button) {
            crude_json::value button;
            modifier.button->ToJSON(button);
            tmp["button"] = button;
        }

        return tmp;
    };

    out["mod1"] = serializeModifier(mod1);
    out["mod2"] = serializeModifier(mod2);

    // Save actions mapping configuration

    crude_json::value actionsArray = crude_json::array();

    for (auto &action : actions) {
        crude_json::value tmp;

        tmp["nodeType"] = action.nodeType;
        tmp["pinName"] = action.pinName;
        tmp["modifier"] = std::to_string(action.modifier);

        if (action.button) {
            crude_json::value button;
            action.button->ToJSON(button);
            tmp["button"] = button;
        }

        actionsArray.push_back(tmp);
    }
    if(actions.size() > 0)
        out["actions"] = actionsArray;

    // Save key bindings configuration
    crude_json::value keyBindArray = crude_json::array();
    
    for (auto &keybind : keybinds) {
        crude_json::value tmp;

        tmp["key"] = std::to_string(keybind.bind.key);
        tmp["ctrl"] = keybind.bind.ctrl;
        tmp["alt"] = keybind.bind.alt;
        tmp["shift"] = keybind.bind.shift;
        tmp["modifier"] = std::to_string(keybind.modifier);

        if (keybind.button) {
            crude_json::value button;
            keybind.button->ToJSON(button);
            tmp["button"] = button;
        }

        keyBindArray.push_back(tmp);
    }
    if(keybinds.size() > 0)
        out["keybinds"] = keyBindArray;
    
}

bool WizardConfig::FromJSON(crude_json::value &in, std::function<Node *(int)> nodeFromId) {
    if(in.contains("pitch")) {
        AxisAssignment tmp;
        if(tmp.FromJSON(in["pitch"], nodeFromId))
            pitch = tmp;
    }
    if(in.contains("bank")) {
        AxisAssignment tmp;
        if(tmp.FromJSON(in["bank"], nodeFromId))
            bank = tmp;
    }
    if(in.contains("yaw")) {
        AxisAssignment tmp;
        if(tmp.FromJSON(in["yaw"], nodeFromId))
            yaw = tmp;
    }
    if(in.contains("thrusters")) {
        AxisAssignment tmp;
        if(tmp.FromJSON(in["thrusters"], nodeFromId))
            thrusters = tmp;
    }
    if(in.contains("camera")) {
        HatAssignment tmp;
        if(tmp.FromJSON(in["camera"], nodeFromId))
            camera = tmp;
    }
    if(in.contains("modkey")) {
        ButtonAssignment tmp;
        if(tmp.FromJSON(in["modkey"], nodeFromId))
            modkey = tmp;
    }

    actions.clear();

    if (in.contains("actions") && in["actions"].is_array()) {
        for (auto &entry : in["actions"].get<crude_json::array>()) {
            ActionBinding action;

            action.nodeType = entry["nodeType"].get<std::string>();
            action.pinName = entry["pinName"].get<std::string>();
            action.modifier = std::stoi(entry["modifier"].get<std::string>());

            if (entry.contains("button")) {
                ButtonAssignment tmp;
                if (tmp.FromJSON(entry["button"], nodeFromId))
                    action.button = tmp;
            }

            actions.push_back(std::move(action));
        }
    }

    auto deserializeModifier = [&](const char *name, ModifierBinding &modifier) {
        if (!in.contains(name))
            return;

        auto &entry = in[name];

        if (entry.contains("color")) {
            auto &color = entry["color"];

            if (color.is_array()) {
                modifier.color = ImVec4(
                    color[0].get<crude_json::number>(),
                    color[1].get<crude_json::number>(),
                    color[2].get<crude_json::number>(),
                    color[3].get<crude_json::number>()
                );
            }
        }

        modifier.button.reset();

        if (entry.contains("button")) {
            ButtonAssignment tmp;
            if (tmp.FromJSON(entry["button"], nodeFromId))
                modifier.button = tmp;
        }
    };

    deserializeModifier("mod1", mod1);
    deserializeModifier("mod2", mod2);

    // Key bindings
    keybinds.clear();

    if (in.contains("keybinds") && in["keybinds"].is_array()) {
        for (auto &entry : in["keybinds"].get<crude_json::array>()) {
            KeyBinding kb;

            kb.bind.key = std::stoi(entry["key"].get<std::string>());
            kb.bind.ctrl = entry["ctrl"].get<bool>();
            kb.bind.alt = entry["alt"].get<bool>();
            kb.bind.shift = entry["shift"].get<bool>();
            kb.modifier = std::stoi(entry["modifier"].get<std::string>());

            if (entry.contains("button")) {
                ButtonAssignment tmp;
                if (tmp.FromJSON(entry["button"], nodeFromId))
                    kb.button = tmp;
            }

            keybinds.push_back(std::move(kb));
        }
    }


    return true;
}

// TODO: merge with the one in NodeJoystick
static float TransformAxisValue(AxisAssignment *ctx, float f)
{
    float deadzone = ctx->deadzone;
    if(fabs(f) < deadzone) {
        f = 0.0f;
    } else if(f < 0.0) {
        f = std::max(-1.0f, (f + deadzone) / (ctx->saturation - deadzone));
    } else {
        f = std::min(1.0f, (f - deadzone) / (ctx->saturation - deadzone));
    }

    if(ctx->rescale) {
        f = (f + 1.0f) / 2.0f;
        if(f < 0.001f) f = 0.0f;
    }
    if(ctx->invert) f = -f;

    return f;
}


static void TransferFunctionEditor(ImVec2 size, const char *label, AxisAssignment *ctx, float currentValue)
{
//    const ImVec4 deadzone_col(0.2f, 0.8f, 1.f, 1.f);
    const ImU32 deadzone_col = IM_COL32(51, 204, 255, 255);
    const ImU32 deadzone_fill = IM_COL32(51, 204, 255, 35);

    const ImU32 saturation_col = IM_COL32(255, 153, 51, 255);
    const ImU32 saturation_fill = IM_COL32(255, 153, 51, 35);

    // Make drag lines invisibles to limit clutter
    const ImVec4 invisible_col(0.f, 0.f, 0.f, 0.f);

    ctx->deadzone = std::clamp(ctx->deadzone, 0.0f, 0.99f);
    ctx->saturation = std::clamp(ctx->saturation, ctx->deadzone + 0.01f, 1.f);

    ImPlot::SetNextAxesLimits(-1.1, 1.1, -1.1, 1.1, ImGuiCond_Always);

    if(ImPlot::BeginPlot(label, size, ImPlotFlags_NoLegend)) {
        ImPlot::SetupAxes("Input", "Output", ImPlotAxisFlags_Lock | ImPlotAxisFlags_NoTickLabels, ImPlotAxisFlags_Lock | ImPlotAxisFlags_NoTickLabels);

        // Plot "transfer" function
        constexpr int N = 101;
        float xs[N], ys[N];
        for(int i = 0; i < N; ++i) {
            float x = -1.f + 2.f * i / (N - 1);
            xs[i] = x;
            ys[i] = TransformAxisValue(ctx, x);
        }
        ImPlot::PlotLine("Response", xs, ys, N);

        ImDrawList* draw = ImPlot::GetPlotDrawList();

        ImPlot::PushPlotClipRect();

        // Draw deadzone
        ImVec2 dz_min = ImPlot::PlotToPixels(-ctx->deadzone, -1.1);
        ImVec2 dz_max = ImPlot::PlotToPixels(ctx->deadzone, 1.1);

        draw->AddRectFilled(ImVec2(dz_min.x+1, dz_max.y), ImVec2(dz_max.x+1, dz_min.y), deadzone_fill);

        // Negative saturation zone
        ImVec2 sat_left_min = ImPlot::PlotToPixels(-1.1, -1.0);
        ImVec2 sat_left_max = ImPlot::PlotToPixels(-ctx->saturation, 1.0);

        draw->AddRectFilled(ImVec2(sat_left_min.x, sat_left_max.y), ImVec2(sat_left_max.x, sat_left_min.y), saturation_fill);

        // Positive saturation zone
        ImVec2 sat_right_min = ImPlot::PlotToPixels(ctx->saturation, -1.0);
        ImVec2 sat_right_max = ImPlot::PlotToPixels(1.1, 1.0);

        draw->AddRectFilled(ImVec2(sat_right_min.x, sat_right_max.y), ImVec2(sat_right_max.x, sat_right_min.y), saturation_fill);

        ImPlot::PopPlotClipRect();

        // Draggable deadzone boundaries
        double dz_pos = ctx->deadzone;
        double dz_neg = -ctx->deadzone;

        if(ImPlot::DragLineX(0, &dz_pos, invisible_col, 8.f, ImPlotDragToolFlags_None)) {
            ctx->deadzone = std::clamp((float)std::abs(dz_pos), 0.f, ctx->saturation - 0.01f);
        }

        if(ImPlot::DragLineX(1, &dz_neg, invisible_col, 8.f, ImPlotDragToolFlags_None)) {
            ctx->deadzone = std::clamp((float)std::abs(dz_neg), 0.f, ctx->saturation - 0.01f);
        }

        // Draggable saturation boundaries
        double sat_pos = ctx->saturation;
        double sat_neg = -ctx->saturation;

        if(ImPlot::DragLineX(2, &sat_pos, invisible_col, 8.f, ImPlotDragToolFlags_None)) {
            ctx->saturation = std::clamp((float)std::abs(sat_pos), ctx->deadzone + 0.01f, 1.f);
        }

        if(ImPlot::DragLineX(3, &sat_neg, invisible_col, 8.f, ImPlotDragToolFlags_None)) {
            ctx->saturation = std::clamp((float)std::abs(sat_neg), ctx->deadzone + 0.01f, 1.f);
        }

        // Current value
        double cx = currentValue;
        double cy = TransformAxisValue(ctx, currentValue);

        ImPlot::SetNextMarkerStyle(ImPlotMarker_Circle, 3.f, ImVec4(1.f, 1.f, 1.f, 1.f));
        ImPlot::PlotScatter("Current", &cx, &cy, 1);

        // Legend
        ImPlot::PushPlotClipRect();

        const ImVec2 legend_pos = ImPlot::PlotToPixels(-0.92, 0.88);

        const auto LegendItem = [&](const char* text, ImU32 color, float y) {
            draw->AddCircleFilled(ImVec2(legend_pos.x, y), 4.f, color);
            draw->AddText(ImVec2(legend_pos.x + 10.f, y - ImGui::GetTextLineHeight() * 0.5f), ImGui::GetColorU32(ImGuiCol_Text), text);
        };

        LegendItem("Deadzone", deadzone_col, legend_pos.y);
        LegendItem("Saturation", saturation_col, legend_pos.y + ImGui::GetTextLineHeightWithSpacing());

        ImPlot::PopPlotClipRect();

        ImPlot::EndPlot();
    }
}



#define DETECT_TIME_MS 250
#define DETECT_RANGE 10000
#define CONFIGURE_PITCH 0
#define CONFIGURE_BANK 1
#define CONFIGURE_YAW 2
#define CONFIGURE_ENGINE 3

void Candidate::Update(NodeJoystick *js, int best, int ax) {
    if(found) return; // we already made our bed
    if(best < bestRange) return;
    if(best < DETECT_RANGE) return;

    // new better candidate
    if(jsnode != js || ax != axis) {
        when = std::chrono::steady_clock::now();
        jsnode = js;
        bestRange = best;
        axis = ax;
    } else {
        bestRange = best;
        auto now = std::chrono::steady_clock::now();
        auto elapsed = std::chrono::duration_cast<std::chrono::milliseconds>(now - when);

        if(elapsed.count() >= DETECT_TIME_MS && bestRange > DETECT_RANGE) {
            found = true;
        }
    }
}

void AxisDetector::Reset(const std::vector<std::unique_ptr<Node>> &nodes) {
    axisRanges.clear();
    bestCandidate = {};
    for(auto &node: nodes) {
        NodeJoystick *jsnode = dynamic_cast<NodeJoystick*>(node.get());
        if(jsnode && jsnode->IsAttached()) {
            jsnode->enabled = true;
            Joystick *joy = jsnode->GetJoystick();
            assert(joy);
            auto jstate = joy->GetState();
            for(auto &val: jstate->axis) {
                axisRanges[jsnode].emplace_back(val);
            }
        }
    }
}

std::optional<Candidate> AxisDetector::Update() {
    for(auto &[jsnode, ranges]: axisRanges) {
        if(jsnode->IsAttached()) {
            Joystick *joy = jsnode->GetJoystick();
            assert(joy);
            auto jstate = joy->GetState();
            int idx = 0;
            for(auto val: jstate->axis) {
                int idxAxis = idx++;
                int range = ranges[idxAxis].Update(val);
                bestCandidate.Update(jsnode, range, idxAxis);
            }
        }
    }

    if(bestCandidate.Found()) {
        return bestCandidate;
    }
    return std::nullopt;
}

void ButtonDetector::Reset(const std::vector<std::unique_ptr<Node>> &n) {
    detected.reset();
    nodes.clear();
    for(auto &node: n) {
        NodeJoystick *jsnode = dynamic_cast<NodeJoystick*>(node.get());
        if(jsnode && jsnode->IsAttached()) {
            nodes.push_back(jsnode);
        }
    }
}

std::optional<ButtonAssignment> ButtonDetector::Update() {
    if(detected) return detected;

    for(Node *node: nodes) {
        NodeJoystick *jsnode = dynamic_cast<NodeJoystick*>(node);
        if(jsnode && jsnode->IsAttached()) {
            jsnode->enabled = true;
            Joystick *joy = jsnode->GetJoystick();
            assert(joy);
            auto jstate = joy->GetState();
            int idx = 0;
            for(auto val: jstate->btns) {
                if(val) {
                    detected = {jsnode, idx};
                    return detected;
                }
                idx++;
            }
        }
    }

    return std::nullopt;
}

void HatDetector::Reset(const std::vector<std::unique_ptr<Node>> &n) {
    detected.reset();
    nodes.clear();
    for(auto &node: n) {
        NodeJoystick *jsnode = dynamic_cast<NodeJoystick*>(node.get());
        if(jsnode && jsnode->IsAttached()) {
            nodes.push_back(jsnode);
        }
    }
}

std::optional<HatAssignment> HatDetector::Update() {
    if(detected) return detected;

    for(Node *node: nodes) {
        NodeJoystick *jsnode = dynamic_cast<NodeJoystick*>(node);
        if(jsnode && jsnode->IsAttached()) {
            jsnode->enabled = true;
            Joystick *joy = jsnode->GetJoystick();
            assert(joy);
            auto jstate = joy->GetState();
            int idx = 0;
            for(auto val: jstate->hats) {
                if(val != Pin::hat::CENTERED) {
                    detected = {jsnode, idx};
                    return detected;
                }
                idx++;
            }
        }
    }

    return std::nullopt;
}

bool AssignButton(const char *str_id, std::optional<ButtonAssignment> &assignment, ButtonDetector &detector)
{
    static ImGuiID activeId;

    ImGuiID id = ImGui::GetID(str_id);
    bool changed = false;

    ImGui::PushID(str_id);

    if(activeId == id) {
        ImGui::ProgressBar(-1.0f * (float)ImGui::GetTime(), ImVec2(-FLT_MIN,0.0f), "Press a button...");

        if(ImGui::IsKeyPressed(ImGuiKey_Escape))
            activeId = 0;
        else if(auto detected = detector.Update()) {
            assignment = *detected;
            activeId = 0;
            changed = true;
        }
    } else if(assignment) {
        Pin *pin = assignment->jsnode->PinFromButton(assignment->button);
        ImGui::TextUnformatted(pin->displayname.c_str());

        float buttonWidth = ImGui::GetFrameHeight();
        float rightEdge = ImGui::GetCursorPosX() + ImGui::GetContentRegionAvail().x;

        ImGui::SameLine();
        ImGui::SetCursorPosX(rightEdge - buttonWidth);

        ImGui::PushStyleColor(ImGuiCol_Button,        ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_ButtonHovered, ImVec4(0, 0, 0, 0));
        ImGui::PushStyleColor(ImGuiCol_ButtonActive,  ImVec4(0, 0, 0, 0));
        ImGui::PushStyleVar(ImGuiStyleVar_FrameBorderSize, 0.0f);
        if(ImGui::SmallButton(ICON_FA_TRASH_CAN)) {
            assignment.reset();
            changed = true;
        }
        ImGui::PopStyleVar();
        ImGui::PopStyleColor(3);
        if(ImGui::IsItemHovered()) {
            ImGui::SetTooltip("Clear assignment");
        }
    } else {
        if(ImGui::Button("Assign...", ImVec2(-FLT_MIN,0.0f))) {
            detector.Reset();
            activeId = id;
        }
    }

    ImGui::PopID();

    return changed;
}
static bool TableCombo(const char* id, const char* preview)
{
    ImGui::SetNextItemWidth(-FLT_MIN);
    return ImGui::BeginCombo(id, preview, ImGuiComboFlags_NoArrowButton);
}

static float drawStripedBox(
    ImDrawList* dl,
    ImVec2 p,
    float height,
    const char* label,
    const ImVec4& mod1Color,
    const ImVec4& mod2Color)
{
    const ImVec2 textSize = ImGui::CalcTextSize(label);
    const float padding = ImGui::GetStyle().FramePadding.x;
    const float width = textSize.x + padding * 2.0f;

    // Clip a polygon against x - y >= boundary or x - y <= boundary.
    auto clipPolygon = [p](std::vector<ImVec2> poly,
                          float boundary,
                          bool keepGreater)
    {
        std::vector<ImVec2> result;

        if (poly.empty())
            return result;

        auto distance = [boundary, keepGreater, p](ImVec2 v) {
            float d = (v.x - p.x) + (v.y - p.y) - boundary;
            return keepGreater ? d : -d;
        };

        ImVec2 a = poly.back();
        float da = distance(a);

        for (const ImVec2& b : poly) {
            float db = distance(b);

            if ((da >= 0.0f) != (db >= 0.0f)) {
                float t = da / (da - db);

                result.emplace_back(
                    a.x + (b.x - a.x) * t,
                    a.y + (b.y - a.y) * t);
            }

            if (db >= 0.0f)
                result.push_back(b);

            a = b;
            da = db;
        }

        return result;
    };

    // The rectangle's x-y range is [-height, width].
    // Divide that range into three equal diagonal bands.
    const float minValue = 0.0f;
    const float maxValue = width + height;
    const float bandWidth = (maxValue - minValue) / 3.0f;

    const float rounding = std::min(ImGui::GetStyle().FrameRounding, height * 0.5f);

    std::vector<ImVec2> rect;

    auto addArc = [&](ImVec2 center, float a0, float a1) {
        constexpr int segments = 6;

        for (int i = 0; i <= segments; ++i) {
            float a = a0 + (a1 - a0) * (float)i / segments;

            rect.emplace_back(
                center.x + cosf(a) * rounding,
                center.y + sinf(a) * rounding);
        }
    };

    const float pi = PI;

    addArc(ImVec2(p.x + width - rounding, p.y + rounding), -pi * 0.5f, 0.0f);
    addArc(ImVec2(p.x + width - rounding, p.y + height - rounding), 0.0f, pi * 0.5f);
    addArc(ImVec2(p.x + rounding, p.y + height - rounding), pi * 0.5f, pi);
    addArc(ImVec2(p.x + rounding, p.y + rounding), pi, pi * 1.5f);

    auto drawBand = [&](int index, ImU32 color) {
        float lo = minValue + bandWidth * index;
        float hi = lo + bandWidth;

        auto poly = clipPolygon(rect, lo, true);
        poly = clipPolygon(poly, hi, false);

        if (poly.size() >= 3)
            dl->AddConvexPolyFilled(poly.data(), static_cast<int>(poly.size()), color);
    };

    drawBand(0, ImGui::GetColorU32(mod1Color));
    drawBand(2, ImGui::GetColorU32(mod2Color));

    const ImVec2 textPos(p.x + (width - textSize.x) * 0.5f, p.y + (height - textSize.y) * 0.5f);
    dl->AddText(textPos, ImGui::GetColorU32(ImGuiCol_Text), label);

    return width;
}
#include "Keymap.h"
#include "Orbiter.h"
extern Orbiter *g_pOrbiter;

void ControllerGraph::DrawWizardActions()
{
    // ---------------------------------------------------------
    // Modifiers
    // ---------------------------------------------------------

    ImGui::SeparatorText("Modifiers");

    if (ImGui::BeginTable("ModifiersTable", 3,
        ImGuiTableFlags_Resizable |
        ImGuiTableFlags_RowBg |
        ImGuiTableFlags_BordersOuter |
        ImGuiTableFlags_BordersV |
        ImGuiTableFlags_NoBordersInBody))
    {
        ImGui::TableSetupColumn("Modifier", ImGuiTableColumnFlags_WidthFixed, 100.0f);
        ImGui::TableSetupColumn("Button", ImGuiTableColumnFlags_WidthFixed, 100.0f);
        ImGui::TableSetupColumn("Controller", ImGuiTableColumnFlags_WidthStretch);

        ImGui::TableHeadersRow();

        int id = 0;

        for (auto* mod : { &wcfg.mod1, &wcfg.mod2 })
        {
            ImGui::PushID(id);

            ImGui::TableNextRow();

            // Modifier color box
            ImGui::TableSetColumnIndex(0);

            const char* label = (id == 0) ? "Mod1" : "Mod2";

            constexpr float paddingX = 8.0f;
            constexpr float paddingY = 4.0f;

            ImVec2 textSize = ImGui::CalcTextSize(label);

            ImVec2 buttonSize(textSize.x + paddingX * 2.0f, textSize.y + paddingY * 2.0f);

            ImGui::ColorButton("##Color", mod->color,
                ImGuiColorEditFlags_NoTooltip |
                ImGuiColorEditFlags_NoBorder,
                buttonSize);

            if (ImGui::IsItemClicked())
                ImGui::OpenPopup("ColorPicker");

            if (ImGui::BeginPopup("ColorPicker")) {
                ImGui::ColorPicker3("##Picker", (float*)&mod->color);
                ImGui::EndPopup();
            }

            ImVec2 min = ImGui::GetItemRectMin();
            ImVec2 max = ImGui::GetItemRectMax();

            ImVec2 textPos(
                min.x + (max.x - min.x - textSize.x) * 0.5f,
                min.y + (max.y - min.y - textSize.y) * 0.5f
            );

            ImGui::GetWindowDrawList()->AddText(textPos, ImGui::GetColorU32(ImGuiCol_Text), label);

            // Physical button assignment
            ImGui::TableSetColumnIndex(1);

            AssignButton("##assign", mod->button, btnDetector);

            // Controller name
            ImGui::TableSetColumnIndex(2);

            if (mod->button)
                ImGui::TextUnformatted(mod->button->jsnode->name.c_str());
            else
                ImGui::TextUnformatted("-");

            ImGui::PopID();
            ++id;
        }

        ImGui::EndTable();
    }

    // ---------------------------------------------------------
    // Actions
    // ---------------------------------------------------------

    auto drawBox = [](ImDrawList* dl, ImVec2 p, float height,
                        const ImVec4& color, const char* text) {
        constexpr float paddingX = 5.0f;

        ImVec2 textSize = ImGui::CalcTextSize(text);
        float width = textSize.x + paddingX * 2.0f;

        ImVec2 max(p.x + width, p.y + height);

        float rounding = ImGui::GetStyle().FrameRounding;

        dl->AddRectFilled(p, max, ImGui::GetColorU32(color), rounding);

        ImVec2 textPos(p.x + (width - textSize.x) * 0.5f, p.y + (height - textSize.y) * 0.5f);

        dl->AddText(textPos, ImGui::GetColorU32(ImGuiCol_Text), text);

        return width;
    };

    auto drawModifier = [&](int value, ImVec2 min, ImVec2 max) {
        constexpr float paddingX = 5.0f;

        float size = ImGui::GetTextLineHeight();
        float gap = 4.0f;
        float plusWidth = ImGui::CalcTextSize("+").x;

        float noneWidth = ImGui::CalcTextSize("None").x + paddingX * 2.0f;
        float mod1Width = ImGui::CalcTextSize("Mod1").x + paddingX * 2.0f;
        float mod2Width = ImGui::CalcTextSize("Mod2").x + paddingX * 2.0f;
        float anyWidth = ImGui::CalcTextSize("Any").x + paddingX * 2.0f;

        float width = 0.0f;

        switch (value) {
        case 0:
            width = noneWidth;
            break;
        case 1:
            width = mod1Width;
            break;
        case 2:
            width = mod2Width;
            break;
        case 3:
            width = mod1Width + mod2Width + plusWidth + gap * 2.0f;
            break;
        case 4:
            width = anyWidth;
            break;
        }

        float x = min.x + (max.x - min.x - width) * 0.5f;
        float y = min.y + (max.y - min.y - size) * 0.5f;

        ImDrawList* dl = ImGui::GetWindowDrawList();

        if (value == 0) {
            drawBox(dl, ImVec2(x, y), size, ImVec4(0, 0, 0, 0), "None");
        }

        if (value == 1 || value == 3) {
            float w = drawBox(dl, ImVec2(x, y), size, wcfg.mod1.color, "Mod1");
            x += w;
        }

        if (value == 3) {
            dl->AddText(ImVec2(x + gap, y), ImGui::GetColorU32(ImGuiCol_Text), "+");

            x += gap + plusWidth + gap;
        }

        if (value == 2 || value == 3) {
            drawBox(dl, ImVec2(x, y), size, wcfg.mod2.color, "Mod2");
        }
        if (value == 4) {
            drawStripedBox(dl, ImVec2(x, y), size, "Any", wcfg.mod1.color, wcfg.mod2.color);
        }
    };

    ImGui::SeparatorText("Actions mapping");

    ImGui::PushStyleVar(ImGuiStyleVar_CellPadding, ImVec2(0.0f, 0.0f));

    if (ImGui::BeginTable("ActionsTable", 6,
        ImGuiTableFlags_Resizable |
        ImGuiTableFlags_RowBg |
        ImGuiTableFlags_BordersOuter |
        ImGuiTableFlags_BordersV))
    {
        ImGui::TableSetupColumn("Modifier", ImGuiTableColumnFlags_WidthFixed, 110.0f);
        ImGui::TableSetupColumn("Action group", ImGuiTableColumnFlags_WidthStretch);
        ImGui::TableSetupColumn("Action", ImGuiTableColumnFlags_WidthStretch);
        ImGui::TableSetupColumn("Button", ImGuiTableColumnFlags_WidthFixed, 110.0f);
        ImGui::TableSetupColumn("Controller", ImGuiTableColumnFlags_WidthFixed);
        ImGui::TableSetupColumn("Delete", ImGuiTableColumnFlags_WidthFixed, 30.0f);

        ImGui::TableHeadersRow();

        for (size_t i = 0; i < wcfg.actions.size(); ) {
            auto &binding = wcfg.actions[i];
            bool remove = false;

            ImGui::PushID(static_cast<int>(i));
            ImGui::TableNextRow();

            // -------------------------------------------------
            // Modifier
            // -------------------------------------------------

            ImGui::TableSetColumnIndex(0);

            if (TableCombo("##Modifier", " ")) {
                for (int j = 0; j < 5; ++j) {
                    ImGui::PushID(j);

                    if (ImGui::Selectable("##Modifier", binding.modifier == j, 0,
                                          ImVec2(0, ImGui::GetTextLineHeightWithSpacing()))) {
                        binding.modifier = j;
                    }

                    drawModifier(j, ImGui::GetItemRectMin(), ImGui::GetItemRectMax());

                    if (binding.modifier == j)
                        ImGui::SetItemDefaultFocus();

                    ImGui::PopID();
                }

                ImGui::EndCombo();
            }

            drawModifier(binding.modifier, ImGui::GetItemRectMin(), ImGui::GetItemRectMax());

            // -------------------------------------------------
            // Action group
            // -------------------------------------------------

            ImGui::TableSetColumnIndex(1);

            const auto nodeName = [this](const std::string& type) {
                return GetActionNode(type)->name.c_str();
            };

            const char* groupPreview = binding.nodeType.empty() ? "Select group" : nodeName(binding.nodeType);

            if (TableCombo("##Group", groupPreview)) {
                for (auto &[group, actions] : wcfg.actionsMap) {
                    if (ImGui::Selectable(nodeName(group), binding.nodeType == group)) {
                        binding.nodeType = group;
                        binding.pinName.clear();
                    }
                }

                ImGui::EndCombo();
            }

            // -------------------------------------------------
            // Action
            // -------------------------------------------------

            ImGui::TableSetColumnIndex(2);

            auto groupIt = wcfg.actionsMap.find(binding.nodeType);

            if (groupIt != wcfg.actionsMap.end()) {
                auto& groupActions = groupIt->second;

                const auto pinDisplayName = [&](const std::string &internalName) {
                   for (auto &action : groupActions) {
                       if(action.internalname == internalName)
                           return action.displayname.c_str();
                   }
                   return internalName.c_str();
                };


                const char* actionPreview = binding.pinName.empty() ? "Select action" : pinDisplayName(binding.pinName);

                if (TableCombo("##Action", actionPreview)) {
                    for (auto &action : groupActions) {
                        if (ImGui::Selectable(action.displayname.c_str(), binding.pinName == action.internalname)) {
                            binding.pinName = action.internalname;
                        }
                    }

                    ImGui::EndCombo();
                }
            } else {
                ImGui::BeginDisabled();

                if (TableCombo("##Action", "Select action"))
                    ImGui::EndCombo();

                ImGui::EndDisabled();
            }

            // -------------------------------------------------
            // Button assignment
            // -------------------------------------------------

            ImGui::TableSetColumnIndex(3);

            AssignButton("##Button", binding.button, btnDetector);

            ImGui::TableSetColumnIndex(4);

            if (binding.button)
                ImGui::TextUnformatted(binding.button->jsnode->name.c_str());
            else
                ImGui::TextUnformatted("-");



            // -------------------------------------------------
            // Remove row
            // -------------------------------------------------

            ImGui::TableSetColumnIndex(5);

            if (ImGui::SmallButton(ICON_FA_TRASH_CAN))
                remove = true;

            ImGui::PopID();

            if (remove)
                wcfg.actions.erase(wcfg.actions.begin() + i);
            else
                ++i;
        }

        // -----------------------------------------------------
        // New entry
        // -----------------------------------------------------

        ImGui::TableNextRow();
        ImGui::TableSetColumnIndex(0);

        ImGui::EndTable();
    }
    if (ImGui::Button("New mapping"))
        wcfg.actions.emplace_back();



    // ---------------------------------------------------------
    // Key bindings
    // ---------------------------------------------------------

    ImGui::SeparatorText("Key bindings");

    if (ImGui::BeginTable("KeyBindsTable", 5,
        ImGuiTableFlags_Resizable |
        ImGuiTableFlags_RowBg |
        ImGuiTableFlags_BordersOuter |
        ImGuiTableFlags_BordersV))
    {
        ImGui::TableSetupColumn("Modifier", ImGuiTableColumnFlags_WidthFixed, 110.0f);
        ImGui::TableSetupColumn("Key", ImGuiTableColumnFlags_WidthStretch);
        ImGui::TableSetupColumn("Button", ImGuiTableColumnFlags_WidthFixed, 110.0f);
        ImGui::TableSetupColumn("Controller", ImGuiTableColumnFlags_WidthFixed);
        ImGui::TableSetupColumn("Delete", ImGuiTableColumnFlags_WidthFixed, 30.0f);

        ImGui::TableHeadersRow();
        int id = 0;
        const Keymap &keymap = g_pOrbiter->keymap;
        for (size_t i = 0; i < wcfg.keybinds.size(); ) {
            auto &keybind = wcfg.keybinds[i];
            ImGui::PushID(id);
            ImGui::TableNextRow();

            // -------------------------------------------------
            // Modifier
            // -------------------------------------------------

            ImGui::TableSetColumnIndex(0);

            if (TableCombo("##Modifier", " ")) {
                for (int j = 0; j < 5; ++j) {
                    ImGui::PushID(j);

                    if (ImGui::Selectable("##Modifier", keybind.modifier == j, 0,
                                          ImVec2(0, ImGui::GetTextLineHeightWithSpacing()))) {
                        keybind.modifier = j;
                    }

                    drawModifier(j, ImGui::GetItemRectMin(), ImGui::GetItemRectMax());

                    if (keybind.modifier == j)
                        ImGui::SetItemDefaultFocus();

                    ImGui::PopID();
                }

                ImGui::EndCombo();
            }

            drawModifier(keybind.modifier, ImGui::GetItemRectMin(), ImGui::GetItemRectMax());

            // -------------------------------------------------
            // Modifier
            // -------------------------------------------------
            ImGui::TableSetColumnIndex(1);
            WORD key = (WORD)(keybind.bind.key);
            char buf[32];
            keymap.PrintStr(buf, key);

            ImGui::SetNextItemWidth(60);
            if(ImGui::InputText("##keybind",buf, 32)) {
                uint16_t val;
                if(keymap.ScanStr(buf, val)) {
                    keybind.bind.key = (int)val;
                }
            }
            ImGui::SameLine();
            ImGui::Checkbox("Ctrl", &keybind.bind.ctrl);
            ImGui::SameLine();
            ImGui::Checkbox("Alt", &keybind.bind.alt);
            ImGui::SameLine();
            ImGui::Checkbox("Shift", &keybind.bind.shift);


            // -------------------------------------------------
            // Button
            // -------------------------------------------------
            ImGui::TableSetColumnIndex(2);

            AssignButton("##Button", keybind.button, btnDetector);

            ImGui::TableSetColumnIndex(3);

            if (keybind.button)
                ImGui::TextUnformatted(keybind.button->jsnode->name.c_str());
            else
                ImGui::TextUnformatted("-");



            // -------------------------------------------------
            // Remove row
            // -------------------------------------------------

            ImGui::TableSetColumnIndex(4);
            bool remove = false;
            if (ImGui::SmallButton(ICON_FA_TRASH_CAN))
                remove = true;

            ImGui::PopID();

            if (remove)
                wcfg.keybinds.erase(wcfg.keybinds.begin() + i);
            else
                ++i;

            ++id;
        }

        ImGui::EndTable();
    }
    if (ImGui::Button("New key"))
        wcfg.keybinds.emplace_back();


    ImGui::PopStyleVar(1);
}

bool ControllerGraph::DrawWizard()
{
    auto configureAxis = [this](ImVec2 size, const char *title, const char *axisDetectText, std::optional<AxisAssignment> &aa, int axis) {
        const ImGuiStyle& style = ImGui::GetStyle();
        float ctrlWidth = (size.x - style.ItemSpacing.x) / 2.0f;
        ImVec2 ctrlSize(ctrlWidth, ctrlWidth);

        ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);
        ImGui::SeparatorText(title);
        ImGui::PopFont();
        if(aa) {
            if(ImGui::Button("Reset axis configuration")) {
                axisDetector.Reset(nodes);
                aa.reset();
                return;
            }
            ImGui::SameLine();
            if(ImGui::Button("Invert axis")) {
                aa->invert = !aa->invert;
            }
            if(axis == CONFIGURE_ENGINE) {
                ImGui::SameLine();
                if(ImGui::Checkbox("Rescale axis", &aa->rescale)) {
                    if(aa->rescale) {
                        aa->deadzone = 0.0f;
                    }
                }
            }

            NodeJoystick *jsnode = aa->jsnode;
            if(!jsnode->IsAttached()) {
                axisDetector.Reset(nodes);
                aa.reset();
                return;
            }
            Joystick *joy = jsnode->GetJoystick();
            auto *jstate = joy->GetState();
            auto normalize = [](int v) { return  v < 0 ? v / 32768.0f : v / 32767.0f; };
            float rawVal = normalize(jstate->axis[aa->axis]);
            float calibratedVal = TransformAxisValue(&*aa, rawVal);

            switch(axis) {
                case CONFIGURE_PITCH:
                    DrawADI(ctrlSize, calibratedVal, 0.0f, 0.0f);
                    break;
                case CONFIGURE_BANK:
                    DrawADI(ctrlSize, 0.0f, calibratedVal, 0.0f);
                    break;
                case CONFIGURE_YAW:
                    DrawADI(ctrlSize, 0.0f, 0.0f, calibratedVal);
                    break;
                case CONFIGURE_ENGINE:
                    DrawEngineIndicator(ctrlSize, calibratedVal);
                    break;
            }
            ImGui::SameLine();
            TransferFunctionEditor(ctrlSize, "Calibration", &*aa, rawVal);
        } else {
            ImGui::Dummy(size);
            const ImGuiStyle& style = ImGui::GetStyle();
            ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);

            ImVec2 pos = ImGui::GetItemRectMin();
            ImVec2 textSize = ImGui::CalcTextSize(axisDetectText);

            ImGui::GetWindowDrawList()->AddText(pos + (size - textSize) * 0.5f, ImGui::GetColorU32(ImGuiCol_Text), axisDetectText);

            ImGui::PopFont();
            auto candidate = axisDetector.Update();
            if(candidate) {
                constexpr float defaultDeadzone = 0.1f;
                constexpr float defaultSaturation = 1.0f;
                aa = { candidate->jsnode, candidate->axis, false, false, defaultDeadzone, defaultSaturation };
            }
        }
    };

    auto configureCamera = [this](ImVec2 size, const char *title, const char *axisDetectText, std::optional<HatAssignment> &ha, std::optional<ButtonAssignment> &ba) {
        const ImGuiStyle& style = ImGui::GetStyle();
        float ctrlWidth = (size.x - style.ItemSpacing.x) / 2.0f;
        ImVec2 ctrlSize(ctrlWidth, ctrlWidth);

        ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);
        ImGui::SeparatorText(title);
        ImGui::PopFont();
        if(ha) {
            ImGui::BeginGroup();
            if(ImGui::Button("Reset camera configuration")) {
                hatDetector.Reset(nodes);
                ha.reset();
                ImGui::EndGroup();
                return;
            }
//            ImGui::SameLine();
//            if(ImGui::Button("Invert axis")) {
//                ha->flip = !ha->flip;
//            }
            NodeJoystick *jsnode = ha->jsnode;
            if(!jsnode->IsAttached()) {
                hatDetector.Reset(nodes);
                btnDetector.Reset(nodes);
                ha.reset();
                ba.reset();
                ImGui::EndGroup();
                return;
            }
            Joystick *joy = jsnode->GetJoystick();
            auto *jstate = joy->GetState();
            Pin::hat hat = jstate->hats[ha->hat];

            static float yaw = 0.0f;
            static float pitch = 0.0f;
            if(hat & Pin::hat::DOWN)  pitch -= td.SysDT;
            if(hat & Pin::hat::UP)    pitch += td.SysDT;
            if(hat & Pin::hat::RIGHT) yaw += td.SysDT;
            if(hat & Pin::hat::LEFT)  yaw -= td.SysDT;
            DrawStarfield(ctrlSize, yaw, pitch);
            ImGui::EndGroup();
            ImGui::SameLine();
            if(ba) {
                if(ImGui::Button("Reset alternative button assignment")) {
                    btnDetector.Reset(nodes);
                    ba.reset();
                    return;
                }

                const char *configuredText = "Alternative button configured";

                ImVec2 pos = ImGui::GetItemRectMin();
                ImVec2 textSize = ImGui::CalcTextSize(configuredText);

                ImGui::GetWindowDrawList()->AddText(pos + (ctrlSize - textSize) * 0.5f, ImGui::GetColorU32(ImGuiCol_Text), configuredText);

            } else {
                const char *btnDetectText = "Press the button for input alternative mode";
                ImGui::Dummy(ctrlSize);

                ImVec2 pos = ImGui::GetItemRectMin();
                ImVec2 textSize = ImGui::CalcTextSize(btnDetectText);

                ImGui::GetWindowDrawList()->AddText(pos + (ctrlSize - textSize) * 0.5f, ImGui::GetColorU32(ImGuiCol_Text), btnDetectText);

                auto candidate = btnDetector.Update();
                if(candidate) {
                    ba = { candidate->jsnode, candidate->button };
                }
            }
        } else {
            ImGui::Dummy(size);
            const ImGuiStyle& style = ImGui::GetStyle();
            ImGui::PushFont(NULL, style.FontSizeBase * 2.0f);

            ImVec2 pos = ImGui::GetItemRectMin();
            ImVec2 textSize = ImGui::CalcTextSize(axisDetectText);

            ImGui::GetWindowDrawList()->AddText(pos + (size - textSize) * 0.5f, ImGui::GetColorU32(ImGuiCol_Text), axisDetectText);

            ImGui::PopFont();
            auto candidate = hatDetector.Update();
            if(candidate) {
                ha = { candidate->jsnode, candidate->hat, false };
            }
        }
    };


    struct WizardTab
    {
        const char* name;
        std::function<void(const ImVec2 &)> configure;
    };

    const WizardTab tabs[] =  {
        {
            "Pitch", [&](const ImVec2 &sz) { configureAxis(sz, "Pitch configuration", "Move your pitch control", wcfg.pitch, CONFIGURE_PITCH); }
        },
        {
            "Bank", [&](const ImVec2 &sz) { configureAxis(sz, "Bank configuration", "Move your bank control", wcfg.bank, CONFIGURE_BANK); }
        },
        {
            "Yaw", [&](const ImVec2 &sz) { configureAxis(sz, "Yaw configuration", "Move your yaw control", wcfg.yaw, CONFIGURE_YAW); }
        },
        {
            "Engine", [&](const ImVec2 &sz) { configureAxis(sz, "Engine throttle", "Move your thrust control", wcfg.thrusters, CONFIGURE_ENGINE); }
        },
        {
            "Camera", [&](const ImVec2 &sz) { configureCamera(sz, "Camera configuration", "Touch the hat/dpad that controls the camera", wcfg.camera, wcfg.modkey); }
        },
        {
            "Actions", [&](const ImVec2 &) { DrawWizardActions(); }
        }
    };

    static int selectedTab = 0;
    const int previousTab = selectedTab;
    static bool selectFromButton = false;

    if(ImGui::BeginTabBar("WizardTabs")) {
        for(int i = 0; i < IM_ARRAYSIZE(tabs); ++i) {
            // Programatically select the tab when changed via the Prev/Next buttons
            const ImGuiTabItemFlags flags = (selectedTab == i && selectFromButton) ? ImGuiTabItemFlags_SetSelected : ImGuiTabItemFlags_None;

            if(ImGui::BeginTabItem(tabs[i].name, nullptr, flags)) {
                if(!selectFromButton)
                    selectedTab = i;
                tabs[i].configure(ImVec2(600,300));
                ImGui::EndTabItem();
            }
        }

        ImGui::EndTabBar();
    }

    if(selectedTab != previousTab) {
        axisDetector.Reset(nodes);
        hatDetector.Reset(nodes);
        btnDetector.Reset(nodes);
    }

    // Prev/Next buttons centerd at the bottom of the window
    const float buttonHeight = ImGui::GetFrameHeight();
    const float bottomMargin = ImGui::GetStyle().WindowPadding.y;
    float bottomY = ImGui::GetWindowHeight() - bottomMargin - buttonHeight;

    ImGui::SetCursorPosY(bottomY);


    const char *prev  = "Previous";
    const char *next  = "Next";
    const char *apply = "Apply";

    float prevWidth  = ImGui::CalcTextSize(prev).x  + ImGui::GetStyle().FramePadding.x * 2;
    float nextWidth  = ImGui::CalcTextSize(next).x  + ImGui::GetStyle().FramePadding.x * 2;
    float applyWidth = ImGui::CalcTextSize(apply).x + ImGui::GetStyle().FramePadding.x * 2;

    float btnWidth = std::max(prevWidth, std::max(nextWidth, applyWidth)) * 2.0f;
    ImVec2 btnSize(btnWidth, ImGui::GetFrameHeight());

    float totalWidth = ImGui::GetStyle().ItemSpacing.x + btnWidth * 2.0;
    float startX = (ImGui::GetWindowWidth() - totalWidth) * 0.5f;

    ImGui::SetCursorPosX(startX);

    selectFromButton = false;
    ImGui::BeginDisabled(selectedTab == 0);
    if(ImGui::Button(prev, btnSize)) {
        selectFromButton = true;
        selectedTab--;
        axisDetector.Reset(nodes);
        hatDetector.Reset(nodes);
        btnDetector.Reset(nodes);
    }
    ImGui::EndDisabled();

    ImGui::SameLine();

    if(selectedTab != IM_ARRAYSIZE(tabs) - 1) {
        if(ImGui::Button(next, btnSize)) {
            selectFromButton = true;
            selectedTab++;
            axisDetector.Reset(nodes);
            hatDetector.Reset(nodes);
            btnDetector.Reset(nodes);
        }
    } else {
        if(ImGui::Button(apply, btnSize)) {
            ImGui::OpenPopup("Apply configuration?");
        }
    }

    bool applied = false;

    if(ImGui::BeginPopupModal("Apply configuration?", nullptr,
                               ImGuiWindowFlags_AlwaysAutoResize)) {
        ImGui::TextUnformatted("Applying this configuration will replace your current controller graph.");
        ImGui::TextUnformatted("Do you want to continue?");

        ImGui::Separator();

        if(ImGui::Button("Apply")) {
            CreateGraphFromWizard();
            Save("graph.json");
            applied = true;
            ImGui::CloseCurrentPopup();
        }

        ImGui::SameLine();

        if(ImGui::Button("Cancel")) {
            ImGui::CloseCurrentPopup();
        }

        ImGui::EndPopup();
    }

    return applied;
}

void ControllerGraph::CreateGraphFromWizard()
{
    // Start with a fresh node editor
    ed::DestroyEditor(m_Context);
    ed::Config config;
    config.SettingsFile = NULL;
    m_Context = ed::CreateEditor(&config);
    ed::SetCurrentEditor(m_Context);

    // Remove Nodes that are neither NodeJoysticks or unique nodes
    nodes.erase(
        std::remove_if(nodes.begin(), nodes.end(),
            [this](const std::unique_ptr<Node>& node) {
                if(dynamic_cast<NodeJoystick*>(node.get()))
                    return false;

                auto it = nodeFactory.types.find(node->GetTypeName());
                return it == nodeFactory.types.end() || !it->second.isAction;
            }),
        nodes.end()
    );

    // Reset position of remaining nodes
    for(auto &node: nodes) {
        node->placed = false;
    }

    // Recreate links
    links.clear();

    Node *n = GetActionNode(NodeTraits<NodeLegacyControls>::TypeName);
    assert(n);
    NodeLegacyControls *legacy = dynamic_cast<NodeLegacyControls *>(n);
    assert(legacy);
    legacy->enabled = true;

    auto linkJoyPin = [this, legacy](std::optional<AxisAssignment> &aa, const char *inputPin) {
        if(aa) {
            NodeJoystick *jsnode = aa->jsnode;
            int axis = aa->axis;
            Pin *output = jsnode->PinFromAxis(axis);
            assert(output);
            output->context.deadzone   = aa->deadzone;
            output->context.saturation = aa->saturation;
            output->context.rescale    = aa->rescale;
            output->context.flip       = aa->invert;

            Pin *input = legacy->GetInputPinFromName(inputPin);
            assert(input);
            links.push_back({ ed::LinkId(linkidgen++), input->id, output->id });
        }
    };

    auto linkCameraPin = [this, legacy](std::optional<HatAssignment> &ha, const char *inputPin) {
        if(ha) {
            NodeJoystick *jsnode = ha->jsnode;
            int hat = ha->hat;
            Pin *output = jsnode->PinFromHat(hat);
            assert(output);

            Pin *input = legacy->GetInputPinFromName(inputPin);
            assert(input);
            links.push_back({ ed::LinkId(linkidgen++), input->id, output->id });
        }
    };

    auto linkAltmodePin = [this, legacy](std::optional<ButtonAssignment> &ba, const char *inputPin) {
        if(ba) {
            NodeJoystick *jsnode = ba->jsnode;
            int btn = ba->button;
            Pin *output = jsnode->PinFromButton(btn);
            assert(output);

            Pin *input = legacy->GetInputPinFromName(inputPin);
            assert(input);
            links.push_back({ ed::LinkId(linkidgen++), input->id, output->id });
        }
    };

    linkJoyPin(wcfg.pitch,      "PitchVert");
    linkJoyPin(wcfg.bank,       "BankYaw");
    linkJoyPin(wcfg.yaw,        "YawLat");
    linkJoyPin(wcfg.thrusters,  "MainEngine");
    linkCameraPin(wcfg.camera,  "CamPanel");
    linkAltmodePin(wcfg.modkey, "ModKey");

    // Action groups

    // Create a decoder for the selection by modifiers
    Node *sel = nodeFactory.MakeNode<NodeModSelector>();
    sel->InitDefault(nodeidgen++);
    AddNode(std::unique_ptr<Node>(sel));

    // Link it to the modifier buttons
    if(wcfg.mod1.button) {
        NodeJoystick *jsnode = wcfg.mod1.button->jsnode;
        int btn = wcfg.mod1.button->button;
        Pin *output = jsnode->PinFromButton(btn);
        assert(output);

        Pin *input = sel->GetInputPinFromName("A");
        assert(input);
        links.push_back({ ed::LinkId(linkidgen++), input->id, output->id });
    }
    if(wcfg.mod2.button) {
        NodeJoystick *jsnode = wcfg.mod2.button->jsnode;
        int btn = wcfg.mod2.button->button;
        Pin *output = jsnode->PinFromButton(btn);
        assert(output);

        Pin *input = sel->GetInputPinFromName("B");
        assert(input);
        links.push_back({ ed::LinkId(linkidgen++), input->id, output->id });
    }

    // Create filter nodes for each modifier arrangement
    // Any bindings are linked directly from the controller to the action pin
    Node *mod1filter = nodeFactory.MakeNode<NodeFilter>();
    mod1filter->InitDefault(nodeidgen++);
    AddNode(std::unique_ptr<Node>(mod1filter));
    Node *mod2filter = nodeFactory.MakeNode<NodeFilter>();
    mod2filter->InitDefault(nodeidgen++);
    AddNode(std::unique_ptr<Node>(mod2filter));
    Node *mod12filter = nodeFactory.MakeNode<NodeFilter>();
    mod12filter->InitDefault(nodeidgen++);
    AddNode(std::unique_ptr<Node>(mod12filter));
    Node *nonefilter = nodeFactory.MakeNode<NodeFilter>();
    nonefilter->InitDefault(nodeidgen++);
    AddNode(std::unique_ptr<Node>(nonefilter));

    // Link decoder to the filters
    Pin *dst = nonefilter->GetInputPinFromName("enable");
    Pin *src = sel->GetOutputPinFromName("O1");
    links.push_back({ ed::LinkId(linkidgen++), dst->id, src->id });

    dst = mod1filter->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("O2");
    links.push_back({ ed::LinkId(linkidgen++), dst->id, src->id });

    dst = mod2filter->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("O3");
    links.push_back({ ed::LinkId(linkidgen++), dst->id, src->id });

    dst = mod12filter->GetInputPinFromName("enable");
    src = sel->GetOutputPinFromName("O4");
    links.push_back({ ed::LinkId(linkidgen++), dst->id, src->id });

//    auto GetFilteredPinSrc = [&](WizardConfig::ActionBinding &binding) -> Pin * {
    auto GetFilteredPinSrc = [&](int modifier, std::optional<ButtonAssignment> &button) -> Pin * {
        NodeFilter *filter = NULL;
//        switch(binding.modifier) {
        switch(modifier) {
            case 0: // None
                filter = dynamic_cast<NodeFilter *>(nonefilter);
                break;
            case 1: // mod1
                filter = dynamic_cast<NodeFilter *>(mod1filter);
                break;
            case 2: // mod2
                filter = dynamic_cast<NodeFilter *>(mod2filter);
                break;
            case 3: // mod1 + mod2
                filter = dynamic_cast<NodeFilter *>(mod12filter);
                break;
            default: // any
                assert(false);
                break;
        }
        Pin *in = filter->CreateNewInput(Pin::type::Button);
        UpdatePinMapping(filter);
        Pin *out = &filter->outputs.back();

//        if(binding.button) {
        if(button) {
//            NodeJoystick *jsnode = binding.button->jsnode;
//            int btn = binding.button->button;
            NodeJoystick *jsnode = button->jsnode;
            int btn = button->button;
            Pin *joyout = jsnode->PinFromButton(btn);

            links.push_back({ ed::LinkId(linkidgen++), in->id, joyout->id });
        }

        return out;
    };

    for(auto &action: wcfg.actions) {
        if(action.nodeType.empty() || action.pinName.empty()) continue;

        Pin *src = NULL;
        if(action.modifier != 4) {
            src = GetFilteredPinSrc(action.modifier, action.button);
        } else if(action.button) { // link actions with "Any" modifier directly from controller to action pin
            NodeJoystick *jsnode = action.button->jsnode;
            int btn = action.button->button;
            src = jsnode->PinFromButton(btn);
        }
        if(src) {
            Node *node = GetActionNode(action.nodeType);
            node->enabled = true;
            Pin *dst = node->GetInputPinFromName(action.pinName.c_str());
            links.push_back({ ed::LinkId(linkidgen++), dst->id, src->id });
        }
    }

    // Key bindings
    Node *node = nodeFactory.MakeNode<NodeKeyBinds>();
    node->InitDefault(nodeidgen++);
    AddNode(std::unique_ptr<Node>(node));
    NodeKeyBinds *kb = dynamic_cast<NodeKeyBinds *>(node);

    for(auto &keybind: wcfg.keybinds) {
        if(keybind.bind.key == 0) continue;

        Pin *src = NULL;
        if(keybind.modifier != 4) {
            src = GetFilteredPinSrc(keybind.modifier, keybind.button);
        } else if(keybind.button) { // link actions with "Any" modifier directly from controller to action pin
            NodeJoystick *jsnode = keybind.button->jsnode;
            int btn = keybind.button->button;
            src = jsnode->PinFromButton(btn);
        }
        if(src) {
            kb->enabled = true;
            Pin *dst = kb->CreateNewKeyBinding(keybind.bind);//node->GetInputPinFromName(action.pinName.c_str());
            links.push_back({ ed::LinkId(linkidgen++), dst->id, src->id });
        }
    }
    UpdatePinMapping(kb);

    dirty = true;
    TopologicalSort();
}
