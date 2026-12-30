#include "DlgTheme.h"
#include "ImGuiEx/Tools.h"
#include "OrbiterAPI.h"
#include <filesystem>
#include <algorithm>
namespace fs = std::filesystem;

extern "C" {
#include <lua.h>
#include <lauxlib.h>
#include <lualib.h>
}

static const char *callback = "theme";
static const char *themesPath = "Themes";

const char *skinNames[(int)ImGuiEx::CustomType::Count] = {
    "button",
    "separatortext"
};

static lua_State *L = NULL;
static std::string currentTheme;
static ImVec4 currentColor{0.0f, 1.0f, 0.0f, 1.0f}; // Default to green
static std::vector<ThemeDesc> themeList;

void InitTheme() {
    L = luaL_newstate();
    bool ok = luaL_dofile(L, "Themes/helpers.lua") == 0;
    luaL_openlibs (L);
    if(!ok) {
        oapiAddNotification(OAPINOTIF_ERROR, "Theme error", lua_tostring(L, -1));
        return;
    }

    themeList.clear();
    for (auto& entry : fs::directory_iterator(themesPath)) {
        if (entry.is_directory()) {
            if(fs::is_regular_file(entry/"theme.lua")) {
                themeList.emplace_back(ThemeDesc{entry.path().stem().string(), ""});
            }
        }
    }
}

void ExitTheme()
{
    if(L) lua_close (L);
}

const std::vector<ThemeDesc> &GetThemeList()
{
    return themeList;
}

static bool ToColor(lua_State *L, ImVec4 &out)
{
    if(!lua_istable(L, -1))
        return false;
    float c[4] = { 0, 0, 0, 1 };
    for(int i = 0; i < 4; ++i) {
        lua_rawgeti(L, -1, i + 1);
        if(lua_isnumber(L, -1))
            c[i] = (float)lua_tonumber(L, -1);
        lua_pop(L, 1);
    }
    out = ImVec4(c[0], c[1], c[2], c[3]);
    return true;
}

static void Color(lua_State *L, const char *key, ImVec4 &out)
{
    lua_getfield(L, -1, key);
    ToColor(L, out);
    lua_pop(L, 1);
}

static bool ReadColors()
{
    ImGuiStyle &style = ImGui::GetStyle();
    ImVec4 *colors = style.Colors;

    if(!lua_istable(L, -1)) {
        lua_pushfstring(L, "The theme must return a table");
        return false;
    }

    lua_getfield(L, -1, "colors");
    if(lua_istable(L, -1)) {
        for(int i = 0; i < ImGuiCol_COUNT; ++i) {
            Color(L, ImGui::GetStyleColorName(i), colors[i]);
        }
    } else {
        lua_pushfstring(L, "The theme must return a table with a 'colors' subtable");
        return false;
    }
    lua_pop(L, 1);
    return true;
}


struct FloatStyleProperty {
    const char *name;
    float ImGuiStyle::* member;
};

struct Vec2StyleProperty {
    const char *name;
    ImVec2 ImGuiStyle::* member;
};

static const FloatStyleProperty floatStyleProperties[] = {
    { "FrameRounding",     &ImGuiStyle::FrameRounding },
    { "GrabRounding",      &ImGuiStyle::GrabRounding },
    { "WindowRounding",    &ImGuiStyle::WindowRounding },

    { "FrameBorderSize",   &ImGuiStyle::FrameBorderSize },
    { "ChildBorderSize",   &ImGuiStyle::ChildBorderSize },
    { "WindowBorderSize",  &ImGuiStyle::WindowBorderSize },

    { "ScrollbarSize",     &ImGuiStyle::ScrollbarSize },
    { "ScrollbarRounding", &ImGuiStyle::ScrollbarRounding },
    { "ScrollbarPadding",  &ImGuiStyle::ScrollbarPadding },

    { "TabRounding",       &ImGuiStyle::TabRounding },
    { "TabBorderSize",     &ImGuiStyle::TabBorderSize },
    { "TabMinWidthBase",   &ImGuiStyle::TabMinWidthBase },
    { "TabMinWidthShrink", &ImGuiStyle::TabMinWidthShrink },
    { "TabBarBorderSize",  &ImGuiStyle::TabBarBorderSize },
    { "TabBarOverlineSize",&ImGuiStyle::TabBarOverlineSize },
};

static const Vec2StyleProperty vec2StyleProperties[] = {
    { "WindowPadding",     &ImGuiStyle::WindowPadding },
    { "FramePadding",      &ImGuiStyle::FramePadding },
    { "ItemSpacing",       &ImGuiStyle::ItemSpacing },
    { "ItemInnerSpacing",  &ImGuiStyle::ItemInnerSpacing },
    { "CellPadding",       &ImGuiStyle::CellPadding },
};

static void ReadFloatStyle(lua_State *L, ImGuiStyle &style, const FloatStyleProperty &property)
{
    style.*(property.member) = lua_tonumber(L, -1);
}

static void ReadVec2Style(lua_State *L, ImGuiStyle &style, const Vec2StyleProperty &property)
{
    float v[2];

    for(int i = 0; i < 2; ++i) {
        lua_rawgeti(L, -1, i + 1);
        v[i] = lua_tonumber(L, -1);
        lua_pop(L, 1);
    }

    style.*(property.member) = ImVec2(v[0], v[1]);
}

static void ReadStyleProperty(lua_State *L, ImGuiStyle &style, const char *name)
{
    if(!strcmp(name, "WindowMenuButtonPosition")) {
        if(lua_isstring(L, -1)) {
            const char *pos = lua_tostring(L, -1);
            if(!strcmp(pos, "Left")) style.WindowMenuButtonPosition = ImGuiDir_Left;
            else if(!strcmp(pos, "Right")) style.WindowMenuButtonPosition = ImGuiDir_Right;
        }
        return;
    }

    for(const auto &property: floatStyleProperties) {
        if(!strcmp(name, property.name)) {
            ReadFloatStyle(L, style, property);
            return;
        }
    }

    for(const auto &property: vec2StyleProperties) {
        if(!strcmp(name, property.name)) {
            ReadVec2Style(L, style, property);
            return;
        }
    }
}

static void ReadStyle()
{
    ImGuiStyle &style = ImGui::GetStyle();
    lua_getfield(L, -1, "style");
    if(lua_istable(L, -1)) {
        const int styleTable = lua_gettop(L);
        lua_pushnil(L);
        while(lua_next(L, styleTable) != 0) {
            const char* name = lua_tostring(L, -2);
            ReadStyleProperty(L, style, name);
            lua_pop(L, 1);
        }
    }
    lua_pop(L, 1);
}

/*
Read a Lua table and initialize a Layer vector

e.g.

layers = {
    {
        type = "outline",
        color = {r,g,b,a},
    },
    {
        type = "gradient",
        gradient = "vertical",
        color = {r,g,b,a},
        color2 = {r2,g2,b2,a2},
        inset = 1
    },
    {
        type = "brackets",
        color = {r,g,b,a},
        size = 3
    }
}


struct Layer {
    enum Type { Fill, Gradient, Outline, Bevel, Stripes, Edge, Brackets } type;
    enum GradientType { Vertical, Horizontal, Diagonal } gradientType;
    ImVec4 color, color2;
    float size;
    float inset;
    ImVec2 offset;
};
*/

// like lua_getfield but provides a default value
float luaL_getnumber(lua_State *L, int idx, const char *key, float def)
{
    lua_getfield(L, idx, key);
    float v = lua_isnumber(L, -1) ? lua_tonumber(L, -1) : def;
    lua_pop(L, 1);
    return v;
}

const char *luaL_tostring(lua_State *L, int idx, const char *def)
{
    const char *s = lua_tostring(L, idx);
    if(s) return s;
    return def;
}

void ReadLayers(lua_State *L, const char *state, std::vector<ImGuiEx::Layer> &out)
{
    lua_getfield(L, -1, state);
    const int count = lua_istable(L, -1) ? std::min((int)lua_objlen(L, -1), 32) : 0;
    for(int i = 1; i <= count; ++i) {
        lua_rawgeti(L, -1, i);
        if(lua_istable(L, -1)) {
            static const char *types[] = { "fill", "gradient", "outline", "bevel", "stripes", "edge", "brackets" };
            lua_getfield(L, -1, "type");
            const char *name = lua_type(L, -1) == LUA_TSTRING ? lua_tostring(L, -1) : "";
            int type = 0;
            while(type < 8 && strcmp(name, types[type]))
                ++type;
            lua_pop(L, 1);
            if(type == 8) {
                lua_pop(L, 1);
                oapiAddNotification(OAPINOTIF_ERROR, "Theme error", "Unknown layer type");
                continue;
            }

            lua_getfield(L, -1, "gradient");
            name = lua_type(L, -1) == LUA_TSTRING ? lua_tostring(L, -1) : "";
            int gradientType = 0;
            if(!strcmp(name, "vertical")) gradientType = 0;
            else if(!strcmp(name, "horizontal")) gradientType = 1;
            lua_pop(L, 1);

            ImGuiEx::Layer layer = { (ImGuiEx::Layer::Type)type, (ImGuiEx::Layer::GradientType)gradientType, ImVec4(), ImVec4(), 0.0f, 0.0f };
            lua_getfield(L, -1, "color");
            ToColor(L, layer.color);
            lua_pop(L, 1);
            lua_getfield(L, -1, "color2");
            ToColor(L, layer.color2);
            lua_pop(L, 1);
            layer.size = std::clamp(luaL_getnumber(L, -1, "size", type == ImGuiEx::Layer::Stripes ? 3.0f : 1.0f), 1.0f, 64.0f);
            layer.inset = luaL_getnumber(L, -1, "inset", 0.0f);
            lua_getfield(L, -1, "offset");
            if(lua_istable(L, -1)) {
                lua_rawgeti(L, -1, 1);
                lua_rawgeti(L, -2, 2);
                layer.offset = ImVec2(lua_tonumber(L, -2), lua_tonumber(L, -1));
                lua_pop(L, 2);
            }
            lua_pop(L, 1);

            out.push_back(layer);
        }
        lua_pop(L, 1);
    }
    lua_pop(L, 1);
}

static void ReadSkins()
{
    ImGuiStyle &style = ImGui::GetStyle();
    lua_getfield(L, -1, "skins");
    if(lua_istable(L, -1)) {
        for(int i = 0; i < (int)ImGuiEx::CustomType::Count; i++) {
            lua_getfield(L, -1, skinNames[i]);
            if(lua_istable(L, -1)) {
                /*
                * struct WidgetSkin {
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
                    ImVec2 textClickOffset;
                    bool hoverFading;
                    std::vector<Layer> normal;
                    std::vector<Layer> hover;
                    std::vector<Layer> active;
                };
                */
                ImGuiEx::WidgetSkin skin;
                skin.enabled = true;
                lua_getfield(L, -1, "shape");
                const char *shape = luaL_tostring(L, -1, "rect");
                // enum class Shape { Rect, Round, Slant, Cut };
                if(!strcmp(shape, "rect")) skin.shape = ImGuiEx::Shape::Rect;
                else if(!strcmp(shape, "round")) {
                    skin.shape = ImGuiEx::Shape::Round;
                    skin.radius = luaL_getnumber(L, -2, "radius", 0.0f);
                } else if(!strcmp(shape, "slant")) {
                    skin.shape = ImGuiEx::Shape::Slant;
                    skin.slant = luaL_getnumber(L, -2, "slant", 0.0f);
                } else if(!strcmp(shape, "cut")) {
                    skin.shape = ImGuiEx::Shape::Cut;
                    lua_getfield(L, -2, "cuts");
                    for(int i = 0; i < 4; ++i) {
                        lua_rawgeti(L, -1, i + 1);
                        if(lua_isnumber(L, -1))
                            skin.cuts[i] = lua_tonumber(L, -1);
                        else
                            skin.cuts[i] = 0.0f;
                        lua_pop(L, 1);
                    }
                    lua_pop(L, 1);
                } else {
                    lua_pop(L, 2);
                    oapiAddNotification(OAPINOTIF_ERROR, "Theme error", "Unknown shape");
                    continue;
//                    luaL_error(L, "unknown shape '%s'", shape);
                }
                lua_pop(L, 1);

                skin.textColor = style.Colors[ImGuiCol_Text];
                Color(L, "text", skin.textColor);
                skin.activeTextColor = skin.textColor;
                Color(L, "active_text", skin.activeTextColor);
                lua_getfield(L, -1, "offset");
                if(lua_istable(L, -1)) {
                    lua_rawgeti(L, -1, 1);
                    lua_rawgeti(L, -2, 2);
                    skin.textClickOffset = ImVec2(lua_tonumber(L, -2), lua_tonumber(L, -1));
                    lua_pop(L, 2);
                }
                lua_pop(L, 1);
                ReadLayers(L, "normal", skin.normal);
                ReadLayers(L, "hover", skin.hover);
                ReadLayers(L, "active", skin.active);

                ImGuiEx::SetCustomSkin((ImGuiEx::CustomType)i, skin);
            }
            lua_pop(L, 1);
        }
    }
}

static void ReadTheme()
{
    ReadColors();
    ReadStyle();
    ReadSkins();
}

void LoadTheme(const char *theme)
{
    currentTheme = theme;
    SetThemeColor(currentColor);
}

const char *GetCurrentTheme()
{
    return currentTheme.c_str();
}

void SetThemeColor(const ImVec4 &hudcolor)
{
    currentColor = hudcolor;
    char path[MAX_PATH];
    snprintf(path, sizeof(path), "Themes/%s/theme.lua", currentTheme.c_str());

    bool ok = luaL_loadfile(L, path) == 0;
    if(ok) {
        ok = lua_pcall(L, 0, 1, 0) == 0;

        if(ok) {
            lua_getfield (L, LUA_GLOBALSINDEX, callback);
            ok = lua_isfunction (L,-1) != 0;

            if(ok) {
                lua_createtable(L, 4, 0);
                const float c[4] = { hudcolor.x, hudcolor.y, hudcolor.z, hudcolor.w };
                for(int i = 0; i < 4; ++i) {
                    lua_pushnumber(L, c[i]);
                    lua_rawseti(L, -2, i + 1);
                }
                ok = lua_pcall(L, 1, 1, 0) == 0;

                if(ok) {
                    ImGuiEx::ClearCustomSkins();

                    ReadTheme();
                }
            }
        }
    }

    if(!ok) {
        oapiAddNotification(OAPINOTIF_ERROR, "Theme error", lua_tostring(L, -1));
    }
}
