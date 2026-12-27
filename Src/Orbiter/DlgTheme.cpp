#include "DlgTheme.h"
#include "OrbiterAPI.h"
#include <filesystem>
namespace fs = std::filesystem;

extern "C" {
#include <lua.h>
#include <lauxlib.h>
#include <lualib.h>
}

static const char *callback = "theme";
static const char *themesPath = "Themes";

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

static void ReadTheme()
{
    ReadColors();
    ReadStyle();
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
                    ReadTheme();
                }
            }
        }
    }

    if(!ok) {
        oapiAddNotification(OAPINOTIF_ERROR, "Theme error", lua_tostring(L, -1));
    }
}
