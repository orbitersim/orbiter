-- Copyright (c) Gondos
-- Licensed under the MIT License

--[[
    Colors from ImGui 1.92 that can be configured :

    Text,
    TextDisabled,
    WindowBg,              // Background of normal windows
    ChildBg,               // Background of child windows
    PopupBg,               // Background of popups, menus, tooltips windows
    Border,
    BorderShadow,
    FrameBg,               // Background of checkbox, radio button, plot, slider, text input
    FrameBgHovered,
    FrameBgActive,
    TitleBg,               // Title bar
    TitleBgActive,         // Title bar when focused
    TitleBgCollapsed,      // Title bar when collapsed
    MenuBarBg,
    ScrollbarBg,
    ScrollbarGrab,
    ScrollbarGrabHovered,
    ScrollbarGrabActive,
    CheckMark,             // Checkbox tick and RadioButton circle
    SliderGrab,
    SliderGrabActive,
    Button,
    ButtonHovered,
    ButtonActive,
    Header,                // Header* colors are used for CollapsingHeader, TreeNode, Selectable, MenuItem
    HeaderHovered,
    HeaderActive,
    Separator,
    SeparatorHovered,
    SeparatorActive,
    ResizeGrip,            // Resize grip in lower-right and lower-left corners of windows.
    ResizeGripHovered,
    ResizeGripActive,
    InputTextCursor,       // InputText cursor/caret
    TabHovered,            // Tab background, when hovered
    Tab,                   // Tab background, when tab-bar is focused & tab is unselected
    TabSelected,           // Tab background, when tab-bar is focused & tab is selected
    TabSelectedOverline,   // Tab horizontal overline, when tab-bar is focused & tab is selected
    TabDimmed,             // Tab background, when tab-bar is unfocused & tab is unselected
    TabDimmedSelected,     // Tab background, when tab-bar is unfocused & tab is selected
    TabDimmedSelectedOverline,//..horizontal overline, when tab-bar is unfocused & tab is selected
    DockingPreview,        // Preview overlay color when about to docking something
    DockingEmptyBg,        // Background color for empty node (e.g. CentralNode with no window docked into it)
    PlotLines,
    PlotLinesHovered,
    PlotHistogram,
    PlotHistogramHovered,
    TableHeaderBg,         // Table header background
    TableBorderStrong,     // Table outer and header borders (prefer using Alpha=1.0 here)
    TableBorderLight,      // Table inner borders (prefer using Alpha=1.0 here)
    TableRowBg,            // Table row background (even rows)
    TableRowBgAlt,         // Table row background (odd rows)
    TextLink,              // Hyperlink color
    TextSelectedBg,        // Selected text inside an InputText
    TreeLines,             // Tree node hierarchy outlines when using ImGuiTreeNodeFlags_DrawLines
    DragDropTarget,        // Rectangle border highlighting a drop target
    DragDropTargetBg,      // Rectangle background highlighting a drop target
    UnsavedMarker,         // Unsaved Document marker (in window title and tabs)
    NavCursor,             // Color of keyboard/gamepad navigation cursor/rectangle, when visible
    NavWindowingHighlight, // Highlight window when using Ctrl+Tab
    NavWindowingDimBg,     // Darken/colorize entire screen behind the Ctrl+Tab window list, when active
    ModalWindowDimBg,      // Darken/colorize entire screen behind a modal window, when one is active

    Windows styles (numbers):

    FrameRounding,
    GrabRounding,
    WindowRounding,

    FrameBorderSize,
    ChildBorderSize,
    WindowBorderSize,

    ScrollbarSize,
    ScrollbarRounding,
    ScrollbarPadding,

    TabRounding,
    TabBorderSize,
    TabMinWidthBase,
    TabMinWidthShrink,
    TabBarBorderSize,
    TabBarOverlineSize,

    Windows styles (vec2 as {x,y}):

    WindowPadding,
    FramePadding,
    ItemSpacing,
    ItemInnerSpacing,
    CellPadding

]]

function theme(hudcolor)

    local bgDark = rgb(0.02, 0.03, 0.05)
    local bgMed  = rgb(0.07, 0.08, 0.12)

    local glowSoft   = alpha(hudcolor, 0.20)
    local glowMedium = alpha(hudcolor, 0.35)
    local glowStrong = mul(hudcolor, 1.2)

    local title       = mul(hudcolor, 0.20)
    local titleActive = mul(hudcolor, 0.35)

    local black = rgb(0,0,0)
    local white = rgb(1,1,1)
    local gray1 = rgb(0.5,0.5,0.5)
    local gray2 = rgb(0.75,0.75,0.75)

    return {
        colors = {

            Text         = rgb(1, 1, 1),
            TextDisabled = rgb(0.4, 0.4, 0.44),

            WindowBg = bgDark,
            ChildBg  = bgDark,
            PopupBg  = bgMed,

            Border       = glowMedium,
            BorderShadow = rgb(0, 0, 0, 0),

            FrameBg        = bgMed,
            FrameBgHovered = glowSoft,
            FrameBgActive  = glowMedium,

            Button        = glowSoft,
            ButtonHovered = glowMedium,
            ButtonActive  = glowStrong,

            Header        = glowSoft,
            HeaderHovered = glowMedium,
            HeaderActive  = glowStrong,

            CheckMark        = glowStrong,
            SliderGrab       = glowMedium,
            SliderGrabActive = glowStrong,

            ScrollbarBg          = bgDark,
            ScrollbarGrab        = glowSoft,
            ScrollbarGrabHovered = glowMedium,
            ScrollbarGrabActive  = glowStrong,

            Separator        = glowMedium,
            SeparatorHovered = glowStrong,
            SeparatorActive  = glowStrong,

            TitleBg          = title,
            TitleBgActive    = titleActive,
            TitleBgCollapsed = bgDark,

            ResizeGrip        = glowSoft,
            ResizeGripHovered = glowMedium,
            ResizeGripActive  = glowStrong,

            Tab                       = glowSoft,
            TabHovered                = glowMedium,
            TabSelected               = glowMedium,
            TabSelectedOverline       = glowStrong,
            TabDimmed                 = alpha(glowSoft, 0.5),
            TabDimmedSelected         = glowMedium,
            TabDimmedSelectedOverline = glowStrong,
        },

        style = {
            FrameRounding  = 6,
            GrabRounding   = 4,
            WindowRounding = 4,

            FrameBorderSize  = 1.0,
            ChildBorderSize  = 1.0,
            WindowBorderSize = 1.0,
			
			FramePadding = {2,2},

            WindowMenuButtonPosition = "Right"
        },

        --[[
void ImGui::RenderFrame(ImVec2 p_min, ImVec2 p_max, ImU32 fill_col, bool borders, float rounding)
{
    ImGuiContext& g = *GImGui;
    ImGuiWindow* window = g.CurrentWindow;
    window->DrawList->AddRectFilled(p_min, p_max, fill_col, rounding);
    const float border_size = g.Style.FrameBorderSize;
    if (borders && border_size > 0.0f)
    {
        window->DrawList->AddRect(p_min + ImVec2(1, 1), p_max + ImVec2(1, 1), GetColorU32(ImGuiCol_BorderShadow), rounding, 0, border_size);
        window->DrawList->AddRect(p_min, p_max, GetColorU32(ImGuiCol_Border), rounding, 0, border_size);
    }
}

        ]]

        skins = {
            button = {
                shape = "rect",
				slant = 8,
				radius = 6,
				cuts = {15,15,0,0},
                normal = { 
                    fill(glowSoft),
					bevel(glowMedium, black, 1),
--                    offset(outline(black), {1,1}),
                    outline(glowMedium)
                },
                hover = {
                    fill(glowMedium, 1),
--                    offset(outline(black), {1,1}),
--                    outline(glowMedium)
					brackets(glowStrong, 5)
                },
                active = {
                    fill(glowStrong),
                    outline(glowMedium)
                }
            },
			separatortext = {
                shape = "rect",
				radius = 6,
				normal = {
					--fill(glowSoft),
                    --gradientv(rgb(0,0,0), glowSoft),
                    gradienth(glowMedium, rgb(0,0,0)),
					edge(glowStrong, 3),
					stripes(glowSoft, 3),
					--brackets(glowStrong, 5)
				}
			}
        }
    }
end
