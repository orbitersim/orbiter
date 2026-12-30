-- Copyright (c) Gondos
-- Licensed under the MIT License
--
-- Classic Mac OS 9 / Platinum-inspired ImGui theme.
-- we ignore the hudcolor here

function theme(hudcolor)
    local white       = rgb(1.00, 1.00, 1.00)
    local face        = rgb(0.82, 0.81, 0.86)
    local faceLight   = rgb(0.93, 0.92, 0.96)
    local faceDark    = rgb(0.69, 0.68, 0.75)
    local shadow      = rgb(0.43, 0.42, 0.50)
    local black       = rgb(0.07, 0.06, 0.10)
    local text        = rgb(0.10, 0.09, 0.14)
    local disabled    = rgb(0.47, 0.45, 0.54)

    local blue        = rgb(0.34, 0.31, 0.62)
    local blueLight   = rgb(0.53, 0.49, 0.78)
    local blueDark    = rgb(0.22, 0.19, 0.45)

    return {
        colors = {
            Text         = text,
            TextDisabled = disabled,
            TextLink     = blue,

            WindowBg = face,
            ChildBg  = face,
            PopupBg  = faceLight,

            Border       = shadow,
            BorderShadow = black,

            FrameBg        = white,
            FrameBgHovered = rgb(0.96, 0.97, 1.00),
            FrameBgActive  = rgb(0.90, 0.93, 0.99),

            Button        = faceLight,
            ButtonHovered = rgb(0.98, 0.98, 0.98),
            ButtonActive  = faceDark,

            Header        = rgb(0.76, 0.81, 0.89),
            HeaderHovered = rgb(0.64, 0.73, 0.87),
            HeaderActive  = blue,

            CheckMark        = blueDark,
            SliderGrab       = faceDark,
            SliderGrabActive = blue,

            ScrollbarBg          = faceDark,
            ScrollbarGrab        = faceLight,
            ScrollbarGrabHovered = white,
            ScrollbarGrabActive  = blue,

            Separator        = shadow,
            SeparatorHovered = blueLight,
            SeparatorActive  = blue,

            TitleBg          = rgb(0.72, 0.72, 0.72),
            TitleBgActive    = blue,
            TitleBgCollapsed = faceDark,

            ResizeGrip        = alpha(blue, 0.30),
            ResizeGripHovered = alpha(blue, 0.60),
            ResizeGripActive  = blue,

            Tab                       = faceDark,
            TabHovered                = rgb(0.96, 0.96, 0.96),
            TabSelected               = faceLight,
            TabSelectedOverline       = blue,
            TabDimmed                 = faceDark,
            TabDimmedSelected         = face,
            TabDimmedSelectedOverline = blue,

            DockingPreview = alpha(blue, 0.35),
            DockingEmptyBg = faceDark,
            PlotLines          = blueDark,
            PlotLinesHovered   = blue,
            PlotHistogram      = blue,
            PlotHistogramHovered = blueLight,

            TableHeaderBg     = faceDark,
            TableBorderStrong = shadow,
            TableBorderLight  = faceDark,
            TableRowBg        = face,
            TableRowBgAlt     = rgb(0.90, 0.90, 0.90),

            TextSelectedBg       = alpha(blue, 0.30),
            TreeLines            = shadow,
            DragDropTarget       = blue,
            DragDropTargetBg     = alpha(blue, 0.20),
            UnsavedMarker        = blueDark,
            NavCursor            = blue,
            NavWindowingHighlight = blue,
            NavWindowingDimBg    = alpha(black, 0.35),
            ModalWindowDimBg     = alpha(black, 0.35),
        },

        style = {
            FrameRounding  = 2,
            GrabRounding   = 2,
            WindowRounding = 3,

            FrameBorderSize  = 1.0,
            ChildBorderSize  = 1.0,
            WindowBorderSize = 1.0,

            ScrollbarSize      = 16,
            ScrollbarRounding  = 2,
            ScrollbarPadding   = 2,

            TabRounding     = 2,
            TabBorderSize   = 1.0,
            TabBarBorderSize = 1.0,

            WindowPadding    = { 8, 8 },
            FramePadding     = { 6, 3 },
            ItemSpacing      = { 6, 4 },
            ItemInnerSpacing = { 4, 4 },
            CellPadding      = { 4, 3 },

            WindowMenuButtonPosition = "Right"
        }
    }
end
