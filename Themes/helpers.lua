-- Copyright (c) Gondos
-- Licensed under the MIT License
-- Theme helpers
local function clamp(v)
    return math.max(0, math.min(v, 1))
end

function RGB(r, g, b, a)
    return { r / 255, g / 255, b / 255, (a or 255) / 255 }
end

function rgb(r, g, b, a)
    return { r, g, b, (a or 1) }
end

function alpha(c, a)
    return { c[1], c[2], c[3], a }
end

function mul(c, v)
    return { clamp(c[1] * v), clamp(c[2] * v), clamp(c[3] * v), c[4] }
end

function fill(c, inset)
    return { 
        type = "fill",
        color = c,
        inset = inset or 0
    }
end

function gradienth(c1, c2, inset)
    return { 
        type = "gradient",
        gradienttype = "horizontal",
        color = c1,
        color2 = c2,
        inset = inset or 0
    }
end

function gradientv(c1, c2, inset)
    return { 
        type = "gradient",
        gradienttype = "vertical",
        color = c1,
        color2 = c2,
        inset = inset or 0
    }
end

function outline(c, sz, inset)
    return {
        type = "outline",
        color = c,
        size = size or 1,
        inset = inset or 0
    }
end

function bevel(tl, br, sz, inset)
    return {
        type = "bevel",
        color = tl,
        color2 = br,
        size = sz or 1,
        inset = inset or 0
    }
end

function stripes(c, sz, inset)
    return {
        type = "stripes",
        color = c,
        size = sz,
        inset = inset or 0
    }
end

function edge(c, sz, inset)
    return {
        type = "edge",
        color = c,
        size = sz or 2,
        inset = inset or 0
    }
end

function brackets(c, sz, inset)
    return {
        type = "brackets",
        color = c,
        size = sz or 2,
        inset = inset or 0
    }
end

function offset(layer, ofs)
--    local copy = { table.unpack(layer) }
--    copy.offset = ofs
--    return copy
    layer.offset = ofs
    return layer
end
