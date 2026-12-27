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
