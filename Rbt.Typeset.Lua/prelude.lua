-- Rbt.Typeset Lua builders.
--
-- Builders only construct plain tables ({ type = "p", ... }); nothing is laid out
-- until the host converts the returned tree. Keeping the tree as data means a
-- script can inspect, transform, or dump it before rendering.
--
-- Children live in the array part of a node. Nested arrays without a `type`
-- are flattened, so `p{ map(xs, f) }` and returning a list from a helper both work.

local T = {}

-- Units: plain numbers are points.
T.pt = 1
T.inch = 72
T.mm = 72 / 25.4
T.cm = 720 / 25.4

local function node(kind, arg)
  local n = {}
  if type(arg) == "table" and arg.type == nil then
    for k, v in pairs(arg) do n[k] = v end
  elseif arg ~= nil then
    n[1] = arg
  end
  n.type = kind
  return n
end

for _, kind in ipairs({ "doc", "p", "h1", "h2", "h3", "span", "box", "place", "hr" }) do
  T[kind] = function(arg) return node(kind, arg) end
end

function T.b(arg) local n = node("span", arg); n.bold = true; return n end
function T.i(arg) local n = node("span", arg); n.italic = true; return n end
function T.bi(arg) local n = node("span", arg); n.bold = true; n.italic = true; return n end
function T.u(arg) local n = node("span", arg); n.underline = true; return n end
function T.space(amount) return { type = "space", amount = amount } end
function T.pagebreak() return { type = "pagebreak" } end

return T
