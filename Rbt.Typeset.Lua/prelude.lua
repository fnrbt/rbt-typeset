-- Rbt.Typeset Lua builders.
--
-- Builders only construct plain tables ({ type = "p", ... }); nothing is laid out
-- until the host converts the returned tree. Keeping the tree as data means a
-- script can inspect, transform, or dump it before rendering.
--
-- Children live in the array part of a node. Nested arrays without a `type`
-- are flattened, so `p{ map(xs, f) }` and returning a list from a helper both work.
--
-- Nodes (attributes; lengths are points or "1in"/"3mm"; colors "#rrggbb"):
--   doc{title=, author=, page={size=, width=, height=, margin=}, font=, size=, leading=,
--       color=, align=, space_after=, bold=, italic=, hyphenate=}
--   p, h1, h2, h3 {space_before=, indent=, keep_with_next=, bg=, + text keys}
--   span{bold=, italic=, underline=, strike=, bg=, font=, size=, color=}; b, i, bi, u
--   box{border=, bg=, pad=}  place{x=, y=, w=, h=, border=, bg=, pad=, valign=}
--   hr{thickness=}  space(n)  pagebreak()
--   table{columns={w | "30%" | "*" | {width=, align=}}, pad=, border=, border_top/right/bottom/left=,
--         valign=, space_before=, + text keys}
--     row{header=true (repeats on each page), bg=, pad=, valign=, keep=, min_height=, border*=, + text keys}
--     cell{span=, rowspan=, bg=, pad=, valign=, border*=, + text keys}; a string or span in a row is a cell.
--     Settings resolve cell, then row, then table; align: cell, row, column, table.
--   image{src= | data=base64, w=, h=, align=}: a block, or inline inside p/span/cell.
--   drawing{w=, h=, ...} with rect{x,y,w,h}, line{points={x1,y1,...}}, polygon{points=},
--     circle{x,y,r | rx,ry}, label{x, y (baseline), anchor="start"|"middle"|"end", "text"};
--     fill=, stroke=, stroke_width=, dash= ; y runs down from the drawing's top-left.
--   header{...} / footer{...} {pages="all"|"first"|"even", distance=}: running content;
--     at the start of doc they apply from page 1, later ones from that point on.
--   page_number(), page_count(): inline page fields ("Page ", page_number(), " of ", page_count()).
--   ul{indent=, gap=, bullet=} / ol{start=} with li{...} items (any blocks).
-- Text keys: font, size, color, leading, align, space_after, bold, italic.
-- Helpers: fmt(n, opts) formats numbers; chart{...} builds a bar chart drawing.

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

for _, kind in ipairs({
  "doc", "p", "h1", "h2", "h3", "span", "box", "place", "hr",
  -- tables: table{columns=..., row{header=true, "A", cell{span=2, "B"}}, ...}
  "table", "row", "cell",
  -- image{src=name_or_ref, w=, h=} or image{data=base64}; block or inline
  "image",
  -- drawing{w=, h=, rect{...}, line{points={...}}, ...}; y runs down from the top-left
  "drawing", "rect", "line", "polygon", "circle", "label",
  -- running content: header{...}/footer{...}, pages = "all" | "first" | "even"
  "header", "footer",
  "ul", "ol", "li",
}) do
  T[kind] = function(arg) return node(kind, arg) end
end

function T.b(arg) local n = node("span", arg); n.bold = true; return n end
function T.i(arg) local n = node("span", arg); n.italic = true; return n end
function T.bi(arg) local n = node("span", arg); n.bold = true; n.italic = true; return n end
function T.u(arg) local n = node("span", arg); n.underline = true; return n end
function T.space(amount) return { type = "space", amount = amount } end
function T.pagebreak() return { type = "pagebreak" } end
function T.page_number() return { type = "pagenumber" } end
function T.page_count() return { type = "pagecount" } end

-- ── number formatting ─────────────────────────────────────────────────────
--
-- fmt(n, {decimals=0, sep=",", prefix="", suffix="", negative="minus"|"parens",
--         plus=false, compact=false, unit=nil|"k"|"M"})
--   fmt(-22304, {negative="parens"})       -> "(22,304)"
--   fmt(0.9234 * 100, {suffix="%"})        -> "92%"
--   fmt(2481, {plus=true})                 -> "+2,481"
--   fmt(-9165, {compact=true})             -> "-9.2k"   (k, M; one decimal below 10)
--   fmt(267, {unit="k", decimals=1})       -> "0.3k"    (always in thousands)
function T.fmt(n, o)
  o = o or {}
  if type(n) ~= "number" then return tostring(n) end
  local suffix = o.suffix or ""
  local decimals = o.decimals or 0
  local value = n
  if o.unit == "k" or o.unit == "M" then
    value = n / (o.unit == "k" and 1e3 or 1e6)
    suffix = o.unit .. suffix
  elseif o.compact then
    local a = math.abs(n)
    if a >= 1e6 then value = n / 1e6; suffix = "M" .. suffix
    elseif a >= 1e3 then value = n / 1e3; suffix = "k" .. suffix end
    if o.decimals == nil then
      if value ~= n and math.abs(value) < 10 and math.abs(value) ~= math.floor(math.abs(value)) then decimals = 1 else decimals = 0 end
    end
  end
  -- Settle binary noise from sums (211549.4999... is 211549.50) before rounding half up.
  local scale = 10 ^ (decimals + 2)
  local settled = math.floor(math.abs(value) * scale + 0.5) / scale
  local s = string.format("%." .. decimals .. "f", math.floor(settled * 10 ^ decimals + 0.5) / 10 ^ decimals)
  local negative = value < 0 and tonumber(s) ~= 0
  local int, frac = s:match("^(%d+)(.*)$")
  local sep = o.sep
  if sep == nil then sep = "," end
  if sep ~= "" and #int > 3 then
    local out = int:sub(1, (#int - 1) % 3 + 1)
    for i = (#int - 1) % 3 + 2, #int, 3 do out = out .. sep .. int:sub(i, i + 2) end
    int = out
  end
  local body = (o.prefix or "") .. int .. frac .. suffix
  if negative then
    if o.negative == "parens" then return "(" .. body .. ")" end
    return "-" .. body
  end
  if o.plus and tonumber(s) ~= 0 then return "+" .. body end
  return body
end

-- ── charts ────────────────────────────────────────────────────────────────
--
-- chart{ w=, h=, categories={...}, series={ {name=, values={...}, color=,
--        negative_color=}, ... }, y={min=, max=, step=, pad=, format={fmt opts}},
--        value_labels=false|true|{fmt opts}, legend=true, note="", size=7 }
-- Grouped vertical bars; negative values hang below a zero line. Returns a
-- drawing node built from rect/line/label primitives, so the stored document
-- holds plain geometry.
local palette = { "#4d8c1f", "#2b6cb0", "#d69e2e", "#805ad5", "#c53030", "#319795" }

local function nice_step(span, target)
  local raw = span / target
  local mag = 10 ^ math.floor(math.log(raw) / math.log(10))
  for _, m in ipairs({ 1, 2, 2.5, 5, 10 }) do
    if raw <= m * mag then return m * mag end
  end
  return 10 * mag
end

-- TODO: Lua cannot measure text, so legend and axis spacing estimate 0.55em per byte.
-- Measure instead if labels get a layout-time width (e.g. a legend node in the engine).
local function text_width(s, size) return #s * size * 0.55 end

function T.chart(c)
  local kind = c.type or "bar"
  if kind ~= "bar" then error("chart type must be \"bar\"", 2) end
  local w, h = c.w or error("chart requires w", 2), c.h or error("chart requires h", 2)
  local cats = c.categories or error("chart requires categories", 2)
  local series = c.series or error("chart requires series", 2)
  local size = c.size or 7
  local ink, grid, axis = c.text_color or "#4b5563", c.grid_color or "#e5e7eb", c.axis_color or "#9ca3af"
  local y = c.y or {}
  local yfmt = y.format or { compact = true }

  local lo, hi = 0, 0
  for _, s in ipairs(series) do
    for i = 1, #cats do
      local v = s.values[i]
      if v then lo = math.min(lo, v); hi = math.max(hi, v) end
    end
  end
  if y.min then lo = y.min end
  if y.max then hi = y.max end
  if hi == lo then hi = lo + 1 end
  local step = y.step or nice_step(hi - lo, 6)
  if not y.min then lo = math.floor(lo / step) * step end
  if not y.max then hi = math.ceil(hi / step) * step end

  local value_opts = c.value_labels
  if value_opts == true then value_opts = { compact = true } end
  local legend = c.legend ~= false and (#series > 1 or c.note)

  local widest = 0
  for v = lo, hi + step / 2, step do widest = math.max(widest, text_width(T.fmt(v, yfmt), size)) end
  local left = widest + 8
  local top = value_opts and size * 1.8 or size * 0.8
  local bottom = size * 2.4 + (legend and size * 3 or 0)
  local px0, px1, py0, py1 = left, w - 4, top, h - bottom
  -- y.pad widens the plotted range beyond the gridlines (a fraction of it), leaving room for value labels.
  local pad = (y.pad or 0) * (hi - lo)
  local plo, phi = lo - pad, hi + pad
  local function ypos(v) return py0 + (phi - v) / (phi - plo) * (py1 - py0) end

  local out = { w = w, h = h, space_after = c.space_after }
  local function add(n) out[#out + 1] = n end

  for v = lo, hi + step / 2, step do
    local yy = ypos(v)
    add(T.line{ points = { px0, yy, px1, yy }, stroke = grid, stroke_width = 0.5 })
    add(T.label{ x = px0 - 4, y = yy + size * 0.35, anchor = "end", size = size * 0.85, color = ink, T.fmt(v, yfmt) })
  end

  local band = (px1 - px0) / #cats
  local group = band * (c.group_width or 0.7)
  local bar = group / #series
  local zero = ypos(math.max(lo, math.min(0, hi)))
  for i, cat in ipairs(cats) do
    local gx = px0 + band * (i - 1) + (band - group) / 2
    for j, s in ipairs(series) do
      local v = s.values[i]
      if v then
        local color = s.color or palette[(j - 1) % #palette + 1]
        if v < 0 and s.negative_color then color = s.negative_color end
        local yv = ypos(v)
        local x = gx + bar * (j - 1)
        local inset = #series > 1 and bar * 0.06 or 0
        add(T.rect{ x = x + inset, y = math.min(yv, zero), w = bar - 2 * inset, h = math.abs(zero - yv), fill = color })
        if value_opts then
          local ly = v >= 0 and yv - 2 or yv + size * 0.9 + 1
          add(T.label{ x = x + bar / 2, y = ly, anchor = "middle", size = size * 0.8, color = ink, T.fmt(v, value_opts) })
        end
      end
    end
    add(T.label{ x = px0 + band * (i - 0.5), y = py1 + size * 1.5, anchor = "middle", size = size * 0.85, color = ink, tostring(cat) })
  end

  -- Baseline at zero (or the bottom when every value is positive), over the bars.
  add(T.line{ points = { px0, zero, px1, zero }, stroke = c.base_color or axis, stroke_width = 0.75 })

  if legend then
    local lx, ly = px0 - left + 4, h - size * 0.9
    for j, s in ipairs(series) do
      if s.name then
        add(T.rect{ x = lx, y = ly - size * 0.95, w = size, h = size, fill = s.color or palette[(j - 1) % #palette + 1] })
        add(T.label{ x = lx + size * 1.5, y = ly, size = size, color = ink, s.name })
        lx = lx + size * 1.5 + text_width(s.name, size) + size * 2
      end
    end
    if c.note then add(T.label{ x = lx, y = ly, size = size, color = ink, c.note }) end
  end
  return T.drawing(out)
end

return T
