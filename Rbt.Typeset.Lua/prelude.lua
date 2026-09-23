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

local function split_lines(s)
  local lines = {}
  for line in (s .. "\n"):gmatch("(.-)\r?\n") do lines[#lines + 1] = line end
  return lines
end

-- ── labels ──────────────────────────────────────────────────────────────────

-- Sheet geometry in points, measured from the physical page's top-left corner.
local avery5160 = {
  name = "Avery 5160",
  page = { width = 8.5 * 72, height = 11 * 72 },
  cols = 3, rows = 10,
  width = 2.625 * 72, height = 1 * 72,
  left = 0.1875 * 72, top = 0.5 * 72,
  pitch_x = 2.75 * 72, pitch_y = 1 * 72,
  pad = { 4, 9, 4, 9 },
}

-- Keys are normalized stock ids (see `T.stock`). Products that share a
-- template share a table.
T.stocks = {
  avery5160 = avery5160,
  avery8160 = avery5160,
  avery48860 = avery5160,
}

--- Resolve a stock by table or name ("5160", "Avery 48860", "avery-8160").
function T.stock(s)
  if type(s) == "table" then return s end
  if type(s) ~= "string" then error("label stock must be a name or a geometry table", 2) end
  local key = s:lower():gsub("[^%w]", "")
  if not key:match("^%a") then key = "avery" .. key end
  local found = T.stocks[key]
  if found == nil then
    local known = {}
    for k in pairs(T.stocks) do known[#known + 1] = k end
    table.sort(known)
    error("unknown label stock '" .. s .. "' (known: " .. table.concat(known, ", ") .. ")", 2)
  end
  return found
end

--- Default label renderer: a string (newline separated) or an array of lines.
--- The first line is bold.
function T.address(item)
  local lines = item
  if type(item) == "string" then lines = split_lines(item) end
  if type(lines) ~= "table" then error("address label must be a string or an array of lines", 2) end
  local out = {}
  for idx, line in ipairs(lines) do
    if idx == 1 then out[#out + 1] = T.p { T.b(line) } else out[#out + 1] = T.p(line) end
  end
  return out
end

--- Build a whole label-sheet document.
---   stock    stock name or geometry table (required)
---   items    array of label items (required)
---   render   function(item, index) -> node(s); defaults to T.address
---   skip     label positions already used on the first sheet
---   copies   repeat each item this many times (default 1)
---   outline  draw label outlines (alignment test prints)
---   pad, valign, align, font, size, leading, color   label text settings
function T.label_sheet(opts)
  local s = T.stock(opts.stock or error("label_sheet: stock is required", 2))
  local items = opts.items or error("label_sheet: items is required", 2)
  local render = opts.render or T.address
  local copies = opts.copies or 1
  local skip = opts.skip or 0
  local per_sheet = s.cols * s.rows
  if skip < 0 or skip >= per_sheet then error("label_sheet: skip must be between 0 and " .. (per_sheet - 1), 2) end

  local expanded = {}
  for idx, item in ipairs(items) do
    for _ = 1, copies do expanded[#expanded + 1] = { item = item, index = idx } end
  end

  local sheets = math.max(1, math.ceil((skip + #expanded) / per_sheet))
  local outline = opts.outline
  if outline == true then outline = "0.25pt #999999" end

  local body = {}
  for sheet = 1, sheets do
    if sheet > 1 then body[#body + 1] = T.pagebreak() end
    for slot = 0, per_sheet - 1 do
      local position = (sheet - 1) * per_sheet + slot
      local entry = expanded[position - skip + 1]
      if position < skip then entry = nil end
      if entry or outline then
        local col = slot % s.cols
        local row = math.floor(slot / s.cols)
        body[#body + 1] = T.place {
          x = s.left + col * s.pitch_x,
          y = s.top + row * s.pitch_y,
          w = s.width,
          h = s.height,
          pad = opts.pad or s.pad,
          valign = opts.valign or "middle",
          align = opts.align,
          border = outline or nil,
          entry and render(entry.item, entry.index) or nil,
        }
      end
    end
  end

  return T.doc {
    title = opts.title or (s.name .. " labels"),
    page = { width = s.page.width, height = s.page.height, margin = 0 },
    font = opts.font or "Inter",
    size = opts.size or 9,
    leading = opts.leading or 11,
    color = opts.color or "#262626",
    align = "left",
    space_after = 0,
    body,
  }
end

return T
