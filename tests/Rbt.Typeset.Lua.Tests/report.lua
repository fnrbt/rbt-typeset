-- A branded multi-page report from data: running header with a logo, footer with
-- page X of Y, a numeric table whose header repeats, a total row, two charts,
-- side-by-side tables, and a list. Synthetic data; LOGO is an image src.
local T = typeset
local LOGO = LOGO or "logo"
local MUTED, INK, HAIR = "#5b6b6d", "#0A282C", "#d5dbdc"

local months = {}
for i = 1, 40 do
  local revenue, cost = 20000 + (i * 7919) % 9000, 19000 + (i * 104729) % 11000
  months[i] = { label = "M" .. i, revenue = revenue, cost = cost, net = revenue - cost }
end

local function money(v, sign) return T.fmt(v, { negative = "parens", plus = sign }) end

local rows = { T.row{ header = true, bold = true, size = 7.5, color = MUTED, border_bottom = "0.75pt " .. INK,
                      "Period", "Revenue", "Cost", "Net" } }
local total = { revenue = 0, cost = 0, net = 0 }
for _, m in ipairs(months) do
  rows[#rows + 1] = T.row{ m.label, money(m.revenue), money(m.cost),
                           T.cell{ color = m.net < 0 and "#b03a2e" or "#2f6a0c", money(m.net, true) } }
  for k in pairs(total) do total[k] = total[k] + m[k] end
end
rows[#rows + 1] = T.row{ bold = true, border_top = "1.2pt " .. INK, border_bottom = false,
                         "Total", money(total.revenue), money(total.cost), money(total.net, true) }

local cats, rev, cost, net = {}, {}, {}, {}
for i = 1, 8 do
  cats[i], rev[i], cost[i], net[i] = "Q" .. i, months[i].revenue, months[i].cost, months[i].net
end

return T.doc{
  title = "Acme quarterly", page = { margin = { "1.1in", "0.75in", "0.6in", "0.75in" } }, size = 9, color = INK,
  T.header{ distance = "0.4in",
    T.table{ columns = { "*", "*" }, pad = { 0, 0, 6, 0 }, space_after = 0,
      T.row{ valign = "middle", border_bottom = "1pt #468917",
        T.cell{ T.image{ src = LOGO, h = 24 } },
        T.cell{ align = "right", size = 7.5, color = MUTED, T.p{ T.b "Acme Corp" }, T.p "Quarterly results" } } } },
  T.footer{ distance = "0.3in", size = 7, color = MUTED,
    T.table{ columns = { "*", "*" }, pad = 0, space_after = 0,
      T.row{ "Internal", T.cell{ align = "right", "Page ", T.page_number(), " of ", T.page_count() } } } },
  T.h1 "Quarterly results",
  T.ul{ T.li{ T.b "Revenue", " grew in most periods." }, "Costs were volatile." },
  T.h3 "Revenue vs cost",
  T.chart{ w = 468, h = 150, categories = cats, y = { format = { unit = "k" } },
    series = { { name = "Revenue", values = rev, color = "#468917" }, { name = "Cost", values = cost, color = "#2a6fb0" } } },
  T.h3 "Net by quarter",
  T.chart{ w = 468, h = 130, categories = cats, value_labels = { unit = "k", decimals = 1, plus = true, negative = "parens" },
    y = { format = { unit = "k", plus = true } }, legend = false,
    series = { { values = net, color = "#468917", negative_color = "#c0392b" } } },
  T.table{ columns = { "*", 16, "*" }, pad = 0,
    T.row{
      T.cell{ T.h3 "Left", T.table{ columns = { "*", { width = 60, align = "right" } }, border_bottom = "0.5pt " .. HAIR,
        T.row{ header = true, bold = true, "Item", "Value" }, T.row{ "Alpha", "1" }, T.row{ "Beta", "2" } } },
      "",
      T.cell{ T.h3 "Right", T.table{ columns = { "*", { width = 60, align = "right" } }, border_bottom = "0.5pt " .. HAIR,
        T.row{ header = true, bold = true, "Item", "Value" }, T.row{ "Gamma", "3" } } } } },
  T.h2 "Detail",
  T.table{ columns = { "*", { width = 80, align = "right" }, { width = 80, align = "right" }, { width = 80, align = "right" } },
           border_bottom = "0.5pt " .. HAIR, pad = { 2.6, 4 }, rows },
}
