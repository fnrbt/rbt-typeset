-- Address labels on Avery 48860 (same template as 5160: 30 per sheet, 1" x 2-5/8").
local labels = module("labels")

local addresses = {
  { "SCOTT SCHULER POOL SERVICE", "8080 Hickam Ave.", "Las Vegas NV 89129" },
  { "Las Vegas Township Constable", "330 South 3rd Street", "Ste 600", "Las Vegas, NV 89101" },
  "New Meadows Realty\n2404 Santa Clara Dr\nLas Vegas, NV 89104",
}

return labels.sheet {
  stock = "Avery 48860",
  items = addresses,
  outline = OUTLINE,
}
