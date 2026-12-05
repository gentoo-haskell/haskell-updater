-- Intelligent column sizes on tables

local TOTAL = 0.80

local function rows_of(tbl)
  local rows = {}
  for _, r in ipairs(tbl.head.rows) do rows[#rows+1] = r end
  for _, body in ipairs(tbl.bodies) do
    for _, r in ipairs(body.body) do rows[#rows+1] = r end
  end
  return rows
end

function Table(tbl)
  local longest = {}
  for _, row in ipairs(rows_of(tbl)) do
    for i, cell in ipairs(row.cells) do
      local len = utf8.len(pandoc.utils.stringify(cell.contents)) or 0
      longest[i] = math.max(longest[i] or 0, len)
    end
  end
  local sum = 0
  for _, l in ipairs(longest) do sum = sum + l end
  for i, spec in ipairs(tbl.colspecs) do
    tbl.colspecs[i] = {spec[1], TOTAL * longest[i] / sum}
  end
  return tbl
end
