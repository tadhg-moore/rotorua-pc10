-- PDF (typst) tables: column widths in proportion to content and left-aligned text (docx-tables.lua does
-- this for Word). Page breaks and font size are set by the show rules in the volumes' typst options.
function Table(tbl)
  if not FORMAT:match("typst") then return nil end
  local n = #tbl.colspecs
  local weight, total, longest = {}, 0, 0
  for i = 1, n do weight[i] = 5 end
  local function scan(rows)
    for _, row in ipairs(rows) do
      local sum = 0
      for i, cell in ipairs(row.cells) do
        local t = pandoc.utils.stringify(pandoc.Pandoc(cell.contents))
        local len = utf8.len(t) or #t
        local w = math.min(len, 36)
        for word in t:gmatch("%S+") do w = math.max(w, math.min((utf8.len(word) or #word) + 2, 24)) end
        if weight[i] then weight[i] = math.max(weight[i], w) end
        sum = sum + len
      end
      longest = math.max(longest, sum)
    end
  end
  scan(tbl.head.rows)
  for _, body in ipairs(tbl.bodies) do scan(body.body) end
  for i = 1, n do total = total + weight[i] end
  local width = math.min(1, math.max(0.45, total / 90))   -- short tables do not fill the page
  for i = 1, n do
    local a = tbl.colspecs[i][1]
    if a == pandoc.AlignDefault then a = pandoc.AlignLeft end
    tbl.colspecs[i] = { a, width * weight[i] / total }
  end
  return tbl
end
