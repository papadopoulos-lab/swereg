-- Set the font size of each table, and its column widths from the dashes of its
-- separator line.
-- The CommonMark reader of pandoc ignores them, so this filter reads the
-- Markdown file again. The n-th separator line belongs to the n-th table.

local widths = {}
for line in io.lines(PANDOC_STATE.input_files[1]) do
  if line:match("^|[%s|:-]+|%s*$") and line:match("%-%-%-") then
    local w = {}
    for cell in line:gmatch("[^|]+") do
      local _, n = cell:gsub("%-", "")
      if n > 0 then
        w[#w + 1] = n
      end
    end
    widths[#widths + 1] = w
  end
end

-- Half points: 20 is a font of 10 points.
local SIZE = "20"

-- The text of a cell as one run with that size. A cell with other Markdown,
-- such as bold text, keeps its own runs and the size of the body text.
local function smaller(plain)
  for _, x in ipairs(plain.content) do
    if x.t ~= "Str" and x.t ~= "Space" then
      return nil
    end
  end
  local text = pandoc.utils.stringify(plain)
  text = text:gsub("&", "&amp;"):gsub("<", "&lt;"):gsub(">", "&gt;")
  return pandoc.Plain({
    pandoc.RawInline(
      "openxml",
      '<w:r><w:rPr><w:sz w:val="' .. SIZE .. '"/><w:szCs w:val="' .. SIZE ..
        '"/></w:rPr><w:t xml:space="preserve">' .. text .. "</w:t></w:r>"
    )
  })
end

local at = 0

function Table(t)
  at = at + 1
  local w = widths[at]
  if w == nil or #w ~= #t.colspecs then
    error("table " .. at .. " has no separator line with its number of columns")
  end
  local total = 0
  for _, n in ipairs(w) do
    total = total + n
  end
  for i, spec in ipairs(t.colspecs) do
    spec[2] = w[i] / total
  end
  return t:walk({ Plain = smaller })
end
