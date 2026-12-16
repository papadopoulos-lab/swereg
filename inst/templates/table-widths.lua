-- Set the style of each table, and its column widths from the dashes of its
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

-- The "Table" style of reference.docx sets the smaller font and draws a
-- border on every cell and around the table.

-- An empty paragraph keeps a table apart from the text before and after it.
local EMPTY = pandoc.RawBlock("openxml", "<w:p/>")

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
  return { EMPTY, t, EMPTY }
end
