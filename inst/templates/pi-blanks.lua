-- Makes each PI blank red in a Word file.
--
-- A PI blank is bold text that starts with "[PI: " (`.doc_blank()` in
-- R/tteplan_documents.R). In docx output it becomes one bold red run. Other
-- formats keep the bold text.

local function xml_escape(s)
  s = s:gsub("&", "&amp;")
  s = s:gsub("<", "&lt;")
  s = s:gsub(">", "&gt;")
  return s
end

function Strong(el)
  if not FORMAT:match("docx") then
    return nil
  end
  local text = pandoc.utils.stringify(el)
  if text:sub(1, 5) ~= "[PI: " then
    return nil
  end
  return pandoc.RawInline(
    "openxml",
    '<w:r><w:rPr><w:b/><w:color w:val="FF0000"/></w:rPr>'
      .. '<w:t xml:space="preserve">' .. xml_escape(text) .. "</w:t></w:r>"
  )
end
