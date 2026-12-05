-- Render inline code as bold
function Code(el)
  local inlines = {}
  for word in el.text:gmatch("%S+") do
    if #inlines > 0 then inlines[#inlines+1] = pandoc.Space() end
    inlines[#inlines+1] = pandoc.RawInline("man", "\\%")
    inlines[#inlines+1] = pandoc.Str(word)
  end
  return pandoc.Strong(inlines)
end
