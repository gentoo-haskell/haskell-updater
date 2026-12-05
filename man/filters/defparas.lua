-- fix definition list paragraphs

function DefinitionList(dl)
  for _, item in ipairs(dl.content) do
    for _, def in ipairs(item[2]) do
      for i = #def, 2, -1 do
        if def[i].t == "Para" or def[i].t == "Plain" then
          table.insert(def, i, pandoc.RawBlock("man", ".PP"))
        end
      end
    end
  end
  return dl
end
