-- Evidence lines cite source files and tests. In Word and PDF they become footnotes on the
-- paragraph before them. In HTML they fold away under a one-line summary.
local function is_evidence(b)
  return b.t == "Para" and #b.content > 0 and b.content[1].t == "Str"
    and b.content[1].text == "Evidence:"
end

function Blocks(blocks)
  local out = pandoc.List()
  local html = FORMAT:match("html") ~= nil
  for _, b in ipairs(blocks) do
    if is_evidence(b) then
      if html then
        out:insert(pandoc.RawBlock("html", '<details class="evidence"><summary>Evidence in the code</summary>'))
        out:insert(b)
        out:insert(pandoc.RawBlock("html", "</details>"))
      else
        local target
        for i = #out, math.max(1, #out - 3), -1 do
          if out[i].t == "Para" then target = i; break end
        end
        if target then
          out[target].content:insert(pandoc.Note({ pandoc.Para(b.content) }))
        else
          out:insert(b)
        end
      end
    else
      out:insert(b)
    end
  end
  return out
end
