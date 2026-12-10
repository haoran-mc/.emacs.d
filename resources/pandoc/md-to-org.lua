local function unwrap(inline)
  return inline.content
end

function Reader(sources, options)
  local open_fence
  local markdown = tostring(sources):gsub("[^\r\n]+", function(line)
    local indent, fence, info = line:match("^([ \t]*)(`+)(.*)$")
    if not fence then
      indent, fence, info = line:match("^([ \t]*)(~+)(.*)$")
    end
    if not fence or #fence < 3 then
      return line
    end

    if open_fence then
      if fence:sub(1, 1) == open_fence:sub(1, 1)
          and #fence >= #open_fence and info:match("^%s*$") then
        open_fence = nil
      end
    else
      open_fence = fence
      if info:lower():match("^%s*plain%s+text%s*$") then
        return indent .. fence .. "text"
      end
    end
    return line
  end)

  local doc = pandoc.read(markdown, "markdown+mark", options)
  local linked_ids = {}
  doc:walk({
    Link = function(link)
      local id = link.target:match("^#(.+)$")
      if id then
        linked_ids[id] = true
        linked_ids[id:gsub("%%(%x%x)", function(byte)
          return string.char(tonumber(byte, 16))
        end)] = true
      end
    end,
  })

  return doc:walk({
    Header = function(header)
      if not linked_ids[header.identifier] then
        header.identifier = ""
      end
      return header
    end,
    Strong = unwrap,
    Emph = unwrap,
  })
end
