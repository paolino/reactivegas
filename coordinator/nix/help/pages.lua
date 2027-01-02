-- One page of the documentation, for the page itself: links between the pages
-- stay inside it, every other one opens beside it, and diagrams are drawn already.
local name = os.getenv("PAGE")
local language = os.getenv("LANGUAGE_CODE")
local site = "https://paolino.github.io/reactivegas/"
local inside = {}
for page in os.getenv("PAGES"):gmatch("%S+") do inside[page] = true end

-- The same names of sections that the documentation's site gives
local plain = {
  ["à"] = "a", ["è"] = "e", ["é"] = "e", ["ì"] = "i", ["ò"] = "o", ["ù"] = "u",
  ["À"] = "a", ["È"] = "e", ["É"] = "e", ["Ì"] = "i", ["Ò"] = "o", ["Ù"] = "u",
}
local function slug(text)
  for from, to in pairs(plain) do text = text:gsub(from, to) end
  text = text:gsub("[\128-\255]", ""):lower():gsub("[^%w%s_-]", "")
  return (text:gsub("^%s+", ""):gsub("%s+$", ""):gsub("[%s-]+", "-"))
end

local function resolve(target)
  local folder = name:match("^(.*/)") or ""
  while target:sub(1, 3) == "../" do
    target = target:sub(4)
    folder = folder:gsub("[^/]+/$", "")
  end
  return folder .. target
end

local drawn = 0
return {
  {
    -- commands, and what is for who runs a server, are for the site
    Pandoc = function(doc)
      local kept, out = {}, nil
      for _, block in ipairs(doc.blocks) do
        if block.t == "Header" then
          if out and block.level <= out then out = nil end
          if block.identifier == "commands" or block.identifier == "for-servers" then out = block.level end
        end
        if not out then table.insert(kept, block) end
      end
      doc.blocks = kept
      return doc
    end,
  },
  {
    Header = function(h)
      if h.identifier == "" then h.identifier = slug(pandoc.utils.stringify(h.content)) end
      return h
    end,
    CodeBlock = function(b)
      if b.classes[1] ~= "mermaid" then return nil end
      drawn = drawn + 1
      local file = assert(io.open(os.getenv("DRAWN") .. "/" .. name:gsub("/", "-") .. "-" .. drawn .. ".svg"))
      local picture = file:read("a")
      file:close()
      -- never drawn so small that it cannot be read: on a phone it is moved
      -- with a finger instead
      local width = tonumber(picture:match("^<svg[^>]*max%-width: ([%d.]+)px"))
      picture = picture:gsub("max%-width: [%d.]+px", string.format("%%0; min-width: %dpx", math.floor(width * 0.7)), 1)
      return pandoc.RawBlock("html", "<figure>" .. picture .. "</figure>")
    end,
    -- each cell knows its heading, for where a row is shown as a list
    Table = function(t)
      local heads = {}
      for _, row in ipairs(t.head.rows) do
        for i, cell in ipairs(row.cells) do heads[i] = pandoc.utils.stringify(cell.contents) end
      end
      for _, body in ipairs(t.bodies) do
        for _, row in ipairs(body.body) do
          for i, cell in ipairs(row.cells) do cell.attr = pandoc.Attr("", {}, { ["data-head"] = heads[i] or "" }) end
        end
      end
      return pandoc.Div({ t }, pandoc.Attr("", { "table" }))
    end,
    Link = function(l)
      local page, section = l.target:match("^([^#]*)#?(.*)$")
      if l.target:match("^%a+:") then
        l.attributes.target = "_blank"
        l.attributes.rel = "noopener"
        return l
      end
      page = page == "" and name or resolve(page):gsub("%.md$", "")
      if inside[page] then
        l.target = "#help=" .. page .. (section ~= "" and ":" .. section or "")
        l.attributes["data-help"] = page .. "#" .. section
      else
        -- only in English, on the documentation's site
        l.target = site .. (page == "index" and "" or page .. "/") .. (section ~= "" and "#" .. section or "")
        l.attributes.target = "_blank"
        l.attributes.rel = "noopener"
      end
      return l
    end,
  },
}
