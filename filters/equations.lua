--[[
equations.lua: Word layout for display equations (runs after Quarto's cross-referencing).

1. Each display equation is placed in a borderless three-column table: equal narrow outer
   columns, the equation centered in the wide middle column, and its number centered in the
   right column. The equation keeps its bookmark (eq-...), so "Equation n" links still work.
2. Text that follows an equation within the same source paragraph (no blank line after the
   closing $$) continues that paragraph and is set in the "Continuation" style, with no
   first-line indent. A blank line after the equation starts a new, indented paragraph.
3. Pandoc writes \underbrace as a lower limit holding a single brace glyph, which Word does not
   stretch. Equations that use it are rewritten as Word group characters, which do stretch.

Styles "Equation", "Equation Number", and "Continuation" are defined in apa-reference.docx.
Only docx output is affected.
]]

if not quarto.doc.is_format("docx") then return {} end

-- Column widths in twentieths of a point; 9360 = 6.5 in text block
local OUTER, MIDDLE = 720, 7920

local function cell_open(w)
  return '<w:tc><w:tcPr><w:tcW w:w="' .. w .. '" w:type="dxa"/><w:vAlign w:val="center"/></w:tcPr>'
end

local function eq_number_par(num)
  local run = num and ('<w:r><w:t xml:space="preserve">(' .. num .. ')</w:t></w:r>') or ''
  return '<w:p><w:pPr><w:pStyle w:val="EquationNumber"/></w:pPr>' .. run .. '</w:p>'
end

-- OMML for one display equation, as pandoc writes it, with \underbrace repaired -----------
local function omml_of(tex)
  local docx = pandoc.write(pandoc.Pandoc({ pandoc.Para({ pandoc.Math("DisplayMath", tex) }) }), "docx")
  local xml
  for _, e in ipairs(pandoc.zip.Archive(docx).entries) do
    if e.path == "word/document.xml" then xml = e:contents() end
  end
  local a = xml:find("<m:oMathPara>", 1, true)
  local _, b = xml:find("</m:oMathPara>", 1, true)
  return xml:sub(a, b)
end

local BRACE = "\u{23DF}"

-- Pair every <m:limLow> with its </m:limLow>; returns open position -> close end position
local function limlow_pairs(x)
  local tags, k = {}, 1
  while true do
    local o = x:find("<m:limLow>", k, true)
    local c = x:find("</m:limLow>", k, true)
    if not o and not c then break end
    if o and (not c or o < c) then tags[#tags + 1] = { o, true }; k = o + 1
    else tags[#tags + 1] = { c, false }; k = c + 1 end
  end
  local stack, pairs_ = {}, {}
  for _, t in ipairs(tags) do
    if t[2] then stack[#stack + 1] = t[1]
    else pairs_[#pairs_ + 1] = { stack[#stack], t[1] + #"</m:limLow>" - 1 }; stack[#stack] = nil end
  end
  return pairs_
end

-- Rewrite <m:limLow><m:e>BASE</m:e><m:lim>(brace)</m:lim></m:limLow> as a stretching group char
local function fix_underbrace(x)
  local tail = "<m:t>" .. BRACE .. "</m:t></m:r></m:lim></m:limLow>"
  local changed = true
  while changed do
    changed = false
    for _, pr in ipairs(limlow_pairs(x)) do
      local o, e = pr[1], pr[2]
      local inner = x:sub(o, e)
      if inner:sub(-#tail) == tail and inner:sub(1, 15) == "<m:limLow><m:e>" then
        local lim = 0; local k = 1          -- last <m:lim> inside this element
        while true do local f = inner:find("<m:lim>", k, true); if not f then break end; lim, k = f, f + 1 end
        local base = inner:sub(16, lim - #"</m:e>" - 1)
        x = x:sub(1, o - 1)
          .. '<m:groupChr><m:groupChrPr><m:chr m:val="' .. BRACE .. '"/><m:pos m:val="bot"/><m:vertJc m:val="top"/></m:groupChrPr><m:e>'
          .. base .. "</m:e></m:groupChr>" .. x:sub(e + 1)
        changed = true
        break
      end
    end
  end
  return x
end

local bookmark_id = 90000
local function equation_par(eq_inline)
  local math = eq_inline.t == "Span" and eq_inline.content[1] or eq_inline
  if not math.text:find("\\underbrace") then
    return pandoc.Div({ pandoc.Para({ eq_inline }) }, { ["custom-style"] = "Equation" })
  end
  local id = eq_inline.t == "Span" and eq_inline.identifier or ""
  local omml = fix_underbrace(omml_of(math.text))
  local bm_open, bm_close = "", ""
  if id ~= "" then
    bookmark_id = bookmark_id + 1
    bm_open = '<w:bookmarkStart w:id="' .. bookmark_id .. '" w:name="' .. id .. '"/>'
    bm_close = '<w:bookmarkEnd w:id="' .. bookmark_id .. '"/>'
  end
  return pandoc.RawBlock("openxml", '<w:p><w:pPr><w:pStyle w:val="Equation"/></w:pPr>'
    .. bm_open .. omml .. bm_close .. "</w:p>")
end

local function equation_table(eq_inline, num)
  local open = '<w:tbl><w:tblPr><w:tblW w:w="' .. (2 * OUTER + MIDDLE) .. '" w:type="dxa"/>'
    .. '<w:jc w:val="center"/><w:tblLayout w:type="fixed"/>'
    .. '<w:tblCellMar><w:left w:w="0" w:type="dxa"/><w:right w:w="0" w:type="dxa"/></w:tblCellMar>'
    .. '<w:tblLook w:val="0000" w:firstRow="0" w:lastRow="0" w:firstColumn="0" w:lastColumn="0" w:noHBand="1" w:noVBand="1"/>'
    .. '</w:tblPr><w:tblGrid><w:gridCol w:w="' .. OUTER .. '"/><w:gridCol w:w="' .. MIDDLE
    .. '"/><w:gridCol w:w="' .. OUTER .. '"/></w:tblGrid>'
    .. '<w:tr><w:trPr><w:cantSplit/></w:trPr>'
    .. cell_open(OUTER) .. eq_number_par(nil) .. '</w:tc>'
    .. cell_open(MIDDLE)
  local close = '</w:tc>' .. cell_open(OUTER) .. eq_number_par(num) .. '</w:tc></w:tr></w:tbl>'
  return {
    pandoc.RawBlock("openxml", open),
    equation_par(eq_inline),
    pandoc.RawBlock("openxml", close),
  }
end

-- Is this inline a display equation (bare, or wrapped in Quarto's eq- span)?
-- Returns the inline to place in the table (number removed) and the number, if any.
local function as_equation(el)
  local math, span = nil, nil
  if el.t == "Math" and el.mathtype == "DisplayMath" then
    math = el
  elseif el.t == "Span" and #el.content == 1 and el.content[1].t == "Math"
      and el.content[1].mathtype == "DisplayMath" then
    span, math = el, el.content[1]
  else
    return nil
  end
  local text, num = math.text:match("^(.-)%s*\\qquad%s*%((%d+)%)%s*$")
  if not text then text = math.text end
  local m = pandoc.Math("DisplayMath", text)
  if span then return pandoc.Span({ m }, span.attr), num end
  return m, num
end

local function trim(inlines)
  local skip = { Space = true, SoftBreak = true, LineBreak = true }
  while #inlines > 0 and skip[inlines[1].t] do inlines:remove(1) end
  while #inlines > 0 and skip[inlines[#inlines].t] do inlines:remove(#inlines) end
  return inlines
end

local function continuation(inlines)
  return pandoc.Div({ pandoc.Para(inlines) }, { ["custom-style"] = "Continuation" })
end

-- Split a paragraph at its display equations. Returns blocks and whether it ended on one.
local function split_para(para)
  local out, buf, any = pandoc.Blocks({}), pandoc.Inlines({}), false
  local after_eq = false
  local function flush()
    buf = trim(buf)
    if #buf > 0 then
      out:insert(after_eq and continuation(buf) or pandoc.Para(buf))
    end
    buf = pandoc.Inlines({})
  end
  for _, el in ipairs(para.content) do
    local eq, num = as_equation(el)
    if eq then
      any = true
      flush()
      out:extend(equation_table(eq, num))
      after_eq = true
    else
      buf:insert(el)
    end
  end
  flush()
  if not any then return nil end
  return out
end

function Para(p)
  local split = split_para(p)
  return split
end
