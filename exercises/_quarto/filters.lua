-- filters.lua
--
-- Lua filters of the exercise sheets, in three passes (the list at the end):
--
-- 1. The block types of the exercise sheets (README.md#layout):
--
--   ::: {.sol}     Solution of the preceding subtask. Kept only with the
--                  "solution" profile; collapsible in HTML (<details> with a
--                  "Solution" summary), labeled and marked by a vertical line
--                  on the left in PDF.
--   ::: {.indent}  Generated content of the preceding subtask: notebook embeds
--                  (Quarto inserts {{< embed >}} before Pandoc parses the
--                  document, without the shortcode's indentation, so an embed
--                  always ends a list item) and figure chunks (kept in the
--                  frame for the PDF page breaks), plus whatever of the
--                  subtask follows them.
--   ::: {.hint}    Hint, written where it belongs (inside a subtask: indented
--                  3 spaces like the subtask's other content). Collapsible in
--                  HTML, expanded in PDF, in both profiles. Label "Hint", or
--                  the label attribute: ::: {.hint label="Hint: Useful libraries"}
--
--    .sol and .indent start at the beginning of the line and are indented by
--    one list level: in HTML by theme.scss, in PDF by the environments
--    solution-block and indent-block in pdf-preamble.tex. In PDF, the label of
--    a solution or hint is kept with the first lines of its content
--    (needspace, loaded in pdf-preamble.tex).
--
--    A line starting with #, ##, ### inside a paragraph (a tab title or
--    heading without a blank line before it) stops the render.
--
-- 2. Page breaks in the PDF (HTML output is not affected): requires free
--    vertical space (via \needspace, loaded in pdf-preamble.tex) in front of
--    blocks that must not be separated from what follows them, among them the
--    exercise headings. The tab titles of flattened panel-tabsets are handled
--    in pdf-preamble.tex via a LaTeX cmd hook, because Quarto generates them
--    only after the Lua filters have run.
--
-- 3. Tags with text in displayed formulas, HTML only (in the second pass):
--    a number over the relation of their row, the text in a note below the
--    formula (see untag below).
--
-- 4. Formulas with a command MathJax doesn't know stop the render of the HTML
--    (third pass, see check_mathjax below).

local function latex_env(div, env)
  return {
    pandoc.RawBlock("latex", "\\begin{" .. env .. "}"),
    div,
    pandoc.RawBlock("latex", "\\end{" .. env .. "}")
  }
end

-- first block from position i on, skipping raw HTML such as </summary> (both passes)
local function next_significant(blocks, i)
  for j = i, #blocks do
    local c = blocks[j]
    if not (c.t == "RawBlock" and c.format:match("html")) then
      return c
    end
  end
  return nil
end

-- room for a label and the start of what follows it: a code chunk or any Div
-- (tabset, embed, callout) follows: the label plus a tab heading's own
-- 14-line requirement; plain text follows: the label plus a few lines suffice
local function label_lines(nxt)
  if nxt and (nxt.t == "Div" or nxt.t == "CodeBlock") then
    return 16
  end
  return 6
end

-- label, then content: in HTML as <details> with the label as <summary>; in
-- PDF the label is raw LaTeX, preceded by the request to keep it with the
-- first lines of the content. Strict \Needspace: it breaks only if the space
-- is really missing; \needspace would offer a cheap break in front of every
-- label, which LaTeX also takes on pages with room left. \nopagebreak after
-- the label: inside a solution frame, where \Needspace does nothing
-- (pdf-preamble.tex), it alone keeps the label with what follows.
local function collapsible(label, content)
  local blocks = pandoc.Blocks({})
  if FORMAT:match("latex") then
    local lines = label_lines(next_significant(content, 1))
    blocks:insert(pandoc.RawBlock("latex", "\\Needspace{" .. lines .. "\\baselineskip}"))
    blocks:insert(pandoc.RawBlock("latex", pandoc.write(pandoc.Pandoc({ pandoc.Plain({ label }) }), "latex")
      .. "\\nopagebreak"))
    blocks:extend(content)
    return blocks
  end
  blocks:insert(pandoc.RawBlock("html", "<details>\n<summary>"))
  blocks:insert(pandoc.Plain({ label }))
  blocks:insert(pandoc.RawBlock("html", "</summary>"))
  blocks:extend(content)
  blocks:insert(pandoc.RawBlock("html", "</details>"))
  return blocks
end

-- A tab title or heading needs a blank line before it. Without one, Pandoc
-- reads "### Python" as text of the paragraph above (in HTML and PDF) and the
-- tab is silently missing; stop the render instead. (Not after an embed:
-- Quarto pastes the cells in as blocks, so a title right below one is fine.)
-- assert, not error(): Quarto replaces error() by a log line that doesn't stop.
local function Para(para)
  local inl = para.content
  for i = 2, #inl - 1 do
    if inl[i - 1].t == "SoftBreak" and inl[i].t == "Str" and inl[i].text:match("^#+$")
        and inl[i + 1].t == "Space" then
      assert(false, "\n\nA line starting with # inside a paragraph: a heading or tab title needs a"
        .. " blank line before it (if the # is text, move it away from the start of the line):\n  "
        .. pandoc.utils.stringify(para) .. "\n")
    end
  end
end

local function Div(div)
  if div.classes:includes("sol") then
    -- Not ".solution" (Quarto reserves that class for proofs), and the
    -- profile is checked here: a content-visible div made by this filter
    -- would come too late, Quarto evaluates those before user filters.
    if not quarto.project.profile:includes("solution") then
      return {}
    end
    local blocks = collapsible(pandoc.Strong({ pandoc.Str("Solution") }), div.content)
    if FORMAT:match("latex") then
      -- the space request goes in front of the frame: inside the mdframed box
      -- a break right at the frame's start would leave the start of the
      -- vertical line alone at the bottom of a page
      local needspace = blocks:remove(1)
      div.content = blocks
      local env = latex_env(div, "solution-block")
      table.insert(env, 1, needspace)
      return env
    end
    div.content = blocks
    return div
  end
  if div.classes:includes("hint") then
    -- the label may contain Markdown (e.g. `code`); any input is safe here
    local label = pandoc.utils.blocks_to_inlines(pandoc.read(div.attributes.label or "Hint", "markdown").blocks)
    div.content = collapsible(pandoc.Emph(label), div.content)
    return div
  end
  if div.classes:includes("indent") and FORMAT:match("latex") then
    return latex_env(div, "indent-block")
  end
  -- Tables side by side (::: {layout-ncol=2}): Quarto lays out the blocks of the
  -- div only after this filter, so a space request in front of a table (Table
  -- below) would become a layout cell of its own and the tables would stack.
  -- The tables get none; the div gets one for the longest table.
  if FORMAT:match("latex") and (div.attributes["layout-ncol"] or div.attributes["layout-nrow"]
      or div.attributes["layout"]) then
    local rows = 0
    div = div:walk({
      Table = function(t)
        t.attributes["sheet-layout"] = "1"
        local n = 0
        for _, body in ipairs(t.bodies) do
          n = n + #body.body
        end
        rows = math.max(rows, n)
        return t
      end
    })
    if rows > 0 and rows <= 10 then
      return { pandoc.RawBlock("tex", "\\Needspace{" .. (rows + 5) .. "\\baselineskip}"), div }
    end
    return div
  end
end

-- 2. Page breaks

-- Every space request is the strict \Needspace: it breaks only if the space
-- is really missing. \needspace would offer a cheap break in front of the
-- block, which LaTeX also takes on pages with room left (the PDFs have
-- \raggedbottom).
local function needspace(lines)
  return pandoc.RawBlock("tex", "\\Needspace{" .. lines .. "\\baselineskip}")
end

-- Column widths: a pipe table with a line longer than 72 characters gets
-- relative widths from the dashes of its separator line (usually all equal),
-- and math in a cell can't wrap, so it runs into the next column. A table
-- whose cells fit side by side (estimated at most 100 characters per row) gets
-- natural column widths instead, as Pandoc gives shorter tables.
local function visible_length(inlines)
  local n = 0
  for _, inl in ipairs(inlines) do
    if inl.t == "Math" then
      n = n + #inl.text:gsub("\\%a+", "x"):gsub("[{}%^_ ]", "")
    else
      n = n + #pandoc.utils.stringify(inl)
    end
  end
  return n
end

local function natural_widths(t)
  local widest = {}
  local function scan(rows)
    for _, row in ipairs(rows) do
      for j, cell in ipairs(row.cells) do
        local len = 0
        for _, blk in ipairs(cell.contents) do
          len = len + visible_length(blk.content or {})
        end
        widest[j] = math.max(widest[j] or 0, len)
      end
    end
  end
  scan(t.head.rows)
  for _, body in ipairs(t.bodies) do
    scan(body.body)
  end
  local total = 0
  for _, w in pairs(widest) do
    total = total + w + 3
  end
  if total <= 100 then
    for j, spec in ipairs(t.colspecs) do
      t.colspecs[j] = { spec[1], nil }
    end
  end
end

-- Pandoc writes pipe tables as longtable, which breaks between any two
-- rows; require enough space for the whole table so small tables (the
-- typical hand-computation tables of the sheets) stay on one page.
local function Table(t)
  if FORMAT:match 'latex' then
    natural_widths(t)
    if t.attributes["sheet-layout"] then  -- side by side: Div has requested the space
      t.attributes["sheet-layout"] = nil
      return t
    end
    local nrows = 0
    for _, body in ipairs(t.bodies) do
      nrows = nrows + #body.body
    end
    if nrows <= 10 then
      return { needspace(nrows + 5), t }
    end
    return t
  end
end

-- Display math written as its own block (a blank line before it): LaTeX
-- starts a new paragraph with it, i.e. an empty line above the formula, and
-- may break the page between the line that leads to it and the formula. In
-- the PDF it is therefore appended to the paragraph before it, as LaTeX
-- authors write it.
-- Pandoc reads a raw \begin{align*} ... either as a raw block or as a
-- paragraph holding a raw inline, in the format "latex" or "tex".
local display_envs = { align = true, equation = true, gather = true, multline = true,
  flalign = true, alignat = true, eqnarray = true }

local function is_tex(format)
  return format == "latex" or format == "tex"
end

local function is_display_env(text)
  local env = text:match("^%s*\\begin{(%a+)%*?}")
  return env ~= nil and display_envs[env] == true
end

local function display_inlines(block)
  if block.t == "RawBlock" and is_tex(block.format) and is_display_env(block.text) then
    return { pandoc.RawInline("latex", block.text) }
  elseif block.t == "Para" then
    local has_math = false
    for _, inline in ipairs(block.content) do
      if (inline.t == "Math" and inline.mathtype == "DisplayMath")
          or (inline.t == "RawInline" and is_tex(inline.format) and is_display_env(inline.text)) then
        has_math = true
      elseif inline.t ~= "Space" and inline.t ~= "SoftBreak" then
        return nil
      end
    end
    if has_math then
      return block.content
    end
  end
  return nil
end

-- a paragraph that already ends with display math: a second formula stays its
-- own display (merged, the two would be set without space between them)
local function ends_with_display(para)
  local last = para.content[#para.content]
  return last ~= nil and ((last.t == "Math" and last.mathtype == "DisplayMath")
    or (last.t == "RawInline" and is_tex(last.format) and is_display_env(last.text)))
end

-- A short caption-like line directly above a code chunk ("Inspect",
-- "Get data", "Train and evaluate", ...) belongs to that chunk: request
-- the space in front of the label, not just in front of the code block
-- (the Shaded hook in pdf-preamble.tex alone would orphan the label).
local function is_code_like(block)
  return block.t == "CodeBlock"
    or (block.t == "Div"
        and (block.classes:includes("cell")
             or block.classes:includes("quarto-embed-nb-cell")))
end

-- the space request a block starts with (a Div: a hint's label, a table in an
-- .indent block; a list: the same in its first item), removed from it; the
-- caller requests more in front of what leads into the block. (Inner block
-- lists are processed first, so their requests are already in place.)
local function take_needspace(block)
  local content = block and ((block.t == "Div" and block.content)
    or ((block.t == "OrderedList" or block.t == "BulletList") and block.content[1]))
  local first = content and content[1]
  local n = first and first.t == "RawBlock" and first.text:match("^\\Needspace{(%d+)\\baselineskip}")
  if n then
    content:remove(1)
    return tonumber(n)
  end
  return nil
end

-- rough number of lines of a list item (~95 characters per line, a display
-- formula 3 lines, a hint its own request); the item's own request (a hint's,
-- at its start) is removed: the caller requests the lines in front of the list
local function item_lines(item)
  local n = 0
  for k, blk in ipairs(item) do
    local own = blk.t == "RawBlock" and blk.text:match("^\\Needspace{(%d+)\\baselineskip}")
    if own and k == 1 then
      item:remove(1)
      return item_lines(item)
    elseif blk.t == "Para" or blk.t == "Plain" then
      local displays = 0
      for _, inl in ipairs(blk.content) do
        if inl.t == "Math" and inl.mathtype == "DisplayMath" then
          displays = displays + 1
        end
      end
      n = n + math.ceil(#pandoc.utils.stringify(blk) / 95) + 3 * displays + 1
    elseif blk.t == "Div" then
      n = n + (take_needspace(blk) or 6)
    elseif blk.t ~= "RawBlock" then
      n = n + 3
    end
  end
  return n
end

local function is_list(block)
  return block.t == "OrderedList" or block.t == "BulletList"
end

-- A list followed by an .indent block (a subtask and its embed, figure or task
-- code; pass 1 has turned the block into \begin{indent-block}), or a list
-- whose last item ends with ":" ("Sketch it:" and a figure): no page break
-- after the list. The end of a list offers one (\@endparpenalty), the start
-- of a following list environment another (\@beginparpenalty, skipped after
-- \@nobreaktrue).
local function leads_on(block, nxt)
  if not (is_list(block) and nxt) then
    return false
  end
  if nxt.t == "RawBlock" and nxt.text:match("^\\begin{indent%-block}") then
    return true
  end
  return pandoc.utils.stringify(block.content[#block.content]):match(":%s*$") ~= nil
end

-- Paragraphs kept with the block after them: the space for both is requested
-- in front of the paragraph, and no page break comes after it.
-- - any paragraph followed by a hint (the subtask's text and its hint)
-- - any paragraph followed by a small table ("..., such that" and the table)
-- - a paragraph that leads into what follows ("Prepare the data as follows:",
--   ending with ":"): with whatever follows
-- - a short caption-like line ("Get data"): with code or a tabset of embeds
-- - a short paragraph starting with a bold label ("**Case 1:** $y = +1$"):
--   with whatever follows
-- Not before display math: Blocks appends it to the paragraph, which keeps
-- both together (a request and \nopagebreak in between would stop that).
-- Returns the lines to request, or nil. A block that brings its own request
-- (a hint, a table) gives it up for a larger one in front of the paragraph;
-- a request that stands before the next block is skipped (second value).
-- nxt and after: the two blocks after the paragraph.
local function kept_with_next(b, nxt, after)
  if not (b.t == "Para" or b.t == "Plain") or not nxt then
    return nil
  end
  if display_inlines(nxt) then
    return nil
  end
  if nxt.t == "Div" and nxt.classes:includes("hint") then
    return (take_needspace(nxt) or 6) + 3
  end
  -- the request of a small table (Table) stands right before it; not that of
  -- a solution frame (Div), which has the same form
  local table_lines = nxt.t == "RawBlock" and after and after.t == "Table"
    and nxt.text:match("^\\Needspace{(%d+)\\baselineskip}")
  if table_lines then
    return tonumber(table_lines) + 3, true
  end
  local text = pandoc.utils.stringify(b)
  local leadin = text:match(":%s*$") ~= nil
  local caption = #text > 0 and #text < 80 and not text:match("[%.%?!:]%s*$")
  if not (leadin or caption) then
    return nil
  end
  local runin = caption and b.content[1] ~= nil and b.content[1].t == "Strong"
  if is_code_like(nxt) then
    return 8
  elseif nxt.t == "Div" then  -- e.g. a tabset: its tab title requests 14 lines
    return 17
  elseif runin and not leadin then
    return 6
  elseif not leadin then
    return nil
  elseif nxt.t == "RawBlock" then
    local n = nxt.text:match("^\\Needspace{(%d+)\\baselineskip}")
    if n then
      return tonumber(n) + 3, true
    end
    if nxt.text:match("^\\begin{indent%-block}") then
      return 10
    end
  elseif nxt.t == "Figure" or nxt.t == "Table" then
    return 12
  elseif is_list(nxt) then  -- its first item may start with a request (hint)
    return (take_needspace(nxt) or 3) + 3
  end
  return 6  -- a paragraph, ...: its first lines
end

-- In the HTML, a paragraph ending with ":" gets the class keep-next, which
-- printing from the browser keeps with what follows (theme.scss).
local function keep_next_html(blocks)
  local changed = false
  for i, b in ipairs(blocks) do
    if b.t == "Para" and blocks[i + 1] and pandoc.utils.stringify(b):match(":%s*$") then
      blocks[i] = pandoc.Div({ b }, pandoc.Attr("", { "keep-next" }))
      changed = true
    end
  end
  return changed and blocks or nil
end

-- 3. Tags with text in displayed formulas (HTML only)
--
-- A derivation often names the reason for a step in a tag:
--   &= ... \tag{normalized weights}
-- LaTeX puts the tag at the right margin, or on a line of its own if it
-- doesn't fit. MathJax can't move it: to keep the formula centred it reserves
-- the tag's width on both sides, so a formula with a long tag moves to the
-- right and runs into the margin with the table of contents. In the HTML such
-- a tag therefore becomes a number over the relation of its row, and its text
-- a note below the formula, nothing is lost:
--   w \overset{(1)}{=} ...
--   (1) normalized weights
-- Equation numbers (short tags such as \tag{1}, \tag{*}) stay, and the PDF
-- keeps all tags.

local relation_cmds = {
  le = true, leq = true, ge = true, geq = true, ne = true, neq = true, leqslant = true,
  geqslant = true, approx = true, equiv = true, sim = true, simeq = true, cong = true,
  propto = true, coloneqq = true, iff = true, implies = true, impliedby = true,
  Leftrightarrow = true, Rightarrow = true, Leftarrow = true, Longleftrightarrow = true,
  Longrightarrow = true, Longleftarrow = true,
}

-- the tokens of text[i0..i1] outside braces and nested environments: row
-- ends (\\), column marks (&), relations (=, <, >, \leq, ...) and \tag
local function tex_tokens(text, i0, i1)
  local tokens = {}
  local depth, envs = 0, 0
  local i = i0
  while i <= i1 do
    local c = text:sub(i, i)
    local top = depth == 0 and envs == 0
    if c == "\\" then
      local name = text:match("^%a+", i + 1)
      if name then
        if name == "begin" then
          envs = envs + 1
        elseif name == "end" then
          envs = envs - 1
        elseif top and (name == "tag" or relation_cmds[name]) then
          tokens[#tokens + 1] = { kind = name == "tag" and "tag" or "rel", from = i, to = i + #name }
        end
        i = i + 1 + #name
      else
        if top and text:sub(i + 1, i + 1) == "\\" then
          tokens[#tokens + 1] = { kind = "row", from = i, to = i + 1 }
        end
        i = i + 2  -- \\, \{, \}, \, ...
      end
    else
      if c == "{" then
        depth = depth + 1
      elseif c == "}" then
        depth = depth - 1
      elseif top and c == "&" then
        tokens[#tokens + 1] = { kind = "amp", from = i, to = i }
      elseif top and c:match("[=<>]") then
        tokens[#tokens + 1] = { kind = "rel", from = i, to = i }
      end
      i = i + 1
    end
  end
  return tokens
end

-- position of the } that closes the group opened at i
local function group_end(text, i)
  local depth = 0
  while i <= #text do
    local c = text:sub(i, i)
    if c == "\\" then
      i = i + 1
    elseif c == "{" then
      depth = depth + 1
    elseif c == "}" then
      depth = depth - 1
      if depth == 0 then
        return i
      end
    end
    i = i + 1
  end
  return nil
end

-- an equation number (\tag{1}, \tag{2a}, \tag{*}, \tag{$\star$}), which
-- stays a tag; any other tag (a reason, a condition, a formula) is rewritten
local function is_number_tag(content)
  local s = content:gsub("%s", "")
  return #s <= 4 or s:match("^%$\\%a+%$$") ~= nil
end

-- The formula (TeX source) with its text tags replaced by numbers, counting
-- on from `count`, and the tag texts; nil if it has no text tag.
local function untag(tex, count)
  if not tex:find("\\tag", 1, true) then
    return nil
  end
  -- inside an environment (align*, ...) its rows; otherwise one row
  local i0, i1 = 1, #tex
  local body = tex:match("^%s*\\begin{%a+%*?}()")
  if body then
    i0 = body
    i1 = (tex:match("()\\end{%a+%*?}%s*$") or #tex + 1) - 1
  end
  local tokens = tex_tokens(tex, i0, i1)
  local edits, notes = {}, {}
  local row = 1  -- index of the first token of the current row
  for t, token in ipairs(tokens) do
    if token.kind == "row" then
      row = t + 1
    elseif token.kind == "tag" then
      local open = tex:match("^%*?%s*(){", token.to + 1)
      local close = open and group_end(tex, open)
      local content = close and tex:sub(open + 1, close - 1)
      if content and not is_number_tag(content) then
        notes[#notes + 1] = content
        local mark = "(" .. (count + #notes) .. ")"
        -- the relation right after the row's first &, else its first relation
        local rel
        for r = row, t - 1 do
          if tokens[r].kind == "amp" then
            local nxt = tokens[r + 1]
            if nxt.kind == "rel" and tex:sub(tokens[r].to + 1, nxt.from - 1):match("^%s*$") then
              rel = nxt
            end
            break
          end
        end
        for r = row, t - 1 do
          if rel then
            break
          end
          if tokens[r].kind == "rel" then
            rel = tokens[r]
          end
        end
        if rel then
          edits[#edits + 1] = { from = rel.from, to = rel.to,
            text = "\\overset{" .. mark .. "}{" .. tex:sub(rel.from, rel.to) .. "}" }
          edits[#edits + 1] = { from = token.from, to = close, text = "" }
        else  -- no relation: the number at the end of the row
          edits[#edits + 1] = { from = token.from, to = close, text = "\\quad{\\scriptstyle " .. mark .. "}" }
        end
      end
    end
  end
  if #notes == 0 then
    return nil
  end
  table.sort(edits, function(a, b) return a.from > b.from end)
  for _, e in ipairs(edits) do
    tex = tex:sub(1, e.from - 1) .. e.text .. tex:sub(e.to + 1)
  end
  return tex, notes
end

-- the note below a formula: (1) normalized weights, one line per tag
local function tag_notes(notes)
  local blocks = pandoc.Blocks({})
  for k, note in ipairs(notes) do
    local para = pandoc.Para({ pandoc.Str("(" .. k .. ")"), pandoc.Space() })
    para.content:extend(pandoc.utils.blocks_to_inlines(pandoc.read(note, "latex").blocks))
    blocks:insert(para)
  end
  return pandoc.Div(blocks, pandoc.Attr("", { "tag-notes" }))
end

-- displayed formulas: $$ ... $$ (Math) or a raw \begin{align*} ... (a raw
-- inline in a paragraph, or a raw block)
local function untag_html(blocks)
  local out = pandoc.List()
  local changed = false
  for _, b in ipairs(blocks) do
    local notes = pandoc.List()
    local function rewrite(el)
      local tex, found = untag(el.text, #notes)
      if tex then
        el.text = tex
        notes:extend(found)
        return el
      end
    end
    if b.t == "Para" or b.t == "Plain" then
      b = b:walk({
        Math = function(m) return m.mathtype == "DisplayMath" and rewrite(m) or nil end,
        RawInline = function(r) return is_tex(r.format) and rewrite(r) or nil end,
      })
    elseif b.t == "RawBlock" and is_tex(b.format) then
      b = rewrite(b) or b
    end
    out:insert(b)
    if #notes > 0 then
      out:insert(tag_notes(notes))
      changed = true
    end
  end
  return changed and out or nil
end

-- Inserts a space request, or makes an earlier one cover it where a request
-- here would offer a page break between things that belong together. At most
-- 30 lines, i.e. well below a page.
local function request(out, lines)
  local n = #out
  local function held(k)  -- the lines of the request at out[k], or nil
    local s = out[k] and out[k].t == "RawBlock" and out[k].text:match("^\\Needspace{(%d+)\\baselineskip}")
    return s and tonumber(s)
  end
  local function is_raw(k, pattern)
    return out[k] and out[k].t == "RawBlock" and out[k].text:match(pattern)
  end
  -- right after a kept paragraph (request, paragraph, \nopagebreak): two
  -- lead-ins in a row; the paragraph's request grows
  if n >= 3 and is_raw(n, "^\\nopagebreak") and held(n - 2) then
    out[n - 2] = needspace(math.min(held(n - 2) + lines, 30))
    return
  end
  -- right after a label (request, label\nopagebreak), i.e. a hint that opens
  -- with a kept paragraph: the label's request covers the label (2 lines) and
  -- this request; not the sum, the label's request already counts the first
  -- lines of its content
  if n >= 2 and is_raw(n, "\\nopagebreak$") and held(n - 1) then
    out[n - 1] = needspace(math.min(math.max(held(n - 1), lines + 2), 30))
    return
  end
  -- right after an exercise heading and the callouts that open the exercise
  -- (request, heading, callouts): the heading's request grows, so heading and
  -- learning goals don't stay alone at the bottom of a page
  local k = n
  while k > 0 and out[k].t == "Div" do
    k = k - 1
  end
  if k >= 2 and out[k].t == "Header" and out[k].level == 2 and held(k - 1) then
    out[k - 1] = needspace(math.min(held(k - 1) + lines, 30))
    return
  end
  out:insert(needspace(lines))
end

local function Blocks(blocks)
  if FORMAT:match 'html' then
    local untagged = untag_html(blocks)
    return keep_next_html(untagged or blocks) or untagged
  elseif not FORMAT:match 'latex' then
    return nil
  end
  local out = pandoc.List()
  local skip = {}
  for i, b in ipairs(blocks) do
    if skip[i] then
      goto continue
    end
    local display = display_inlines(b)
    local prev = out[#out]
    if display and prev and prev.t == "Para" and not ends_with_display(prev) then
      prev.content:insert(pandoc.SoftBreak())
      prev.content:extend(display)
      goto continue
    end
    -- \@afterheading below, as after a heading: no page break before what
    -- follows, and the flag is reset when the next paragraph starts
    -- (\@nobreaktrue alone stayed set and removed the space above a later
    -- solution frame)
    if leads_on(b, next_significant(blocks, i + 1)) then
      -- room for the last lines of the list and the start of what follows (a
      -- request there, e.g. of a table in the .indent block, moves here)
      local nxt = next_significant(blocks, i + 1)
      local after = nxt.t == "RawBlock" and blocks[i + 2] or nxt
      local first = after.t == "Div" and after.content[1]
      if first and first.t == "Div" then
        -- the .indent block starts with a tabset (a Quarto custom node, here a
        -- Div without classes): its tab title requests 14 lines
        -- (pdf-preamble.tex), plus the lines of the subtask itself
        request(out, math.min(14 + item_lines(b.content[#b.content]), 30))
      else
        request(out, (take_needspace(after) or 7) + 3)
      end
      out:insert(pandoc.RawBlock("tex", "\\begingroup\\csname @endparpenalty\\endcsname=10000\\relax"))
      out:insert(b)
      out:insert(pandoc.RawBlock("tex", "\\endgroup\\csname @afterheading\\endcsname"))
      goto continue
    end
    if b.t == "Header" and b.level == 2 then
      -- an exercise heading stays with the callouts that open the exercise: the
      -- learning goals and a lecture-group or bonus callout before them, ~5 lines
      -- each (callouts are Divs here, Quarto renders them later)
      local n = 0
      while blocks[i + n + 1] and blocks[i + n + 1].t == "Div" do
        n = n + 1
      end
      out:insert(needspace(5 * (1 + math.max(n, 1))))
    elseif b.t == "Para" or b.t == "Plain" then
      local lines, replaces = kept_with_next(b, blocks[i + 1], blocks[i + 2])
      if lines then
        skip[i + 1] = replaces
        request(out, lines)
        out:insert(b)
        out:insert(pandoc.RawBlock("tex", "\\nopagebreak\\csname @afterheading\\endcsname"))
        goto continue
      end
    end
    out:insert(b)
    ::continue::
  end
  return out
end

-- 4. Commands in formulas that MathJax doesn't know (HTML only)
--
-- MathJax shows such a command as red raw TeX, without any error, while the PDF
-- may accept it (graphicx's \scalebox, \vspace, ...) or stop on it (mathtools'
-- \coloneqq). The render of the HTML stops with the command, the formula and what
-- to write instead. The list comes from testing MathJax 4.1.3; latex-math's
-- \hdots is mapped in header.qmd instead.
local mathjax_lacks = {
  scalebox = "drop it", resizebox = "drop it", rotatebox = "drop it", reflectbox = "drop it",
  raisebox = "drop it", ensuremath = "drop it", centering = "drop it",
  vspace = "a row end with space, \\\\[1ex]", smallskip = "a row end with space, \\\\[1ex]",
  medskip = "a row end with space, \\\\[1ex]", bigskip = "a row end with space, \\\\[1ex]",
  hfill = "\\quad or \\qquad", linebreak = "\\\\ in align*",
  intertext = "end the align*, write the text, start a new align*",
  shortintertext = "end the align*, write the text, start a new align*",
  textsc = "\\text{...}", textsl = "\\textit{...}", textmd = "\\text{...}", emph = "\\textit{...}",
  uline = "\\underline{...}", nicefrac = "\\frac{...}{...} or a/b", mathbbm = "latex-math's \\I or \\mathbb",
  mathclap = "\\smash{...}, or write it out", mathllap = "write it out", mathrlap = "write it out",
  coloneqq = ":=", eqqcolon = "=:", Coloneqq = "::=", vcentcolon = ":",
  xRightarrow = "\\overset{...}{\\Rightarrow}", xleftrightarrow = "\\overset{...}{\\longleftrightarrow}",
  lparen = "(", rparen = ")", llbracket = "[\\![", rrbracket = "]\\!]", Perp = "\\perp\\!\\!\\!\\perp",
  overbracket = "\\overbrace{...}", underbracket = "\\underbrace{...}", mathversion = "\\boldsymbol{...}",
  textdegree = "^\\circ", degree = "^\\circ", euro = "\\text{EUR}", pounds = "\\text{GBP}",
  textbackslash = "\\backslash", textasciitilde = "\\sim", textquotedblleft = "``",
}
local mathjax_lacks_env = { dcases = "cases", rcases = "cases" }

local function check_mathjax(text)
  local function stop(what, instead)
    assert(false, "\n\nThe HTML can't show " .. what .. ": MathJax doesn't know it and would show it as"
      .. " red raw TeX (README: Math). Write instead: " .. instead .. ". In the formula:\n  "
      .. text:gsub("%s+", " "):sub(1, 300) .. "\n")
  end
  for cmd in text:gmatch("\\(%a+)") do
    if mathjax_lacks[cmd] then
      stop("\\" .. cmd, mathjax_lacks[cmd])
    end
  end
  for env in text:gmatch("\\begin{(%a+)%*?}") do
    if mathjax_lacks_env[env] then
      stop("the environment " .. env, mathjax_lacks_env[env])
    end
  end
end

local function check_math(el)
  if FORMAT:match("html") and (el.t == "Math" or (is_tex(el.format) and is_display_env(el.text))) then
    check_mathjax(el.text)
  end
end

-- the three passes, in this order: Quarto runs the filters of a returned list
-- one after the other
return {
  { Div = Div, Para = Para, Plain = Para },
  { Table = Table, Blocks = Blocks },
  { Math = check_math, RawInline = check_math, RawBlock = check_math },
}
