-- Pandoc filter for research/tools/render_cbo_pdf.sh.
-- Sets inline code (file paths, function names) so that it can break across
-- lines, drops the document's first level-1 heading, which repeats the title
-- printed by the cover block, and promotes the other headings one level.

local dropped_title = false

function Header(h)
  if h.level == 1 and not dropped_title then
    dropped_title = true
    return {}
  end
  -- With the title gone, the document's level-2 headings are its sections
  if h.level > 1 then h.level = h.level - 1 end
  return h
end

function Code(c)
  local t = c.text
  -- \nolinkurl cannot take these characters, or unbalanced braces
  -- (and it drops spaces, so formulas are left as ordinary code)
  if t:find('[%%#\\%^~%s]') then return nil end
  local depth = 0
  for ch in t:gmatch('[{}]') do
    depth = depth + (ch == '{' and 1 or -1)
    if depth < 0 then return nil end
  end
  if depth ~= 0 then return nil end
  return pandoc.RawInline('latex', '\\nolinkurl{' .. t .. '}')
end

-- The cover block prints the title, so pandoc's own title block is not wanted
function Meta(m)
  m.title = nil
  return m
end
