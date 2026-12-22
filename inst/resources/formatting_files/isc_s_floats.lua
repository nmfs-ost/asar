-- Quarto custom floats (supptbl, suppfig) default to \newfloat{...}{h}{...} in LaTeX,
-- which prevents tall tables/figures from placing and holds them in the float queue
-- until \clearpage in the main Tables section. Defaulting supptbl-pos and suppfig-pos
-- to "H" keeps Executive Summary tables and figures in place under their subsections,
-- while stripping outer \begin{table}...\end{table} wrappers from {gt}/kable output.

local function ensure_default_pos(attr_tbl, key)
  if attr_tbl[key] == nil then
    attr_tbl[key] = "H"
    return true
  end
  return false
end

function Meta(meta)
  if FORMAT:match("latex") and meta.cover then
    local cover_str = pandoc.utils.stringify(meta.cover)
    if cover_str ~= "" then
      meta.cover = pandoc.MetaInlines({ pandoc.RawInline("latex", cover_str) })
      return meta
    end
  end
  return nil
end

function Div(div)
  if not FORMAT:match("latex") then
    return nil
  end
  if not div.identifier then
    return nil
  end

  if div.identifier:match("^suppfig%-") then
    if ensure_default_pos(div.attributes, "suppfig-pos") then
      return div
    end
    return nil
  end

  if div.identifier:match("^supptbl%-") then
    ensure_default_pos(div.attributes, "supptbl-pos")
    div = div:walk({
      RawBlock = function(raw)
        if raw.format ~= "latex" and raw.format ~= "tex" then
          return nil
        end
        local txt = raw.text
        if txt:find("\\begin{table%*}") and txt:find("\\end{table%*}") then
          txt = txt:gsub("\\begin{table%*}%s*%b[]", "", 1)
          txt = txt:gsub("\\begin{table%*}", "", 1)
          txt = txt:gsub("\\end{table%*}", "", 1)
          raw.text = txt
          return raw
        end
        if txt:find("\\begin{table}") and txt:find("\\end{table}") then
          txt = txt:gsub("\\begin{table}%s*%b[]", "", 1)
          txt = txt:gsub("\\begin{table}", "", 1)
          txt = txt:gsub("\\end{table}", "", 1)
          raw.text = txt
          return raw
        end
        return nil
      end
    })
    return div
  end

  return nil
end

function Figure(fig)
  if not FORMAT:match("latex") then
    return nil
  end
  if fig.identifier and fig.identifier:match("^suppfig%-") then
    if ensure_default_pos(fig.attributes, "suppfig-pos") then
      return fig
    end
  end
  return nil
end

function Image(img)
  if not FORMAT:match("latex") then
    return nil
  end
  if img.identifier and img.identifier:match("^suppfig%-") then
    if ensure_default_pos(img.attributes, "suppfig-pos") then
      return img
    end
  end
  return nil
end
