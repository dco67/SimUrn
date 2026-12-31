-- emoji-pdf.lua — ajustements de la sortie PDF (LaTeX) seulement.
--
-- 1. Retire les émojis décoratifs (🖥️ …), absents des polices LaTeX usuelles.
-- 2. Remplace les lettres grecques, indices et symboles écrits en texte
--    courant (libellés de l'application : « σ de X », « β₀ », « λ »…) par leur
--    équivalent LaTeX. Latin Modern ne contient pas ces caractères, et le
--    remplacement au niveau de Pandoc fonctionne aussi dans les encadrés et
--    les tableaux.
-- En HTML et en EPUB, rien n'est modifié.

if not FORMAT:match("latex") then
  return {}
end

local motifs = { "🖥️%s?", "🖥%s?" }

local remplacements = {
  ["β"] = "\\ensuremath{\\beta}",
  ["ε"] = "\\ensuremath{\\varepsilon}",
  ["η"] = "\\ensuremath{\\eta}",
  ["λ"] = "\\ensuremath{\\lambda}",
  ["μ"] = "\\ensuremath{\\mu}",
  ["ρ"] = "\\ensuremath{\\rho}",
  ["σ"] = "\\ensuremath{\\sigma}",
  ["φ"] = "\\ensuremath{\\varphi}",
  ["₀"] = "\\textsubscript{0}",
  ["₁"] = "\\textsubscript{1}",
  ["≈"] = "\\ensuremath{\\approx}",
  ["≤"] = "\\ensuremath{\\leq}",
  ["≥"] = "\\ensuremath{\\geq}",
  -- exposants de la notation scientifique (1,00 × 10⁻⁶)
  ["⁻"] = "\\textsuperscript{\\textminus}", ["⁰"] = "\\textsuperscript{0}",
  ["¹"] = "\\textsuperscript{1}", ["²"] = "\\textsuperscript{2}", ["³"] = "\\textsuperscript{3}",
  ["⁴"] = "\\textsuperscript{4}", ["⁵"] = "\\textsuperscript{5}", ["⁶"] = "\\textsuperscript{6}",
  ["⁷"] = "\\textsuperscript{7}", ["⁸"] = "\\textsuperscript{8}", ["⁹"] = "\\textsuperscript{9}",
}

local function sans_emoji(t)
  for _, m in ipairs(motifs) do t = t:gsub(m, "") end
  return t
end

local function decouper(texte)
  local morceaux, tampon, modifie = {}, "", false
  for _, cp in utf8.codes(texte) do
    local c = utf8.char(cp)
    local r = remplacements[c]
    if r then
      if tampon ~= "" then table.insert(morceaux, pandoc.Str(tampon)); tampon = "" end
      table.insert(morceaux, pandoc.RawInline("latex", r))
      modifie = true
    else
      tampon = tampon .. c
    end
  end
  if tampon ~= "" then table.insert(morceaux, pandoc.Str(tampon)) end
  return morceaux, modifie
end

return {
  {
    Str = function(el)
      local t = sans_emoji(el.text)
      if t == "" then return {} end
      local morceaux, modifie = decouper(t)
      if modifie then return morceaux end
      if t ~= el.text then return pandoc.Str(t) end
    end,
    Div = function(el)
      if el.attributes.title then
        el.attributes.title = sans_emoji(el.attributes.title)
        return el
      end
    end
  }
}
