-- authors.lua
-- Convierte authors.yml en una sola línea continua de autores con superíndices,
-- compatible con los templates nativos de Pandoc en PDF, Word y HTML.

local function to_plain_string(v)
  if v == nil then return "" end
  return pandoc.utils.stringify(v)
end

function Pandoc(doc)
  local meta = doc.meta
  if meta.author == nil or meta.affiliations == nil then
    return nil
  end

  -- 1. Mapeo de id de afiliación a número
  local aff_number = {}
  local aff_list = {}
  for _, aff in ipairs(meta.affiliations) do
    local id = to_plain_string(aff.id)
    local num = to_plain_string(aff.number)
    aff_number[id] = num
    table.insert(aff_list, aff)
  end

  -- 2. Construir la cadena continua de autores con superíndices
  local author_inlines = pandoc.Inlines({})
  local corresponding_author = nil

  for i, a in ipairs(meta.author) do
    -- Separador entre autores: coma y espacio
    if i > 1 then
      author_inlines:insert(pandoc.Str(","))
      author_inlines:insert(pandoc.Space())
    end

    -- Nombre del autor
    local name = to_plain_string(a.name)
    author_inlines:insert(pandoc.Str(name))

    -- Recoger números de afiliación
    local marks = {}
    if a.affiliations ~= nil then
      for _, r in ipairs(a.affiliations) do
        local ref_id = to_plain_string(r.ref)
        if aff_number[ref_id] then
          table.insert(marks, aff_number[ref_id])
        end
      end
    end

    -- Si es autor de correspondencia, añadir asterisco
    if to_plain_string(a.corresponding) == "true" then
      corresponding_author = a
      table.insert(marks, "*")
    end

    -- Añadir superíndice si tiene afiliaciones
    if #marks > 0 then
      local sup_text = table.concat(marks, ",")
      author_inlines:insert(pandoc.Superscript({ pandoc.Str(sup_text) }))
    end
  end

  -- TRUCO MAESTRO: Envolver todos los autores en un único elemento de MetaList
  -- Así la plantilla de Pandoc no genera bucles de comas vacías
  meta.author = pandoc.MetaList({ pandoc.MetaInlines(author_inlines) })

  -- 3. Construir bloque de afiliaciones y correspondencia (tras el título)
  local aff_inlines = pandoc.Inlines({})
  for i, aff in ipairs(aff_list) do
    if i > 1 then aff_inlines:insert(pandoc.LineBreak()) end
    aff_inlines:insert(pandoc.Superscript({ pandoc.Str(to_plain_string(aff.number)) }))
    aff_inlines:insert(pandoc.Space())
    aff_inlines:insert(pandoc.Str(
      to_plain_string(aff.name) .. ", " .. to_plain_string(aff.city) .. ", " .. to_plain_string(aff.country) .. "."
    ))
  end

  if corresponding_author ~= nil and to_plain_string(corresponding_author.email) ~= "" then
    aff_inlines:insert(pandoc.LineBreak())
    aff_inlines:insert(pandoc.Superscript({ pandoc.Str("*") }))
    aff_inlines:insert(pandoc.Space())
    aff_inlines:insert(pandoc.Str(
      "Corresponding author: " .. to_plain_string(corresponding_author.name) .. " (" ..
      to_plain_string(corresponding_author.email) .. ")."
    ))
  end

  local aff_block = pandoc.Para(aff_inlines)
  local blocks = pandoc.List({ aff_block })

  if FORMAT:match("latex") then
    blocks = pandoc.List({
      pandoc.RawBlock("latex", "\\begingroup\\footnotesize"),
      aff_block,
      pandoc.RawBlock("latex", "\\endgroup"),
    })
  end

  local new_blocks = pandoc.List()
  new_blocks:extend(blocks)
  new_blocks:extend(doc.blocks)

  return pandoc.Pandoc(new_blocks, meta)
end