###############################################################################
#  Deduplicación de registros bibliográficos – Scoping review "Garbage codes"
#  Bases: PubMed/MEDLINE, Embase, Scopus, Web of Science, LILACS, SciELO
#
#  Flujo:
#   1. Importar las exportaciones de cada base (RIS, NBIB, BibTeX, CSV/TXT)
#   2. Armonizar y normalizar campos (DOI, PMID, título, año, autor, páginas)
#   3. Emparejar duplicados por reglas jerárquicas:
#        R1 DOI idéntico · R2 PMID idéntico · R3 título normalizado + año
#        R4 año + volumen + página inicial + apellido del primer autor
#        R5 título difuso (similitud alta = automático; media = revisión manual)
#   4. Revisión manual de los pares dudosos (CSV que se completa en Excel)
#   5. Agrupar duplicados (componentes de un grafo), fusionar y conservar
#      un registro por grupo
#   6. Exportar registros únicos (RIS/CSV/RDS) + auditoría + cifras PRISMA
#
#  Uso: edite SOLO la sección "0. CONFIGURACIÓN" y ejecute todo el script
#  (Ctrl+Shift+Enter en RStudio). Los archivos de revisión usan ";" como
#  separador para que Excel en español los abra en columnas. Se ejecuta dos veces:
#    - 1.ª vez: genera 03_revision/pares_para_revision_PENDIENTE.csv
#    - complete la columna "decision" (D = duplicado, N = no duplicado),
#      guárdelo como 03_revision/pares_para_revision_DECIDIDO.csv
#    - 2.ª vez: aplica sus decisiones y produce los archivos finales.
###############################################################################

# ---------------------------------------------------------------------------
# 0. CONFIGURACIÓN  (edite aquí)
# ---------------------------------------------------------------------------

# Carpeta con las exportaciones de la búsqueda (use "/" en lugar de "\\")
carpeta_exportaciones <- "C:/Users/gfguevara/OneDrive - UNIVERSIDAD DR. JOSE MATIAS DELGADO/Documentos/PhD/Tesis/Proyecto 2026/Protocol/Research_Results"

# Carpeta donde se guardarán las salidas (02_salidas/ y 03_revision/).
# Se crea si no existe. Está junto a Research_Results, no dentro, para no
# mezclar los archivos originales con los generados.
dir_proyecto <- "C:/Users/gfguevara/OneDrive - UNIVERSIDAD DR. JOSE MATIAS DELGADO/Documentos/PhD/Tesis/Proyecto 2026/Protocol/Deduplicacion"

# Un archivo o varios por base. Windows oculta las extensiones: los
# archivos "Research Information Systems" son .ris y el de PubMed
# ("Documento de texto") es .txt.
# 'encoding': "UTF-8" por defecto; si ve caracteres tipo "Ã©" en LILACS o
# SciELO, cambie esa base a "latin1".
ruta <- function(...) file.path(carpeta_exportaciones, c(...))
bases <- list(
  PubMed  = list(archivos = ruta("pubmed-Garbage-set.txt"),            encoding = "UTF-8"),
  Embase  = list(archivos = ruta("Embase_Garbage.ris",
                                 "Embase_Garbage_Trials.ris"),         encoding = "UTF-8"),
  Scopus  = list(archivos = ruta("Scopus_Garbage.ris"),                encoding = "UTF-8"),
  WoS     = list(archivos = ruta("WoS_Garbage_001_1000.ris",
                                 "WoS_Garbage_1001_2000.ris",
                                 "WoS_Garbage_2001_2785.ris"),         encoding = "UTF-8"),
  LILACS  = list(archivos = ruta("Lilacs_Garbage.ris"),                encoding = "UTF-8"),
  SciELO  = list(archivos = ruta("Scielo_Garbage.ris"),                encoding = "UTF-8")
)

# Resultados (hits) anotados en la tabla de auditoría PRISMA-S, para
# comprobar que la importación no perdió registros. Use NA si no los tiene.
hits_esperados <- c(PubMed = 2157, Embase = 1771, Scopus = 2256,
                    WoS = 2785, LILACS = 1998, SciELO = 78)

# Web of Science: la exportación se hizo desde "Todas las bases de datos"
# y trae registros de otras colecciones (MEDLINE, SciELO Citation Index,
# ProQuest Dissertations, Grants Index, etc.). Con TRUE se conservan solo
# los de la Core Collection (número de acceso "WOS:"), como dice el
# protocolo; los demás se cuentan aparte para el diagrama PRISMA.
wos_solo_core <- TRUE

# Orden de preferencia del registro que se conserva dentro de cada grupo
# de duplicados (si hay empate en completitud).
prioridad_bases <- c("PubMed", "Embase", "Scopus", "WoS", "LILACS", "SciELO")

# Umbrales de similitud del título (0–1, Jaro-Winkler sobre títulos
# normalizados). Por encima de 'umbral_auto' = duplicado automático;
# entre 'umbral_revision' y 'umbral_auto' = revisión manual.
umbral_auto     <- 0.97
umbral_revision <- 0.88
long_min_titulo <- 30   # títulos más cortos no se emparejan solo por título
# Pares con DOIs distintos y similitud de título menor que este valor se
# descartan automáticamente como NO duplicados (el DOI es más fiable que
# un título parecido). Por encima, van a revisión manual (fe de erratas,
# traducciones de SciELO con DOI propio, etc.).
umbral_doi_distinto <- 0.95

# ---------------------------------------------------------------------------
# 1. PAQUETES
# ---------------------------------------------------------------------------
paquetes <- c("synthesisr", "dplyr", "tidyr", "stringr", "stringi",
              "stringdist", "igraph", "readr", "purrr", "tibble")
faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan)

suppressPackageStartupMessages({
  library(synthesisr); library(dplyr); library(tidyr); library(stringr)
  library(stringi); library(stringdist); library(igraph); library(readr)
  library(purrr); library(tibble)
})

dir.create(dir_proyecto, showWarnings = FALSE, recursive = TRUE)
setwd(dir_proyecto)
dir.create("02_salidas",  showWarnings = FALSE)
dir.create("03_revision", showWarnings = FALSE)
fecha <- format(Sys.Date(), "%Y-%m-%d")

# ---------------------------------------------------------------------------
# 2. IMPORTACIÓN
# ---------------------------------------------------------------------------
# Deja nombres de columna en minúsculas y con "_" (Scopus CSV usa
# "Source title", "PubMed ID", etc.).
limpiar_nombres <- function(df) {
  names(df) <- names(df) |>
    stri_trans_general("Latin-ASCII") |>
    tolower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_replace_all("^_|_$", "")
  df[, !duplicated(names(df)), drop = FALSE]
}

# Algunas columnas llegan como listas (varios autores, varias palabras
# clave): se colapsan a texto separado por "; ".
aplanar <- function(df) {
  df |> mutate(across(where(is.list),
                      ~ vapply(.x, function(v) paste(na.omit(as.character(unlist(v))),
                                                     collapse = "; "), character(1))))
}

importar_base <- function(nombre, cfg) {
  no_existen <- cfg$archivos[!file.exists(cfg$archivos)]
  if (length(no_existen) > 0)
    stop("No encuentro estos archivos de ", nombre, ": ",
         paste(no_existen, collapse = ", "))
  map_dfr(cfg$archivos, function(f) {
    df <- read_refs(f, locale = readr::locale(encoding = cfg$encoding))
    if (is.null(df) || nrow(df) == 0)
      stop("synthesisr no reconoció el formato de ", f,
           ". Pruebe exportando en RIS.")
    df |> as_tibble() |> aplanar() |> limpiar_nombres() |>
      mutate(across(everything(), as.character),
             archivo = basename(f))
  }) |>
    mutate(base = nombre)
}

# id_registro estable: base + archivo + n.º de fila dentro del archivo.
# Así las decisiones manuales siguen valiendo si más adelante añade
# archivos nuevos (p. ej. la actualización de la búsqueda) sin tocar los
# anteriores.
crudo <- imap(bases, ~ importar_base(.y, .x)) |>
  bind_rows() |>
  group_by(base, archivo) |>
  mutate(id_registro = sprintf("%s|%s|%05d", base, archivo, row_number())) |>
  ungroup()

# Control 1: registros importados vs. hits de la búsqueda
control_import <- crudo |> count(base, name = "importados") |>
  mutate(hits_busqueda = hits_esperados[base],
         diferencia    = importados - hits_busqueda)
print(control_import)
if (any(control_import$diferencia != 0, na.rm = TRUE))
  warning("Hay bases cuyo número importado no coincide con los hits: ",
          "revise lotes faltantes o registros mal leídos antes de seguir.")

# Control 2: caracteres mal codificados (mojibake)
mojibake <- crudo |> filter(str_detect(coalesce(.data$title, ""), "Ã|Â|�")) |>
  count(base)
if (nrow(mojibake) > 0) {
  message("Posibles problemas de codificación (cambie 'encoding' a 'latin1'):")
  print(mojibake)
}

# ---------------------------------------------------------------------------
# 3. ARMONIZACIÓN Y NORMALIZACIÓN
# ---------------------------------------------------------------------------
# Devuelve la primera columna existente entre varios nombres posibles,
# porque cada base y cada formato nombra distinto los mismos campos.
tomar <- function(df, candidatos) {
  presentes <- intersect(candidatos, names(df))
  if (length(presentes) == 0) return(rep(NA_character_, nrow(df)))
  out <- df[[presentes[1]]]
  for (p in presentes[-1]) out <- coalesce(na_if(out, ""), df[[p]])
  na_if(str_squish(out), "")
}

norm_doi <- function(x) {
  x |> tolower() |>
    str_extract("10\\.\\d{4,9}/[^\\s;,]+") |>          # primer DOI válido
    str_remove("[\\.\\)\\]]+$")
}

norm_texto <- function(x) {
  x |>
    str_remove_all("<[^>]+>") |>                         # etiquetas HTML
    stri_trans_general("Latin-ASCII") |>                 # quita tildes
    tolower() |>
    str_replace_all("[^a-z0-9 ]", " ") |>
    str_squish()
}

# Embase/WoS/PubMed ponen entre corchetes los títulos traducidos de
# artículos no ingleses ("[Garbage codes in Brazil]."): se quitan los
# corchetes para que no impidan el emparejamiento.
norm_titulo <- function(x) {
  x |> str_replace("^\\s*\\[(.*)\\]\\.?\\s*$", "\\1") |> norm_texto()
}

primer_apellido <- function(autores) {
  a <- autores |> str_split_i("(; | and |\\|)", 1) |>  # primer autor
    str_split_i(",", 1) |>                              # "Apellido, N"
    norm_texto()
  # formato PubMed "Apellido N" sin coma: quitar iniciales finales
  str_remove(a, "( [a-z]{1,3})+$")
}

# Filtro de colecciones de WoS (ver configuración)
crudo <- crudo |>
  mutate(.acceso = tomar(crudo, c("accession_zr", "accession_number", "an", "ut")),
         .coleccion = str_extract(.acceso, "^[A-Z]+"))
wos_por_coleccion <- crudo |> filter(base == "WoS") |> count(coleccion = .coleccion)
print(wos_por_coleccion)
n_wos_otras <- 0L
if (wos_solo_core) {
  quitar <- crudo$base == "WoS" & !coalesce(crudo$.coleccion == "WOS", FALSE)
  n_wos_otras <- sum(quitar)
  write_excel_csv(select(crudo[quitar, ], id_registro, .coleccion, any_of(c("title", "author", "year", "doi"))),
                  "03_revision/wos_otras_colecciones_excluidas.csv")
  crudo <- crudo[!quitar, ]
  message(n_wos_otras, " registros de WoS fuera de la Core Collection se excluyen ",
          "-> 03_revision/wos_otras_colecciones_excluidas.csv")
}
crudo <- select(crudo, -.acceso, -.coleccion)

registros <- crudo |>
  transmute(
    id_registro, base, archivo,
    titulo     = tomar(crudo, c("title", "ti", "article_title", "titulo", "t1")),
    autores    = tomar(crudo, c("author", "authors", "au", "autores", "a1")),
    anio_txt   = tomar(crudo, c("year", "py", "publication_year", "date_published", "date", "ano", "dp")),
    revista    = tomar(crudo, c("journal", "source_title", "source", "so", "t2", "jo", "jf", "revista")),
    volumen    = tomar(crudo, c("volume", "vl")),
    numero     = tomar(crudo, c("issue", "is")),
    pag_ini    = tomar(crudo, c("start_page", "page_start", "sp", "pages", "pg")),
    pag_fin    = tomar(crudo, c("end_page", "page_end", "ep")),
    doi_txt    = tomar(crudo, c("doi", "di", "do", "article_id", "location_id", "lid", "aid")),
    pmid_txt   = tomar(crudo, c("pubmed_id", "pmid", "pm", "pubmedid")),
    resumen    = tomar(crudo, c("abstract", "ab", "n2", "resumen")),
    tipo_doc   = tomar(crudo, c("source_type", "document_type", "type", "ty", "dt")),
    idioma     = tomar(crudo, c("language", "la", "language_of_original_document"))
  ) |>
  mutate(
    anio      = as.integer(str_extract(anio_txt, "(19|20)\\d{2}")),
    doi       = norm_doi(doi_txt),
    pmid      = str_extract(pmid_txt, "\\d{5,9}"),
    titulo_n  = norm_titulo(titulo),
    autor1    = primer_apellido(autores),
    vol_n     = str_extract(volumen, "\\d+"),
    pag_ini_n = str_extract(pag_ini, "[A-Za-z]?\\d+"),   # "e123", "1395"
    n_campos  = rowSums(!is.na(across(c(titulo, autores, anio, revista, volumen,
                                        pag_ini, doi, pmid, resumen))))
  )

# Registros sin título: se revisan a mano (no se pueden emparejar bien)
sin_titulo <- registros |> filter(is.na(titulo_n) | titulo_n == "")
if (nrow(sin_titulo) > 0) {
  write_excel_csv(sin_titulo, "03_revision/registros_sin_titulo.csv")
  message(nrow(sin_titulo), " registros sin título -> 03_revision/registros_sin_titulo.csv")
}

# Completitud de campos clave por base (útil para el informe)
completitud <- registros |>
  group_by(base) |>
  summarise(n = n(),
            con_doi     = mean(!is.na(doi)),
            con_pmid    = mean(!is.na(pmid)),
            con_resumen = mean(!is.na(resumen)),
            con_anio    = mean(!is.na(anio)), .groups = "drop") |>
  mutate(across(starts_with("con_"), ~ round(100 * .x, 1)))
print(completitud)

# ---------------------------------------------------------------------------
# 4. EMPAREJAMIENTO POR REGLAS
# ---------------------------------------------------------------------------
# Pares de registros que comparten exactamente una clave
pares_por_clave <- function(df, clave, regla) {
  df <- df |>
    filter(!is.na(.data[[clave]]), .data[[clave]] != "") |>
    select(id_registro, k = all_of(clave)) |>
    group_by(k) |> filter(n() > 1) |> ungroup()
  vacio <- tibble(id_a = character(), id_b = character(),
                  regla = character(), similitud = numeric())
  if (nrow(df) == 0) return(vacio)
  df |>
    group_by(k) |>
    summarise(pares = list(as.data.frame(t(combn(id_registro, 2)))),
              .groups = "drop") |>
    unnest(pares) |>
    transmute(id_a = V1, id_b = V2, regla = regla, similitud = 1)
}

reg_titulo_largo <- registros |>
  mutate(titulo_anio = if_else(nchar(titulo_n) >= long_min_titulo & !is.na(anio),
                               paste(titulo_n, anio), NA_character_),
         clave_biblio = if_else(!is.na(anio) & !is.na(vol_n) & !is.na(pag_ini_n) &
                                  !is.na(autor1) & autor1 != "",
                                paste(anio, vol_n, tolower(pag_ini_n), autor1, sep = "|"),
                                NA_character_))

pares_exactos <- bind_rows(
  pares_por_clave(reg_titulo_largo, "doi",          "R1_doi"),
  pares_por_clave(reg_titulo_largo, "pmid",         "R2_pmid"),
  pares_por_clave(reg_titulo_largo, "titulo_anio",  "R3_titulo_anio"),
  pares_por_clave(reg_titulo_largo, "clave_biblio", "R4_anio_vol_pag_autor")
)

# R5: títulos difusos. Para no comparar todos contra todos, se compara
# cada año con el mismo año y el siguiente (las bases difieren a veces en
# el año: online-first vs. versión impresa). Los registros sin año se
# comparan contra todos.
pares_difusos <- function(df) {
  df <- df |> filter(nchar(titulo_n) >= long_min_titulo)
  anios <- sort(unique(na.omit(df$anio)))
  comparar <- function(a, b, mismo_bloque) {
    if (nrow(a) == 0 || nrow(b) == 0) return(NULL)
    m <- stringsimmatrix(a$titulo_n, b$titulo_n, method = "jw", p = 0.1)
    idx <- which(m >= umbral_revision, arr.ind = TRUE)
    if (length(idx) == 0) return(NULL)
    out <- tibble(id_a = a$id_registro[idx[, 1]],
                  id_b = b$id_registro[idx[, 2]],
                  similitud = m[idx])
    if (mismo_bloque) out <- filter(out, id_a < id_b)
    out
  }
  res <- map(anios, function(y) {
    a <- filter(df, anio == y)
    bind_rows(comparar(a, a, TRUE), comparar(a, filter(df, anio == y + 1), FALSE))
  })
  sin_anio <- filter(df, is.na(anio))
  res <- c(res, list(comparar(sin_anio, sin_anio, TRUE),
                     comparar(sin_anio, filter(df, !is.na(anio)), FALSE)))
  bind_rows(res) |> mutate(regla = "R5_titulo_difuso")
}

pares_fz <- pares_difusos(registros)

# Ordenar cada par (id_a < id_b) y quedarse con la mejor regla por par
ordenar_par <- function(p) {
  p |> mutate(a = pmin(id_a, id_b), b = pmax(id_a, id_b)) |>
    transmute(id_a = a, id_b = b, regla, similitud)
}
todos_pares <- bind_rows(pares_exactos, pares_fz) |>
  ordenar_par() |>
  filter(id_a != id_b) |>
  arrange(id_a, id_b, regla) |>
  group_by(id_a, id_b) |>
  summarise(reglas = paste(unique(regla), collapse = "+"),
            similitud = max(similitud), .groups = "drop")

# Añadir metadatos de ambos registros para decidir
info <- registros |> select(id_registro, base, titulo, autores, anio, revista,
                            volumen, pag_ini, doi, pmid, tipo_doc)
todos_pares <- todos_pares |>
  left_join(rename_with(info, ~ paste0(.x, "_a")), by = c("id_a" = "id_registro_a")) |>
  left_join(rename_with(info, ~ paste0(.x, "_b")), by = c("id_b" = "id_registro_b"))

# Señales de alarma que impiden aceptar automáticamente un par:
#  - ambos tienen DOI y son distintos (fe de erratas, comentario, preprint)
#  - años distintos sin coincidencia de DOI/PMID
#  - tipos documentales distintos (resumen de congreso vs. artículo)
todos_pares <- todos_pares |>
  mutate(
    conflicto_doi  = !is.na(doi_a) & !is.na(doi_b) & doi_a != doi_b,
    conflicto_anio = !is.na(anio_a) & !is.na(anio_b) & anio_a != anio_b &
                     !str_detect(reglas, "R1|R2"),
    tipo_distinto  = str_detect(paste(tipo_doc_a, tipo_doc_b),
                                regex("conf|congress|abstract|CPAPER|Conference", ignore_case = TRUE)) &
                     coalesce(tipo_doc_a, "") != coalesce(tipo_doc_b, ""),
    automatico = case_when(
      conflicto_doi                               ~ FALSE,
      str_detect(reglas, "R1|R2")                 ~ TRUE,
      conflicto_anio | tipo_distinto              ~ FALSE,
      str_detect(reglas, "R3|R4")                 ~ TRUE,
      similitud >= umbral_auto                    ~ TRUE,
      TRUE                                        ~ FALSE
    )
  )

todos_pares <- todos_pares |>
  mutate(descartado_auto = !automatico & conflicto_doi &
                           !str_detect(reglas, "R3|R4") &
                           similitud < umbral_doi_distinto)

pares_auto   <- filter(todos_pares, automatico)
pares_dudosa <- filter(todos_pares, !automatico, !descartado_auto)

message(nrow(pares_auto), " pares automáticos; ",
        sum(todos_pares$descartado_auto), " descartados por DOI distinto; ",
        nrow(pares_dudosa), " pares para revisión manual.")

# ---------------------------------------------------------------------------
# 5. REVISIÓN MANUAL DE PARES DUDOSOS
# ---------------------------------------------------------------------------
archivo_pend <- "03_revision/pares_para_revision_PENDIENTE.csv"
archivo_dec  <- "03_revision/pares_para_revision_DECIDIDO.csv"

if (nrow(pares_dudosa) > 0) {
  pares_dudosa |>
    arrange(desc(similitud)) |>
    mutate(decision = "", revisor = "", comentario = "") |>
    select(decision, revisor, comentario, similitud, reglas,
           conflicto_doi, conflicto_anio, tipo_distinto,
           base_a, titulo_a, base_b, titulo_b,
           autores_a, autores_b, anio_a, anio_b, revista_a, revista_b,
           volumen_a, volumen_b, pag_ini_a, pag_ini_b, doi_a, doi_b,
           id_a, id_b) |>
    write_excel_csv2(archivo_pend, na = "")
}

leer_decisiones <- function(f) {
  primera <- readLines(f, n = 1, encoding = "UTF-8")
  delim <- if (str_count(primera, ";") > str_count(primera, ",")) ";" else ","
  read_delim(f, delim = delim, col_types = cols(.default = "c"),
             locale = locale(encoding = "UTF-8")) |>
    mutate(decision = toupper(str_trim(decision)))
}

if (file.exists(archivo_dec)) {
  dec <- leer_decisiones(archivo_dec)
  sin_decidir <- sum(!dec$decision %in% c("D", "N"))
  if (sin_decidir > 0)
    warning(sin_decidir, " pares sin decisión válida (D/N): se tratan como NO duplicados.")
  # Pares nuevos no presentes en el archivo decidido (p. ej. tras cambiar umbrales)
  nuevos <- anti_join(pares_dudosa, dec, by = c("id_a", "id_b"))
  if (nrow(nuevos) > 0)
    warning(nrow(nuevos), " pares dudosos no están en el archivo DECIDIDO; ",
            "revise el archivo PENDIENTE nuevo.")
  pares_manual_si <- dec |> filter(decision == "D") |> select(id_a, id_b)
  manual_revisados <- sum(dec$decision %in% c("D", "N"))
} else {
  if (nrow(pares_dudosa) > 0)
    message(">>> Complete ", archivo_pend, " (columna 'decision': D/N), ",
            "guárdelo como ", archivo_dec, " y vuelva a ejecutar el script. ",
            "Mientras tanto, los pares dudosos se tratan como NO duplicados.")
  pares_manual_si  <- tibble(id_a = character(), id_b = character())
  manual_revisados <- 0
}

# ---------------------------------------------------------------------------
# 6. AGRUPACIÓN Y FUSIÓN
# ---------------------------------------------------------------------------
aristas <- bind_rows(select(pares_auto, id_a, id_b), pares_manual_si) |> distinct()

# Correcciones manuales de grupos sospechosos (ver más abajo): dentro de
# cada grupo revisado, los registros con la misma letra en 'subgrupo' son
# el mismo estudio y los de letras distintas son estudios distintos.
archivo_sosp_dec <- "03_revision/grupos_sospechosos_DECIDIDO.csv"
n_vinculos_cortados <- 0L
if (file.exists(archivo_sosp_dec)) {
  primera <- readLines(archivo_sosp_dec, n = 1, encoding = "UTF-8")
  delim <- if (str_count(primera, ";") > str_count(primera, ",")) ";" else ","
  sub_rev <- read_delim(archivo_sosp_dec, delim = delim, col_types = cols(.default = "c"),
                    locale = locale(encoding = "UTF-8")) |>
    transmute(id_registro, grupo_rev = grupo,
              subgrupo = toupper(str_trim(coalesce(subgrupo, "A")))) |>
    filter(!is.na(id_registro), id_registro %in% registros$id_registro)
  clave <- setNames(paste(sub_rev$grupo_rev, sub_rev$subgrupo), sub_rev$id_registro)
  grp   <- setNames(sub_rev$grupo_rev, sub_rev$id_registro)
  # cortar vínculos entre subgrupos distintos del mismo grupo revisado
  cortar <- with(aristas, id_a %in% sub_rev$id_registro & id_b %in% sub_rev$id_registro &
                          grp[id_a] == grp[id_b] & clave[id_a] != clave[id_b])
  n_vinculos_cortados <- sum(cortar)
  aristas <- aristas[!cortar, ]
  # unir explícitamente los registros de un mismo subgrupo
  unir <- sub_rev |> group_by(grupo_rev, subgrupo) |> filter(n() > 1) |>
    summarise(id_a = first(id_registro), id_b = list(id_registro[-1]), .groups = "drop") |>
    unnest(id_b) |> select(id_a, id_b)
  aristas <- bind_rows(aristas, unir) |> distinct()
  message(n_vinculos_cortados, " vínculos cortados según ", archivo_sosp_dec)
}

g <- graph_from_data_frame(aristas, directed = FALSE,
                           vertices = registros["id_registro"])
grupos <- components(g)$membership
registros$grupo <- unname(grupos[registros$id_registro])

# Control: grupos sospechosos. Se marcan los grupos con más de un DOI y
# los que tienen más registros que bases + 1 (p. ej. un DOI de suplemento
# de congreso compartido por varios resúmenes). Los grupos ya revisados en
# el archivo DECIDIDO no se vuelven a marcar.
revisados <- if (exists("sub_rev")) sub_rev$id_registro else character()
grupos_sospechosos <- registros |>
  group_by(grupo) |>
  filter(n() > 1, !all(id_registro %in% revisados)) |>
  summarise(n = n(), n_bases = n_distinct(base),
            n_doi = n_distinct(na.omit(doi)), .groups = "drop") |>
  filter(n > length(bases) + 1 | n_doi > 1)
if (nrow(grupos_sospechosos) > 0) {
  # Un registro por fila. Columna 'subgrupo': deje "A" en los registros que
  # son el mismo estudio y ponga "B", "C"... en los que son otro estudio.
  registros |>
    filter(grupo %in% grupos_sospechosos$grupo) |>
    arrange(grupo, doi, titulo) |>
    transmute(subgrupo = "A", grupo, base, anio, doi, titulo, autores,
              revista, volumen, pag_ini, id_registro) |>
    write_excel_csv2("03_revision/grupos_sospechosos_PENDIENTE.csv", na = "")
  warning(nrow(grupos_sospechosos), " grupos sospechosos -> revise ",
          "03_revision/grupos_sospechosos_PENDIENTE.csv")
}

# Elegir el registro que se conserva: más campos completos, con resumen,
# y según la prioridad de bases. Los campos vacíos se completan con los
# de los duplicados (DOI, PMID, resumen).
registros <- registros |>
  mutate(prio = match(base, prioridad_bases),
         largo_resumen = coalesce(nchar(resumen), 0L)) |>
  group_by(grupo) |>
  arrange(desc(n_campos), desc(largo_resumen > 0), prio, .by_group = TRUE) |>
  mutate(conservado    = row_number() == 1,
         bases_grupo   = paste(sort(unique(base)), collapse = "; "),
         n_bases_grupo = n_distinct(base),
         doi_f     = first(na.omit(doi)),
         pmid_f    = first(na.omit(pmid)),
         resumen_f = resumen[which.max(largo_resumen)]) |>
  ungroup()

unicos <- registros |>
  filter(conservado) |>
  transmute(id_unico = sprintf("U%05d", row_number()),
            id_registro, grupo, bases = bases_grupo, n_bases = n_bases_grupo,
            title = titulo, author = autores, year = anio, journal = revista,
            volume = volumen, issue = numero, pages = pag_ini,
            doi = doi_f, pmid = pmid_f, abstract = resumen_f,
            source_type = tipo_doc, language = idioma)

# ---------------------------------------------------------------------------
# 7. SALIDAS
# ---------------------------------------------------------------------------
# 7a. Registros únicos para el cribado (revtools / Rayyan / Zotero)
write_excel_csv(unicos, sprintf("02_salidas/registros_unicos_%s.csv", fecha), na = "")
saveRDS(unicos, sprintf("02_salidas/registros_unicos_%s.rds", fecha))
# Escritor RIS propio (una línea AU por autor, TY primero) para que
# revtools, Rayyan o Zotero lo lean sin problemas.
escribir_ris <- function(df, archivo) {
  linea <- function(tag, x) if (is.na(x) || x == "") NULL else paste0(tag, "  - ", x)
  bloques <- pmap_chr(df, function(...) {
    r <- list(...)
    ty <- if (str_detect(coalesce(r$source_type, ""),
                         regex("conf|congress|cpaper", ignore_case = TRUE))) "CONF" else "JOUR"
    autores <- str_split(coalesce(r$author, ""), ";\\s*| and ")[[1]]
    paste(c(paste0("TY  - ", ty),
            linea("ID", r$id_unico),
            linea("TI", r$title),
            unlist(lapply(str_trim(autores), function(a) linea("AU", a))),
            linea("PY", r$year), linea("JO", r$journal),
            linea("VL", r$volume), linea("IS", r$issue), linea("SP", r$pages),
            linea("DO", r$doi), linea("AN", r$pmid),
            linea("AB", r$abstract), linea("LA", r$language),
            linea("N1", paste("Bases:", r$bases)),
            "ER  - ", ""), collapse = "\n")
  })
  writeLines(bloques, archivo, useBytes = TRUE)
}
escribir_ris(mutate(unicos, across(everything(), as.character)),
             sprintf("02_salidas/registros_unicos_%s.ris", fecha))

# 7b. Auditoría registro a registro (subir a OSF)
registros |>
  select(id_registro, base, archivo, grupo, conservado, bases_grupo,
         titulo, autores, anio, revista, doi, pmid) |>
  write_excel_csv(sprintf("02_salidas/auditoria_deduplicacion_%s.csv", fecha), na = "")
write_excel_csv(select(todos_pares, -starts_with("tipo_doc")),
                sprintf("02_salidas/todos_los_pares_%s.csv", fecha))

# 7c. Cifras para el diagrama PRISMA-ScR
n_ident <- nrow(registros)
n_unico <- nrow(unicos)
# Registros que quedarían usando solo las reglas automáticas
g_auto <- graph_from_data_frame(distinct(select(pares_auto, id_a, id_b)),
                                directed = FALSE, vertices = registros["id_registro"])
n_tras_auto <- components(g_auto)$no
prisma <- tibble(
  concepto = c(paste0("Registros identificados: ", names(bases)),
               "Registros identificados (total bases de datos)",
               "WoS: registros de otras colecciones eliminados antes del cribado",
               "Duplicados eliminados (total)",
               "  - por reglas automáticas (DOI/PMID/título/biblio)",
               "  - confirmados en revisión manual",
               "Pares revisados manualmente",
               "Registros para cribado de título y resumen"),
  n = c(as.integer(table(factor(registros$base, levels = names(bases)))) +
          ifelse(names(bases) == "WoS", n_wos_otras, 0L),
        n_ident + n_wos_otras,
        n_wos_otras,
        n_ident - n_unico,
        n_ident - n_tras_auto,
        n_tras_auto - n_unico,
        manual_revisados,
        n_unico)
)
print(prisma, n = Inf)
write_excel_csv(prisma, sprintf("02_salidas/cifras_prisma_%s.csv", fecha))

# 7d. Solapamiento entre bases (aporte único de cada base)
solap <- registros |>
  distinct(grupo, base) |>
  mutate(v = 1L) |>
  pivot_wider(names_from = base, values_from = v, values_fill = 0L)
aporte_unico <- map_dfr(names(bases), function(b) {
  if (!b %in% names(solap)) return(tibble(base = b, registros_unicos = 0L, solo_en_esta_base = 0L))
  otras <- setdiff(intersect(names(bases), names(solap)), b)
  tibble(base = b,
         registros_unicos  = sum(solap[[b]]),
         solo_en_esta_base = sum(solap[[b]] == 1 & rowSums(solap[otras]) == 0))
})
matriz_solap <- crossprod(as.matrix(solap[intersect(names(bases), names(solap))]))
print(aporte_unico)
print(matriz_solap)
write_excel_csv(aporte_unico, sprintf("02_salidas/aporte_unico_por_base_%s.csv", fecha))
write.csv(matriz_solap, sprintf("02_salidas/matriz_solapamiento_%s.csv", fecha))

# 7e. Información de sesión para reproducibilidad
writeLines(capture.output(sessionInfo()),
           sprintf("02_salidas/sessionInfo_%s.txt", fecha))

message("Listo: ", n_ident, " registros -> ", n_unico, " únicos (",
        n_ident - n_unico, " duplicados eliminados).")
