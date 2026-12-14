# ==============================================================================
# Multi-Database Search Syntax Assembly (Scopus, Web of Science, LILACS, SciELO)
# Conceptual Block Assembly in R (for manual execution in Advanced Search UIs)
# Date: November 15, 2026
# ==============================================================================


# ==============================================================================
# 1. SCOPUS (Elsevier) — Campo: TITLE-ABS-KEY
# ==============================================================================
scopus_b1_population <- paste(
  'TITLE-ABS-KEY("vital statistics" OR "registration of vital statistics" OR',
  '"vital registration" OR "civil registration" OR CRVS OR',
  '"population register*" OR "death regist*" OR "death certificat*" OR',
  '"death record*" OR "cause of death" OR "causes of death" OR',
  '"death cause*" OR "underlying cause*" OR "death rate*" OR',
  '"population surveillance" OR "public health surveillance" OR',
  '"international classification of disease*" OR ICD-9 OR ICD-10 OR ICD-11 OR',
  '"clinical coding" OR "medical coding" OR "health information system*" OR mortality)'
)

scopus_b2_garbage <- paste(
  'TITLE-ABS-KEY("garbage code*" OR "garbage cause*" OR "garbage categor*" OR',
  '"garbage diagnos*" OR "poorly defined cause*" OR "causas mal definidas" OR',
  '"codigos basura" OR "codigos lixo" OR "codigos garbage" OR R00-R99 OR',
  'ill-defined OR "unknown cause*" OR "unspecified cause*" OR',
  '"nonspecific cause*" OR "non-specific cause*" OR "unspecific cause*" OR',
  '"undetermined cause*" OR "vague code*" OR "cause of death assignment" OR',
  '"underlying cause assignment" OR misclassif* OR miscod* OR',
  'misattribut* OR miscertif*)'
)

scopus_b3_methods <- paste(
  'TITLE-ABS-KEY("statistical model*" OR "statistical data interpretation" OR',
  '"Bayes theorem" OR "spatiotemporal analysis" OR "medical record linkage" OR',
  'autopsy OR "patient discharge" OR "artificial intelligence" OR',
  '"decision tree*" OR "data mining" OR "random forest*" OR "life table*" OR',
  'demography OR algorithm* OR "computer simulation" OR',
  '"proportional redistribution" OR "proportional distribution" OR',
  '"fractional algorithm*" OR "Brass technique" OR "Brass technic" OR',
  '"reverse survival" OR "stable population" OR "demographic analys*" OR',
  '"probabilistic model*" OR bayesian OR "empirical bayes" OR',
  'spatiotemporal OR spatio-temporal OR "spatial regression" OR imput* OR',
  'CODEm OR CoDCorrect OR "cause of death ensemble model*" OR',
  '"coarsened exact matching" OR reallocat* OR reassign* OR recod* OR',
  '"multiple cause*" OR linkage OR "verbal autops*" OR "hospital discharge" OR',
  '"discharge record*" OR "discharge data" OR "machine learning" OR',
  '"gradient boosting" OR "deep learning" OR "neural network*" OR',
  'microsimulat* OR micro-simulation* OR agent-based OR',
  '"synthetic population*" OR "global burden of disease" OR GBD OR',
  'InterVA OR InSilicoVA OR SmartVA OR "tariff method" OR "bridge coding" OR',
  '"comparability ratio*" OR "IRIS software" OR "automated coding" OR',
  '"automated classification" OR "small area estimation" OR',
  '"correction factor*" OR redistribut* OR reclassif*)'
)

full_scopus_query <- paste(
  scopus_b1_population, "AND",
  scopus_b2_garbage, "AND",
  scopus_b3_methods
)


# ==============================================================================
# 2. WEB OF SCIENCE (Core Collection) — Campo: TS= (Topic)
# ==============================================================================
# Dado que los términos internos son idénticos a Scopus, reutilizamos la estructura
# cambiando el prefijo de campo TITLE-ABS-KEY(...) por TS=(...)
wos_b1_population <- sub("^TITLE-ABS-KEY", "TS=", scopus_b1_population)
wos_b2_garbage    <- sub("^TITLE-ABS-KEY", "TS=", scopus_b2_garbage)
wos_b3_methods    <- sub("^TITLE-ABS-KEY", "TS=", scopus_b3_methods)

full_wos_query <- paste(
  wos_b1_population, "AND",
  wos_b2_garbage, "AND",
  wos_b3_methods
)


# ==============================================================================
# 3. LILACS / BVS (Trilingüe: EN / ES / PT) — Campo: tw: (Text Word)
# ==============================================================================
lilacs_b1_population <- paste(
  '(tw:("vital statistics" OR "estadisticas vitales" OR "estatisticas vitais" OR',
  '"cause of death" OR "causas de muerte" OR "causas de morte" OR',
  '"death certificate*" OR "certificados de defuncion" OR "declaracao de obito" OR',
  'CRVS OR mortality OR mortalidad OR mortalidade))'
)

lilacs_b2_garbage <- paste(
  '(tw:("garbage code*" OR "codigos basura" OR "codigos lixo" OR',
  '"codigos garbage" OR "ill-defined" OR "mal definidas" OR "mal definidos" OR',
  '"R00-R99" OR "unspecified cause*" OR "causas no especificadas" OR',
  '"causas nao especificadas"))'
)

lilacs_b3_methods <- paste(
  '(tw:(redistribut* OR redistribucion OR redistribuicao OR reclassif* OR',
  'reclasificacion OR reclassificacao OR imput* OR algorithm* OR algoritmo* OR',
  '"machine learning" OR "aprendizaje automatico" OR "aprendizado de maquina" OR',
  '"artificial intelligence" OR "inteligencia artificial" OR',
  '"proportional distribution" OR "distribucion proporcional" OR',
  '"multiple cause*" OR "causas multiples" OR "causas multiplas"))'
)

full_lilacs_query <- paste(
  lilacs_b1_population, "AND",
  lilacs_b2_garbage, "AND",
  lilacs_b3_methods
)


# ==============================================================================
# 4. SCIELO (Trilingüe: EN / ES / PT) — Campo: Todos los índices
# ==============================================================================
scielo_b1_population <- paste(
  '("vital statistics" OR "estadisticas vitales" OR "estatisticas vitais" OR',
  '"cause of death" OR "causas de muerte" OR "causas de morte" OR',
  '"mortality" OR "mortalidad" OR "mortalidade" OR',
  '"death certificate*" OR "certificados de defuncion" OR "declaracao de obito")'
)

scielo_b2_garbage <- paste(
  '("garbage code*" OR "codigos basura" OR "codigos lixo" OR',
  '"codigos garbage" OR "ill-defined" OR "mal definidas" OR "mal definidos" OR',
  '"unspecified cause*" OR "causas no especificadas" OR',
  '"causas nao especificadas" OR R00-R99)'
)

scielo_b3_methods <- paste(
  '(redistribut* OR redistribucion OR redistribuicao OR reclassif* OR',
  'reclasificacion OR reclassificacao OR imput* OR algorithm* OR algoritmo* OR',
  '"machine learning" OR "aprendizaje automatico" OR "aprendizado de maquina" OR',
  '"proportional distribution" OR "distribucion proporcional")'
)

full_scielo_query <- paste(
  scielo_b1_population, "AND",
  scielo_b2_garbage, "AND",
  scielo_b3_methods
)


# ==============================================================================
# 5. EXPORTACIÓN DE ARCHIVOS DE AUDITORÍA (AUDIT TRAIL) E IMPRESIÓN LIMPIA
# ==============================================================================
fecha_busqueda <- "2026-11-15"

estrategias <- list(
  Scopus = full_scopus_query,
  WoS    = full_wos_query,
  LILACS = full_lilacs_query,
  SciELO = full_scielo_query
)

# Guardar cada sintaxis en su propio archivo .txt e imprimir en consola
for (db_nombre in names(estrategias)) {
  archivo <- paste0(tolower(db_nombre), "_search_syntax_", fecha_busqueda, ".txt")
  writeLines(estrategias[[db_nombre]], con = archivo)
  
  cat("\n====================================================================\n")
  cat("SINTAXIS PARA:", db_nombre, "| Archivo guardado:", archivo, "\n")
  cat("====================================================================\n")
  cat(estrategias[[db_nombre]], "\n")
}