# ==============================================================================
# Embase Search Syntax (Elsevier)
# Conceptual Block Assembly in R (for manual execution in Embase Advanced Search)
# Date: November 15, 2026
# ==============================================================================

# BLOQUE 1: Población / Fuente de datos (Estadísticas vitales y registros de mortalidad)
block_1_population_embase <- paste(
  "('vital statistics'/exp OR 'death certificate'/exp OR",
  "'cause of death'/exp OR 'mortality'/exp OR",
  "'register'/de OR 'vital statistics':ti,ab,kw OR",
  "'registration of vital statistics':ti,ab,kw OR",
  "'vital registration':ti,ab,kw OR 'civil registration':ti,ab,kw OR",
  "crvs:ti,ab,kw OR 'population register*':ti,ab,kw OR",
  "'death regist*':ti,ab,kw OR 'death certificat*':ti,ab,kw OR",
  "'death record*':ti,ab,kw OR 'mortality database*':ti,ab,kw OR",
  "'mortality data':ti,ab,kw OR 'mortality registr*':ti,ab,kw OR",
  "'cause of death':ti,ab,kw OR 'causes of death':ti,ab,kw OR",
  "'death cause*':ti,ab,kw OR 'underlying cause*':ti,ab,kw OR",
  "'national mortality':ti,ab,kw OR",
  "'international classification of diseases'/exp OR",
  "'icd-9':ti,ab,kw OR 'icd-10':ti,ab,kw OR 'icd-11':ti,ab,kw OR",
  "'clinical coding'/exp OR 'medical coding':ti,ab,kw OR",
  "'health information system*':ti,ab,kw)"
)

# BLOQUE 2: Fenómeno de estudio (Códigos basura y causas de muerte mal definidas)
block_2_garbage_codes_embase <- paste(
  "('diagnostic error'/exp OR 'garbage code*':ti,ab,kw OR",
  "'garbage coding':ti,ab,kw OR 'garbage cause*':ti,ab,kw OR",
  "'garbage categor*':ti,ab,kw OR 'garbage diagnos*':ti,ab,kw OR",
  "'ill-defined cause*':ti,ab,kw OR 'ill defined cause*':ti,ab,kw OR",
  "'ill-defined death*':ti,ab,kw OR 'poorly defined cause*':ti,ab,kw OR",
  "'unspecified cause*':ti,ab,kw OR 'nonspecific cause*':ti,ab,kw OR",
  "'non-specific cause*':ti,ab,kw OR 'unspecific cause*':ti,ab,kw OR",
  "'undetermined cause*':ti,ab,kw OR 'unknown cause of death':ti,ab,kw OR",
  "'vague code*':ti,ab,kw OR 'cause of death coding':ti,ab,kw OR",
  "'cause of death assignment':ti,ab,kw OR",
  "'underlying cause assignment':ti,ab,kw OR",
  "'death certification':ti,ab,kw OR 'diagnostic inaccuracy':ti,ab,kw OR",
  "'diagnostic error*':ti,ab,kw OR misclassif*:ti,ab,kw OR",
  "miscod*:ti,ab,kw OR misattribut*:ti,ab,kw OR miscertif*:ti,ab,kw OR",
  "'unspecified site':ti,ab,kw OR 'intermediate cause*':ti,ab,kw OR",
  "'immediate cause*':ti,ab,kw OR 'mode of dying':ti,ab,kw OR",
  "'mechanism of death':ti,ab,kw OR 'causas mal definidas':ti,ab,kw OR",
  "'codigos basura':ti,ab,kw OR 'codigos lixo':ti,ab,kw OR",
  "'codigos garbage':ti,ab,kw OR 'r00-r99':ti,ab,kw OR 'r-codes':ti,ab,kw)"
)

# BLOQUE 3: Métodos analíticos, estadísticos y computacionales
block_3_methods_embase <- paste(
  "('algorithm'/exp OR 'statistical model'/exp OR",
  "'machine learning'/exp OR 'artificial intelligence'/exp OR",
  "'bayes theorem'/exp OR 'computer simulation'/exp OR",
  "'life table'/exp OR 'data mining'/exp OR",
  "'medical record linkage'/exp OR 'autopsy'/exp OR",
  "'hospital discharge'/exp OR 'decision tree'/exp OR",
  "'random forest'/exp OR 'demography'/exp OR",
  "'spatiotemporal analysis'/exp OR 'global burden of disease'/exp OR",
  "redistribut*:ti,ab,kw OR reallocat*:ti,ab,kw OR",
  "reassign*:ti,ab,kw OR reclassif*:ti,ab,kw OR recod*:ti,ab,kw OR",
  "'correction method*':ti,ab,kw OR 'corrective technique*':ti,ab,kw OR",
  "'correction factor*':ti,ab,kw OR 'data cleaning':ti,ab,kw OR",
  "'proportional redistribution':ti,ab,kw OR",
  "'proportional distribution':ti,ab,kw OR",
  "'fractional algorithm*':ti,ab,kw OR 'fractional logit':ti,ab,kw OR",
  "'multiple causes of death':ti,ab,kw OR",
  "'multiple cause of death':ti,ab,kw OR 'multiple cause*':ti,ab,kw OR",
  "mcod:ti,ab,kw OR bayesian:ti,ab,kw OR 'empirical bayes':ti,ab,kw OR",
  "multinomial:ti,ab,kw OR 'machine learning':ti,ab,kw OR",
  "'gradient boosting':ti,ab,kw OR xgboost:ti,ab,kw OR",
  "'deep learning':ti,ab,kw OR 'neural network*':ti,ab,kw OR",
  "imput*:ti,ab,kw OR 'record linkage':ti,ab,kw OR",
  "'verbal autops*':ti,ab,kw OR anaconda:ti,ab,kw OR",
  "'coarsened exact matching':ti,ab,kw OR cem:ti,ab,kw OR",
  "microsimulat*:ti,ab,kw OR 'micro-simulation*':ti,ab,kw OR",
  "'agent-based':ti,ab,kw OR 'discrete event simulation':ti,ab,kw OR",
  "'synthetic population*':ti,ab,kw OR codem:ti,ab,kw OR",
  "codcorrect:ti,ab,kw OR 'cause of death ensemble model*':ti,ab,kw OR",
  "'brass technique':ti,ab,kw OR 'brass technic':ti,ab,kw OR",
  "'reverse survival':ti,ab,kw OR 'stable population':ti,ab,kw OR",
  "'demographic analys*':ti,ab,kw OR 'probabilistic model*':ti,ab,kw OR",
  "spatiotemporal:ti,ab,kw OR 'spatio-temporal':ti,ab,kw OR",
  "'spatial regression':ti,ab,kw OR 'global burden of disease':ti,ab,kw OR",
  "gbd:ti,ab,kw OR interva:ti,ab,kw OR insilicova:ti,ab,kw OR",
  "smartva:ti,ab,kw OR 'tariff method':ti,ab,kw OR",
  "'bridge coding':ti,ab,kw OR 'comparability ratio*':ti,ab,kw OR",
  "'iris software':ti,ab,kw OR 'automated coding':ti,ab,kw OR",
  "'automated classification':ti,ab,kw OR 'small area estimation':ti,ab,kw)"
)

# ENSAMBLAJE FINAL DE LA ECUACIÓN DE BÚSQUEDA
full_embase_query <- paste(
  block_1_population_embase,
  "AND",
  block_2_garbage_codes_embase,
  "AND",
  block_3_methods_embase
)

# 1. Imprimir la cadena limpia en consola (sin comillas externas ni saltos de línea)
cat("\n--- COPIAR DESDE AQUÍ PARA EMBASE ---\n\n")
cat(full_embase_query, "\n")
cat("\n--- HASTA AQUÍ ---\n\n")

# 2. Guardar la sintaxis exacta como respaldo reproducible (audit trail)
writeLines(
  full_embase_query, 
  con = "embase_search_syntax_2026-11-15.txt"
)

# 3. (Opcional) Copiar directamente al portapapeles en Windows para hacer Ctrl+V en Embase
writeClipboard(full_embase_query)