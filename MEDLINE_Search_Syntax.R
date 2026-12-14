# ==============================================================================
# FASE 1: CONSTRUCCIÓN DE LA ESTRATEGIA DE BÚSQUEDA (BLOQUES CONCEPTUALES)
# ==============================================================================
# La función paste() une múltiples cadenas de texto separadas por comas en un 
# solo párrafo continuo (separado por espacios por defecto).
# Dentro de las comillas se usa sintaxis booleana de PubMed:
# - [Mesh]: Busca términos estandarizados en el tesauro médico de PubMed.
# - [Mesh:NoExp]: Busca el término MeSH exacto sin incluir subcategorías.
# - [tiab]: Busca palabras clave únicamente en el Título y el Resumen (Title/Abstract).
# - *: Comodín de truncamiento (ej. "certificate*" busca certificate y certificates).
# - OR: Amplía la búsqueda (basta con que aparezca uno de los términos).

# BLOQUE 1: Población / Fuente de datos (Estadísticas vitales y registros de mortalidad)
block_1_population <- paste(
  '("Vital Statistics"[Mesh] OR "Death Certificates"[Mesh] OR',
  '"Cause of Death"[Mesh] OR "Mortality"[Mesh] OR',
  '"Registries"[Mesh:NoExp] OR "vital statistics"[tiab] OR',
  '"vital registration"[tiab] OR "civil registration"[tiab] OR',
  '"CRVS"[tiab] OR "death registration"[tiab] OR',
  '"death certificate*"[tiab] OR "death record*"[tiab] OR',
  '"mortality database*"[tiab] OR "mortality data"[tiab] OR',
  '"mortality registry"[tiab] OR "mortality registries"[tiab] OR',
  '"cause of death"[tiab] OR "causes of death"[tiab] OR',
  '"national mortality"[tiab])'
)
# -> Resultado: Una variable de texto (character string) con todos los términos del Bloque 1.

# BLOQUE 2: Fenómeno de estudio (Códigos basura y causas de muerte mal definidas)
block_2_garbage_codes <- paste(
  '("garbage code*"[tiab] OR "garbage coding"[tiab] OR',
  '"ill-defined cause*"[tiab] OR "ill defined cause*"[tiab] OR',
  '"ill-defined death*"[tiab] OR "unspecified cause*"[tiab] OR',
  '"undetermined cause*"[tiab] OR "unknown cause of death"[tiab] OR',
  '"underlying cause of death"[tiab] OR "cause of death coding"[tiab] OR',
  '"death certification"[tiab] OR "diagnostic inaccuracy"[tiab] OR',
  '"diagnostic error*"[tiab] OR "misclassification"[tiab] OR',
  '"unspecified site"[tiab] OR "intermediate cause*"[tiab] OR',
  '"immediate cause*"[tiab] OR "mode of dying"[tiab] OR',
  '"mechanism of death"[tiab] OR "causas mal definidas"[tiab] OR',
  '"codigos basura"[tiab] OR "codigos lixo"[tiab] OR',
  '"R00-R99"[tiab] OR "R-codes"[tiab] OR "Diagnostic Errors"[Mesh] OR',
  '"International Classification of Diseases"[Mesh])'
)
# -> Resultado: Una variable de texto con todos los términos del Bloque 2 (en inglés, español y portugués).

# BLOQUE 3: Métodos analíticos (Algoritmos, redistribución, machine learning, etc.)
block_3_methods <- paste(
  '("Algorithms"[Mesh] OR "Models, Statistical"[Mesh] OR',
  '"Machine Learning"[Mesh] OR "Artificial Intelligence"[Mesh] OR',
  '"Bayes Theorem"[Mesh] OR "Computer Simulation"[Mesh] OR',
  '"Life Tables"[Mesh] OR "Data Mining"[Mesh] OR',
  '"redistribution"[tiab] OR "reallocation"[tiab] OR',
  '"reclassification"[tiab] OR "correction method*"[tiab] OR',
  '"corrective technique*"[tiab] OR "data cleaning"[tiab] OR',
  '"proportional redistribution"[tiab] OR',
  '"multiple causes of death"[tiab] OR "multiple cause of death"[tiab] OR',
  '"MCoD"[tiab] OR "Bayesian"[tiab] OR "multinomial"[tiab] OR',
  '"fractional logit"[tiab] OR "machine learning"[tiab] OR',
  '"random forest"[tiab] OR "XGBoost"[tiab] OR "deep learning"[tiab] OR',
  '"neural network*"[tiab] OR "imputation"[tiab] OR',
  '"record linkage"[tiab] OR "verbal autopsy"[tiab] OR',
  '"ANACONDA"[tiab] OR "Coarsened Exact Matching"[tiab] OR',
  '"CEM"[tiab] OR "microsimulation"[tiab] OR',
  '"agent-based"[tiab] OR "discrete event simulation"[tiab])'
)
# -> Resultado: Una variable de texto con todos los métodos estadísticos/computacionales.

# ENSAMBLAJE FINAL: Une los 3 bloques usando el operador booleano "AND"
# Esto exige que cada artículo encontrado mencione al menos un término de cada bloque.
full_pubmed_query <- paste(
  block_1_population, 
  "AND", 
  block_2_garbage_codes, 
  "AND", 
  block_3_methods
)
# -> Resultado: La ecuación de búsqueda completa lista para enviarse a PubMed.


# ==============================================================================
# FASE 2: PREPARACIÓN DEL ENTORNO EN R
# ==============================================================================
# install.packages(): Descarga e instala la librería desde CRAN en tu disco duro.
# Nota: Una vez instalada, se recomienda comentarla con '#' para no reinstalarla cada vez.
# install.packages("rentrez")

# library(): Carga las funciones de 'rentrez' en la memoria RAM para usarlas en esta sesión.
library(rentrez)


# ==============================================================================
# FASE 3: EJECUCIÓN DE LA BÚSQUEDA EN LA API DE PUBMED
# ==============================================================================
# entrez_search(): Envía la consulta a los servidores del NCBI (PubMed).
# - db = "pubmed": Especifica la base de datos biomédica a consultar.
# - term = full_pubmed_query: Pasa nuestra ecuación ensamblada.
# - use_history = TRUE: Guarda los IDs de los resultados directamente en el servidor 
#   de NCBI (generando un 'web_history') para poder descargar miles de registros sin saturar R.
search_results <- entrez_search(
  db = "pubmed",
  term = full_pubmed_query,
  use_history = TRUE
)
# -> Resultado: Un objeto tipo lista (esearch) que contiene:
#    1) $count: Número total de artículos encontrados.
#    2) $ids: Los primeros 20 identificadores PMID.
#    3) $web_history: Token de sesión en el servidor de PubMed para descargar el lote completo.

# cat(): Imprime texto limpio en la consola de R (sin comillas ni índices).
# Extrae el conteo total ($count) y añade un salto de línea ("\n").
cat(
  "Total records identified in PubMed as of November 15, 2026:", 
  search_results$count, 
  "\n"
)
# -> Resultado en consola: "Total records identified in PubMed as of November 15, 2026: [N]"


# ==============================================================================
# FASE 4: DESCARGA COMPLETA POR LOTES (PAGINACIÓN PARA > 500 REGISTROS)
# ==============================================================================

# 1. Definir el total de registros encontrados y el tamaño de cada lote
total_registros <- search_results$count 
tamano_lote <- 500
archivo_salida <- "pubmed_medline_completo_2026-11-15.txt"

# 2. Si el archivo ya existe de una prueba anterior, lo borramos para empezar limpio
if (file.exists(archivo_salida)) file.remove(archivo_salida)

# 3. Abrir conexión al archivo de texto en modo escritura ("w")
con_archivo <- file(archivo_salida, open = "w", encoding = "UTF-8")

# 4. Bucle para descargar desde el registro 0 hasta el 2146 en saltos de 500
# Nota: La API de NCBI empieza a contar desde el índice 0 (retstart = 0)
for (inicio in seq(0, total_registros - 1, by = tamano_lote)) {
  
  # Mostrar progreso en la consola
  fin <- min(inicio + tamano_lote, total_registros)
  cat("Descargando registros del", inicio + 1, "al", fin, "de", total_registros, "...\n")
  
  # Descargar el lote actual usando retstart
  lote_actual <- entrez_fetch(
    db = "pubmed",
    web_history = search_results$web_history,
    rettype = "medline",
    retmode = "text",
    retstart = inicio,
    retmax = tamano_lote
  )
  
  # Escribir el lote directamente en el archivo
  writeLines(lote_actual, con = con_archivo)
  
  # Pausa obligatoria de 0.5 segundos para respetar el límite de 3 peticiones/seg de NCBI
  Sys.sleep(0.5)
}

# 5. Cerrar la conexión del archivo al terminar
close(con_archivo)
cat("¡Descarga finalizada! Archivo guardado como:", archivo_salida, "\n")