# 1. Instalar y cargar paquetes necesarios (ejecuta install.packages solo la primera vez)
# install.packages(c("synthesisr", "dplyr"))
library(synthesisr)
library(dplyr)

# 2. Listar todos los archivos .ris y .txt en tu carpeta de descargas
ruta_carpeta <- "C:/Users/gfguevara/OneDrive - UNIVERSIDAD DR. JOSE MATIAS DELGADO/Documentos/PhD/Tesis/Protocolo/Protocol/Busqueda" # Cambia esto por el nombre o ruta de tu carpeta
archivos <- list.files(
  path = ruta_carpeta, 
  pattern = "\\.(ris|txt)$", 
  full.names = TRUE
)

# 3. Leer e integrar todas las bases de datos en un solo data.frame
# Nota: read_refs() detecta automáticamente si cada archivo es RIS o MEDLINE (PubMed)
registros_crudos <- read_refs(
  filename = archivos,
  return_df = TRUE
)

cat("Total de registros importados (con duplicados):", nrow(registros_crudos), "\n")

# 4. Limpieza previa de DOI y Títulos para maximizar la detección de duplicados
registros_limpios <- registros_crudos %>%
  mutate(
    # Normalizar DOI (minúsculas, sin espacios ni prefijos https://doi.org/)
    doi_clean = tolower(trimws(doi)),
    doi_clean = gsub("^https?://(dx\\.)?doi\\.org/", "", doi_clean),
    doi_clean = ifelse(doi_clean == "" | is.na(doi_clean), NA, doi_clean),
    
    # Normalizar Título (minúsculas, sin signos de puntuación ni espacios dobles)
    title_clean = tolower(title),
    title_clean = gsub("[[:punct:]]", " ", title_clean),
    title_clean = gsub("\\s+", " ", trimws(title_clean))
  )

# 5. PASO 1 DE DESDUPLICACIÓN: Coincidencia exacta por DOI
# Los registros sin DOI (NA) se conservan intactos para evaluarlos en el paso 2
sin_duplicados_doi <- deduplicate(
  data = registros_limpios,
  match_by = "doi_clean",
  method = "exact"
)

cat("Registros tras eliminar duplicados exactos por DOI:", nrow(sin_duplicados_doi), "\n")

# ==============================================================================
# PASO 6 MODIFICADO: AUDITORÍA DE DUPLICADOS POR TÍTULO ANTES DE ELIMINAR
# ==============================================================================

# 6A. Identificar grupos de duplicados sin borrarlos todavía
# Devuelve un vector numérico donde los registros con el mismo número son duplicados
grupos_duplicados <- find_duplicates(
  data = sin_duplicados_doi$title_clean,
  method = "string_osa",
  threshold = 0.15
)

# 6B. Crear una tabla de inspección solo con los registros marcados como duplicados
auditoria_duplicados <- sin_duplicados_doi %>%
  mutate(grupo_id = grupos_duplicados) %>%
  group_by(grupo_id) %>%
  filter(n() > 1) %>% # Quédate solo con los grupos que tienen 2 o más coincidencias
  arrange(grupo_id) %>%
  select(grupo_id, title, author, year, journal, doi, filename) %>%
  mutate(across(where(is.list), ~ sapply(., paste, collapse = "; ")))

# Ver la tabla interactiva en RStudio para revisar posibles falsos positivos
View(auditoria_duplicados)

# (Opcional) Guardar la auditoría en CSV por si deseas revisarla con calma en Excel
write.csv(auditoria_duplicados, "auditoria_duplicados_titulo.csv", row.names = FALSE)

# 6C. Una vez verificado que son duplicados reales, extraer los registros únicos
# Esta función conserva un solo representante de cada grupo_id
registros_unicos <- extract_unique_references(
  data = sin_duplicados_doi,
  matches = grupos_duplicados
)

cat("Total de registros únicos finales para cribado:", nrow(registros_unicos), "\n")

# ==============================================================================
# RESUMEN DE CONTEOS PARA EL DIAGRAMA PRISMA-ScR Y EXPORTACIÓN FINAL
# ==============================================================================

# 1. Desglose exacto de registros identificados por cada archivo/base de datos
conteo_por_base <- registros_crudos %>%
  count(filename, name = "registros_identificados")

print(conteo_por_base)

# 2. Cifras globales para la caja de "Identificación" de PRISMA-ScR
total_identificados <- nrow(registros_crudos)
eliminados_por_doi  <- nrow(registros_crudos) - nrow(sin_duplicados_doi)
eliminados_por_tit  <- nrow(sin_duplicados_doi) - nrow(registros_unicos)
total_duplicados    <- eliminados_por_doi + eliminados_por_tit

cat("\n--- MÉTRICAS PRISMA-ScR ---\n")
cat("Total registros identificados en bases de datos:", total_identificados, "\n")
cat("Duplicados eliminados (DOI exacto):", eliminados_por_doi, "\n")
cat("Duplicados eliminados (Título difuso):", eliminados_por_tit, "\n")
cat("Total duplicados removidos:", total_duplicados, "\n")
cat("Registros únicos para cribado (Title/Abstract):", nrow(registros_unicos), "\n")

# 3. Exportar el corpus limpio final (3,728 registros) a .ris
registros_exportar <- registros_unicos %>%
  select(-doi_clean, -title_clean)

write_refs(
  x = registros_exportar,
  format = "ris",
  file = "corpus_desduplicado_3728_2026-11-15.ris"
)