###############################################################################
#  Cribado de títulos y resúmenes con revtools – Scoping review "Garbage codes"
#
#  Según el protocolo (sección 3.2):
#   - Piloto con 50 registros al azar para calibrar a los dos revisores.
#   - Cribado completo por duplicado e independiente (dos revisores).
#   - LDA (screen_topics) solo como apoyo exploratorio, nunca para excluir.
#   - Desacuerdos: consenso o tercer revisor.
#
#  CÓMO SE USA: NO ejecute todo el script de una vez. Ejecute cada PASO por
#  separado: seleccione sus líneas y pulse Ctrl+Enter.
#  Cada revisor usa este mismo script en su computadora, en la misma carpeta
#  compartida (OneDrive), cambiando solo 'revisor' en la configuración.
###############################################################################

# ---------------------------------------------------------------------------
# 0. CONFIGURACIÓN  (edite aquí)
# ---------------------------------------------------------------------------
dir_proyecto <- "C:/Users/gfguevara/OneDrive - UNIVERSIDAD DR. JOSE MATIAS DELGADO/Documentos/PhD/Tesis/Proyecto 2026/Protocol/Deduplicacion"

revisor   <- "GG"            # iniciales de quien criba EN ESTA computadora
revisores <- c("GG", "AR")   # iniciales de los dos revisores

semilla  <- 20261212         # fija la muestra del piloto (no la cambie después)
n_piloto <- 50
umbral_kappa_piloto <- 0.60  # ajústelo a lo que diga su Apéndice IV

# ---------------------------------------------------------------------------
# PASO 1. Instalar y cargar paquetes (solo la primera vez instala)
# ---------------------------------------------------------------------------
if (!requireNamespace("revtools", quietly = TRUE)) {
  ok <- tryCatch({ install.packages("revtools"); TRUE }, error = function(e) FALSE)
  if (!ok || !requireNamespace("revtools", quietly = TRUE)) {
    # Plan B: versión de GitHub (es la misma 0.4.1)
    if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
    remotes::install_github("mjwestgate/revtools")
  }
}
for (p in c("dplyr", "readr", "stringr", "tidyr"))
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)

suppressPackageStartupMessages({
  library(revtools); library(dplyr); library(readr); library(stringr); library(tidyr)
})
cat("revtools versión", as.character(packageVersion("revtools")), "\n")

setwd(dir_proyecto)
dir_crib <- "04_cribado"
dir.create(dir_crib, showWarnings = FALSE)
dir.create(file.path(dir_crib, "respaldos"), showWarnings = FALSE)
f_base   <- file.path(dir_crib, "base_cribado.rds")
f_piloto <- file.path(dir_crib, "piloto_ids.csv")

# ---------------------------------------------------------------------------
# PASO 2. Preparar la base de cribado (UNA sola vez, solo un revisor)
# ---------------------------------------------------------------------------
# Toma el archivo de registros únicos más reciente de 02_salidas y genera la
# base común y la muestra del piloto. Si ya existen, NO se sobrescriben, para
# que ambos revisores criben exactamente los mismos registros.
if (!file.exists(f_base)) {
  archivo_unicos <- sort(list.files("02_salidas", "^registros_unicos_.*\\.rds$",
                                    full.names = TRUE), decreasing = TRUE)[1]
  message("Usando: ", archivo_unicos)
  limpiar <- function(x) str_squish(str_remove_all(x, "<[^>]+>"))
  base <- readRDS(archivo_unicos) |>
    transmute(label    = id_unico,            # revtools muestra 'label' como ID
              title    = limpiar(title),
              author, year = as.character(year), journal,
              abstract = limpiar(abstract),
              doi, bases) |>
    as.data.frame()                        # revtools NO acepta tibbles
  saveRDS(base, f_base)

  set.seed(semilla)
  write_csv(tibble(label = sample(base$label, n_piloto)), f_piloto)
  message("Base de cribado: ", nrow(base), " registros; piloto: ", n_piloto)
} else {
  message("La base de cribado ya existe: no se toca.")
}

# ---------------------------------------------------------------------------
# Función de cribado (ejecute este bloque antes de los pasos 3 y 5)
# ---------------------------------------------------------------------------
# Abre la app de revtools con su avance guardado (si lo hay) y, al salir,
# guarda el resultado en 04_cribado/<etapa>_<revisor>.rds (+ un respaldo con
# fecha y hora). Puede cerrar y retomar cuantas veces quiera.
cribar <- function(etapa = c("piloto", "completo")) {
  etapa  <- match.arg(etapa)
  f_prog <- file.path(dir_crib, sprintf("%s_%s.rds", etapa, revisor))
  if (file.exists(f_prog)) {
    datos <- readRDS(f_prog)
  } else {
    datos <- readRDS(f_base)
    if (etapa == "piloto")
      datos <- datos[datos$label %in% read_csv(f_piloto, show_col_types = FALSE)$label, ]
  }
  hechos <- if ("screened_abstracts" %in% names(datos)) sum(!is.na(datos$screened_abstracts)) else 0
  message(sprintf("Revisor %s, etapa %s: %d de %d registros ya cribados.",
                  revisor, etapa, hechos, nrow(datos)))

  res <- screen_abstracts(as.data.frame(datos))

  if (is.null(res) || !is.data.frame(res)) {
    warning("La app se cerró sin devolver datos (¿cerró la pestaña sin usar 'Exit'?). ",
            "No se guardó nada nuevo; su avance anterior sigue intacto.")
    return(invisible(NULL))
  }
  saveRDS(res, f_prog)
  saveRDS(res, file.path(dir_crib, "respaldos",
                         sprintf("%s_%s_%s.rds", etapa, revisor, format(Sys.time(), "%Y%m%d_%H%M"))))
  message(sprintf("Guardado: %d de %d cribados (%d incluir, %d excluir).",
                  sum(!is.na(res$screened_abstracts)), nrow(res),
                  sum(res$screened_abstracts %in% "selected"),
                  sum(res$screened_abstracts %in% "excluded")))
  invisible(res)
}

# Función de concordancia entre los dos revisores
comparar <- function(etapa = c("piloto", "completo")) {
  etapa <- match.arg(etapa)
  f <- file.path(dir_crib, sprintf("%s_%s.rds", etapa, revisores))
  if (!all(file.exists(f))) stop("Falta el archivo de: ",
                                 paste(revisores[!file.exists(f)], collapse = ", "))
  leer <- function(x, r) readRDS(x) |>
    transmute(label, title, d = screened_abstracts, n = notes) |>
    rename_with(~ paste0(.x, "_", r), c(d, n))
  m <- inner_join(leer(f[1], revisores[1]), select(leer(f[2], revisores[2]), -title),
                  by = "label")
  d1 <- m[[paste0("d_", revisores[1])]]; d2 <- m[[paste0("d_", revisores[2])]]
  ambos <- !is.na(d1) & !is.na(d2)
  a <- d1[ambos]; b <- d2[ambos]
  po <- mean(a == b)
  pe <- sum(sapply(c("selected", "excluded"), function(k) mean(a == k) * mean(b == k)))
  kappa <- (po - pe) / (1 - pe)
  cat(sprintf("\nEtapa %s: %d registros cribados por ambos\n", etapa, sum(ambos)))
  print(table(setNames(list(a, b), paste0("Revisor_", revisores))))
  cat(sprintf("Acuerdo observado: %.1f %%   Kappa de Cohen: %.2f\n", 100 * po, kappa))

  conflictos <- m[ambos, ][a != b, ] |>
    mutate(decision_final = "", resuelto_por = "", motivo = "")
  f_conf <- file.path(dir_crib, sprintf("%s_conflictos_PENDIENTE.csv", etapa))
  write_excel_csv2(conflictos, f_conf, na = "")
  cat(nrow(conflictos), "desacuerdos ->", f_conf, "\n")
  invisible(list(acuerdo = po, kappa = kappa, datos = m, ambos = ambos))
}

# ---------------------------------------------------------------------------
# PASO 3. PILOTO (cada revisor, por separado y sin hablar entre sí)
# ---------------------------------------------------------------------------
cribar("piloto")

# En la app:
#  - Lea título y resumen y pulse "Select" (incluir) o "Exclude" (excluir).
#    En la duda, incluya: en un scoping review, la duda pasa a texto completo.
#  - Escriba en "Notes" el motivo de exclusión si lo desea.
#  - Notas: botón "Show notes window" -> escriba -> "Save Notes".
#  - Para pausar o terminar: "Exit App" (barra superior) -> "Confirm".
#    ¡No cierre la pestaña del navegador sin "Exit App"! Solo así vuelven
#    los datos a R y la función los guarda. Haga pausas cada 100-200
#    registros para que se guarde (y se respalde) su avance.

# ---------------------------------------------------------------------------
# PASO 4. Calibración del piloto (cuando ambos terminaron el piloto)
# ---------------------------------------------------------------------------
piloto <- comparar("piloto")
if (piloto$kappa >= umbral_kappa_piloto) {
  message("Calibración suficiente: pasen al cribado completo (PASO 5).")
} else {
  message("Kappa bajo: discutan los desacuerdos, precisen los criterios de ",
          "elegibilidad y repitan con otra muestra de 50 (cambie 'semilla' y borre ",
          "piloto_ids.csv y piloto_*.rds, guardando antes una copia).")
}

# ---------------------------------------------------------------------------
# PASO 5. CRIBADO COMPLETO (cada revisor, independiente; repítalo cuantas
# veces necesite: retoma donde se quedó)
# ---------------------------------------------------------------------------
cribar("completo")

# Ver su avance sin abrir la app:
# table(readRDS(file.path(dir_crib, sprintf("completo_%s.rds", revisor)))$screened_abstracts, useNA = "ifany")

# ---------------------------------------------------------------------------
# PASO 5b (OPCIONAL). Modelado de temas (LDA) solo como apoyo exploratorio
# ---------------------------------------------------------------------------
# Permite ver de qué tratan los grupos de registros (p. ej. un tema de
# ecología o neurociencia que entró por "misclassification"). Según el
# protocolo NO se usa para excluir: solo para orientarse.
# temas <- screen_topics(readRDS(f_base))

# ---------------------------------------------------------------------------
# PASO 6. Desacuerdos y lista final para texto completo
# ---------------------------------------------------------------------------
completo <- comparar("completo")
# Abra 04_cribado/completo_conflictos_PENDIENTE.csv en Excel, complete
# 'decision_final' (selected / excluded) y 'resuelto_por' (consenso / tercer
# revisor) y guárdelo como completo_conflictos_DECIDIDO.csv. Luego:

f_dec <- file.path(dir_crib, "completo_conflictos_DECIDIDO.csv")
m <- completo$datos
d1 <- m[[paste0("d_", revisores[1])]]; d2 <- m[[paste0("d_", revisores[2])]]
m$final <- ifelse(!is.na(d1) & d1 == d2, d1, NA)
if (file.exists(f_dec)) {
  primera <- readLines(f_dec, n = 1, encoding = "UTF-8")
  delim <- if (str_count(primera, ";") > str_count(primera, ",")) ";" else ","
  dec <- read_delim(f_dec, delim = delim, col_types = cols(.default = "c")) |>
    mutate(decision_final = tolower(str_trim(decision_final)))
  m$final[match(dec$label, m$label)] <- dec$decision_final
}
pendientes <- sum(is.na(m$final) | !m$final %in% c("selected", "excluded"))
if (pendientes > 0) warning(pendientes, " registros sin decisión final todavía.")

base <- readRDS(f_base)
texto_completo <- base[base$label %in% m$label[m$final %in% "selected"], ]
write_excel_csv(texto_completo, file.path(dir_crib, "para_texto_completo.csv"), na = "")
write_bibliography(texto_completo, file.path(dir_crib, "para_texto_completo.ris"), format = "ris")

prisma_cribado <- tibble(
  concepto = c("Registros cribados (título y resumen)",
               "Excluidos en título y resumen",
               "Desacuerdos entre revisores",
               "Acuerdo observado (%)", "Kappa de Cohen",
               "Reportes buscados para texto completo"),
  valor = c(nrow(m), sum(m$final %in% "excluded"), sum(completo$ambos & d1 != d2, na.rm = TRUE),
            round(100 * completo$acuerdo, 1), round(completo$kappa, 2),
            sum(m$final %in% "selected"))
)
print(prisma_cribado)
write_excel_csv(prisma_cribado, file.path(dir_crib, "cifras_prisma_cribado.csv"))
