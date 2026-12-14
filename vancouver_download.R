download.file("https://www.zotero.org/styles/vancouver",
              destfile = "vancouver.csl", mode = "wb")

url_zotero <- "https://www.zotero.org/styles/vancouver-superscript"
url_github <- "https://raw.githubusercontent.com/citation-style-language/styles/master/vancouver-superscript.csl"
destino    <- "vancouver-superscript.csl"

ok <- tryCatch({
  download.file(url_zotero, destfile = destino, mode = "wb", quiet = TRUE)
  TRUE
}, error = function(e) FALSE, warning = function(w) FALSE)

if (!ok) {
  download.file(url_github, destfile = destino, mode = "wb", quiet = TRUE)
}

# Verificación: debe mostrar el título del estilo y confirmar el superíndice
txt <- readLines(destino, warn = FALSE, encoding = "UTF-8")
cat("Título:", grep("<title>", txt, value = TRUE)[1], "\n")
cat("Superíndice:", any(grepl('vertical-align="sup"', txt)), "\n")