#!/usr/bin/env Rscript
# Compila informe_investigacion.Rmd a HTML.
#
# En este equipo pandoc no esta en el PATH, pero Quarto trae el suyo. Lo
# buscamos y se lo pasamos a rmarkdown via RSTUDIO_PANDOC.
#
#   Rscript render_informe.R

buscar_pandoc <- function() {
  if (nzchar(Sys.which("pandoc"))) return(dirname(Sys.which("pandoc")))

  quarto <- Sys.which("quarto")
  if (nzchar(quarto)) {
    raiz <- dirname(dirname(normalizePath(quarto)))
    hallazgos <- list.files(raiz, pattern = "^pandoc$", recursive = TRUE,
                            full.names = TRUE)
    if (length(hallazgos)) return(dirname(hallazgos[1]))
  }

  candidatos <- c("~/.local/share/quarto/bin/tools/x86_64",
                  "/usr/lib/rstudio/bin/quarto/bin/tools",
                  "/opt/quarto/bin/tools")
  for (ruta in candidatos) {
    ruta <- path.expand(ruta)
    if (file.exists(file.path(ruta, "pandoc"))) return(ruta)
  }
  NULL
}

ruta <- buscar_pandoc()
if (is.null(ruta)) {
  stop("No encuentro pandoc. Instala pandoc o quarto y vuelve a intentar.")
}
Sys.setenv(RSTUDIO_PANDOC = ruta)
cat("pandoc:", file.path(ruta, "pandoc"), "\n")

rmarkdown::render("informe_investigacion.Rmd",
                  output_file = "informe_investigacion.html",
                  quiet = FALSE)

cat("\nListo: informe_investigacion.html\n")
