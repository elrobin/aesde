# Genera un único PDF con todas las páginas del sitio AESDE.
# Requisitos: Quarto, paquetes {quarto}, {qpdf}, {yaml} y LaTeX (en terminal: quarto install tinytex)
# Uso (mejor desde el Terminal, en la raíz del proyecto):  Rscript scripts/make_pdf.R

library(qpdf)

salida   <- "aesde_2026-27.pdf"
limite   <- 600     # segundos máximos por página antes de abandonarla
rehacer  <- FALSE   # TRUE = vuelve a renderizar aunque ya exista un PDF actualizado

paginas <- c(
  "index.qmd",
  sprintf("tema1/sesion%d.qmd", 1:2),
  sprintf("tema2/sesion%d.qmd", 1:3),
  sprintf("tema3/sesion%d.qmd", 1:2),
  sprintf("tema4/sesion%d.qmd", 1:3),
  sprintf("tema5/sesion%d.qmd", 1:2),
  sprintf("tema6/sesion%d.qmd", 1:3),
  sprintf("tema7/sesion%d.qmd", 1:3),
  "TallerA/taller-github.qmd",
  "TallerB/taller-dashboard-quarto.qmd",
  "Seminarios/2026_ec3metrics.qmd"
)

quarto_bin <- quarto::quarto_path()
cfg <- yaml::read_yaml("_quarto.yml")
out_dir <- if (is.null(cfg$project$`output-dir`)) "_site" else cfg$project$`output-dir`

faltan <- paginas[!file.exists(paginas)]
if (length(faltan)) warning("No existen: ", paste(faltan, collapse = ", "))
paginas <- setdiff(paginas, faltan)

# Devuelve el PDF de una página si existe y es más reciente que el .qmd
pdf_de <- function(f) {
  pdf  <- sub("\\.qmd$", ".pdf", f)
  cand <- c(file.path(out_dir, pdf), pdf)
  cand <- cand[file.exists(cand) & file.mtime(cand) >= file.mtime(f)]
  if (length(cand)) cand[1] else NA_character_
}

pdfs <- character()
fallos <- character()

for (f in paginas) {
  previo <- pdf_de(f)
  if (!rehacer && !is.na(previo)) {
    message("Ya existe, lo reutilizo: ", previo)
    pdfs <- c(pdfs, previo)
    next
  }

  message("\n=== Renderizando ", f, " ===")
  t0 <- Sys.time()
  # Llama al Quarto de línea de comandos (lo que funcionó a mano), mostrando su salida
  res <- system2(quarto_bin, c("render", shQuote(f), "--to", "pdf"),
                 stdout = "", stderr = "", timeout = limite)

  pdf <- pdf_de(f)
  if (res != 0 || is.na(pdf)) {
    message("  FALLO o tiempo agotado en ", f, " (código ", res, ")")
    fallos <- c(fallos, f)
  } else {
    message("  OK en ", round(difftime(Sys.time(), t0, units = "secs")), " s")
    pdfs <- c(pdfs, pdf)
  }
}

if (length(pdfs)) pdf_combine(pdfs, output = salida)
message("\nHecho: ", salida, " (", length(pdfs), " de ", length(paginas), " páginas)")
if (length(fallos)) message("Fallaron: ", paste(fallos, collapse = ", "))
