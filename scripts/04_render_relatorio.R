renderizar_relatorio_monitor <- function() {
  if (requireNamespace("quarto", quietly = TRUE)) {
    quarto::quarto_render(
      input = "relatorio_semanal/relatorio_semanal.qmd",
      output_format = "html"
    )
    return(invisible(NULL))
  }

  candidatos <- c(
    Sys.which("quarto"),
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/quarto.exe"
  )
  quarto_cli <- candidatos[file.exists(candidatos)][1]

  if (is.na(quarto_cli) || quarto_cli == "") {
    stop("Quarto não encontrado nem como pacote R nem como CLI no sistema.")
  }

  Sys.setenv(QUARTO_R = "C:/Program Files/R/R-4.5.2/bin/Rscript.exe")
  system2(
    quarto_cli,
    args = c("render", "relatorio_semanal/relatorio_semanal.qmd", "--to", "html"),
    stdout = TRUE,
    stderr = TRUE
  )
}

if (sys.nframe() == 0) {
  renderizar_relatorio_monitor()
}
