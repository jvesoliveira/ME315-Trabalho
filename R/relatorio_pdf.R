# =============================================================================
# relatorio_pdf.R
# -----------------------------------------------------------------------------
# Gera o PDF a partir do MESMO objeto "resultado" mostrado no dashboard.
#
# Como funciona: o objeto é salvo em um arquivo .rds temporário e o Quarto
# renderiza relatorio/relatorio.qmd recebendo o caminho desse arquivo como
# parâmetro. O formato "typst" do Quarto gera PDF sem precisar de LaTeX
# (o typst já vem dentro do Quarto, a partir da versão 1.4).
# =============================================================================

gerar_relatorio_pdf <- function(resultado, arquivo_saida,
                                modelo = file.path("relatorio", "relatorio.qmd")) {
  if (!nzchar(Sys.which("quarto"))) stop("Quarto não está instalado neste servidor.")
  pasta <- tempfile("relatorio_")
  dir.create(pasta)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE) # apaga tudo no final
  file.copy(modelo, file.path(pasta, "relatorio.qmd"))
  caminho_rds <- file.path(pasta, "resultado.rds")
  saveRDS(resultado, caminho_rds)

  saida <- system2("quarto",
                   c("render", shQuote(file.path(pasta, "relatorio.qmd")),
                     "--to", "typst", "-P", shQuote(paste0("caminho_resultado:", caminho_rds))),
                   stdout = TRUE, stderr = TRUE)
  pdf <- file.path(pasta, "relatorio.pdf")
  if (!file.exists(pdf)) {
    stop("Falha ao gerar o PDF:\n", paste(utils::tail(saida, 15), collapse = "\n"))
  }
  file.copy(pdf, arquivo_saida, overwrite = TRUE)
  invisible(arquivo_saida)
}
