# =============================================================================
# carregar_modulos.R
# -----------------------------------------------------------------------------
# Carrega todos os arquivos da pasta R/ na ordem certa. É usado pelo app.qmd,
# pelos scripts e pelos testes, para que todos usem exatamente o mesmo código.
# =============================================================================

carregar_modulos <- function(pasta_projeto = ".") {
  arquivos <- c(
    "configuracao.R", "conexao_banco.R", "padronizacao.R",
    "processamento_scimago.R", "calculo_percentis.R", "leitura_xml.R",
    "processamento_lattes.R", "calculo_periodo.R", "identificacao_periodicos.R",
    "selecao_artigos.R", "avaliacao.R", "relatorio_pdf.R", "autenticacao.R",
    "interface_componentes.R", "interface_servidor.R"
  )
  for (arquivo in arquivos) {
    caminho <- file.path(pasta_projeto, "R", arquivo)
    if (file.exists(caminho)) source(caminho, encoding = "UTF-8", local = globalenv())
  }
  invisible(TRUE)
}
