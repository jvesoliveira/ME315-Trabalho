# Carrega o código do projeto antes dos testes (os testes rodam em tests/testthat)
raiz_projeto <- normalizePath(file.path("..", ".."))
local({
  pasta_anterior <- setwd(raiz_projeto)
  on.exit(setwd(pasta_anterior))
  source(file.path("R", "carregar_modulos.R"), encoding = "UTF-8")
  carregar_modulos(".")
})

# Banco pequeno, em memória, montado só para os testes
criar_banco_teste <- function() {
  conexao <- DBI::dbConnect(RSQLite::SQLite(), ":memory:", bigint = "numeric")
  criar_esquema(conexao)
  conexao
}
