# Testes da pontuação e da seleção (seção 16.4)

tabela_ficticia <- function(percentis, fontes = seq_along(percentis)) {
  data.frame(artigo_id = seq_along(percentis), titulo = paste("Artigo", seq_along(percentis)),
             ano = 2024L, percentil_maximo = percentis, source_id_final = fontes,
             situacao_final = ifelse(is.na(percentis), "sem_indicador",
                                     ifelse(percentis >= 0.25, "elegivel", "abaixo_do_minimo")))
}
sem_anuais <- data.frame(source_id = numeric(), ano = integer(), percentil = numeric())

test_that("quatro artigos elegíveis: seleciona os quatro maiores", {
  tabela <- tabela_ficticia(c(0.3, 0.9, 0.5, 0.8, 0.7, 0.26))
  selecao <- selecao_automatica(tabela, sem_anuais)
  expect_equal(selecao$selecionados, c(2, 4, 5, 3))
  p <- calcular_pontuacao(tabela, selecao$selecionados)
  expect_equal(p$pontuacao, 0.9 + 0.8 + 0.7 + 0.5)
  expect_true(p$atingiu)
  expect_equal(p$memoria, "P = 0,900 + 0,800 + 0,700 + 0,500 = 2,900")
})

test_that("menos de quatro elegíveis: seleciona todos; abaixo de 0,25 não entra", {
  tabela <- tabela_ficticia(c(0.6, 0.249, NA, 0.4))
  selecao <- selecao_automatica(tabela, sem_anuais)
  expect_equal(selecao$selecionados, c(1, 4))
  expect_equal(calcular_pontuacao(tabela, selecao$selecionados)$pontuacao, 1.0)
})

test_that("artigo abaixo de 0,25 escolhido manualmente contribui zero", {
  tabela <- tabela_ficticia(c(0.6, 0.249))
  p <- calcular_pontuacao(tabela, c(1, 2))
  expect_equal(p$artigos$contribuicao, c(0.6, 0))
  expect_equal(p$pontuacao, 0.6)
})

test_that("pontuação exatamente 1,25 atinge; abaixo não atinge", {
  tabela <- tabela_ficticia(c(0.4, 0.35, 0.25, 0.25))
  p <- calcular_pontuacao(tabela, 1:4)
  expect_equal(p$pontuacao, 1.25)
  expect_true(p$atingiu) # sem erro de ponto flutuante
  expect_false(calcular_pontuacao(tabela_ficticia(c(0.4, 0.35, 0.25, 0.249)), 1:4)$atingiu)
})

test_that("alteração manual da seleção e limite de quatro artigos", {
  tabela <- tabela_ficticia(c(0.9, 0.8, 0.7, 0.6, 0.5))
  expect_equal(calcular_pontuacao(tabela, c(5, 1))$pontuacao, 1.4)
  expect_error(calcular_pontuacao(tabela, 1:5), "máximo")
})

test_that("empate na 4ª vaga: menor desvio-padrão e depois maior média", {
  tabela <- tabela_ficticia(c(0.9, 0.9, 0.9, 0.8, 0.8), fontes = c(1, 2, 3, 4, 5))
  anuais <- data.frame(source_id = rep(4:5, each = 3), ano = rep(2022:2024, 2),
                       percentil = c(0.2, 0.8, 0.5,    # fonte 4: muito variável
                                     0.6, 0.8, 0.7))   # fonte 5: mais constante
  selecao <- selecao_automatica(tabela, anuais)
  expect_equal(selecao$selecionados, c(1, 2, 3, 5))
  expect_match(selecao$observacoes, "menor desvio-padrão")
})

test_that("empate sem anos em comum suficientes é registrado, sem critério inventado", {
  tabela <- tabela_ficticia(c(0.9, 0.9, 0.9, 0.8, 0.8))
  anuais <- data.frame(source_id = c(4, 5), ano = c(2022, 2023), percentil = c(0.8, 0.8))
  selecao <- selecao_automatica(tabela, anuais)
  expect_length(selecao$selecionados, 4)
  expect_match(selecao$observacoes, "empate não resolvido")
  # qualquer escolha entre os empatados dá a mesma pontuação
  expect_equal(calcular_pontuacao(tabela, c(1, 2, 3, 4))$pontuacao,
               calcular_pontuacao(tabela, c(1, 2, 3, 5))$pontuacao)
})
