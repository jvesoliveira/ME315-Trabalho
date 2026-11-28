# Testes do período de avaliação (seção 16.2)
solicitacao <- as.Date("2026-11-28")
sem_datas <- data.frame(data_referencia = as.Date(character()))
sem_licencas <- data.frame(inicio = as.Date(character()), fim = as.Date(character()))

test_that("período padrão de quatro anos", {
  p <- calcular_periodo(solicitacao)
  expect_equal(p$inicio_janela, as.Date("2022-11-28"))
  expect_equal(p$duracao_total_anos, 4)
  expect_equal(p$anos_elegiveis, 2022:2026)
})

test_that("uma e várias ocorrências de parentalidade (+2 anos cada, sem teto)", {
  uma <- calcular_periodo(solicitacao, data.frame(data_referencia = as.Date("2024-03-10")))
  expect_equal(uma$ocorrencias_parentalidade, 1)
  expect_equal(uma$inicio_janela, as.Date("2020-11-28"))
  quatro <- calcular_periodo(solicitacao, data.frame(
    data_referencia = as.Date(c("2025-01-01", "2023-01-01", "2020-01-01", "2017-06-01"))))
  expect_equal(quatro$ocorrencias_parentalidade, 4) # janela cresce e alcança as antigas
  expect_equal(quatro$duracao_total_anos, 12)
  # 2016 ficaria fora: a janela de 10 anos começa em 28/11/2016
  tres <- calcular_periodo(solicitacao, data.frame(
    data_referencia = as.Date(c("2025-01-01", "2023-01-01", "2020-01-01", "2016-06-01"))))
  expect_equal(tres$ocorrencias_parentalidade, 3)
})

test_that("mesmo nascimento registrado duas vezes conta uma vez", {
  p <- calcular_periodo(solicitacao, data.frame(
    data_referencia = as.Date(c("2024-03-10", "2024-03-10"))))
  expect_equal(p$ocorrencias_parentalidade, 1)
})

test_that("decisão B: parentalidade fora da janela não conta", {
  p <- calcular_periodo(solicitacao, data.frame(data_referencia = as.Date("2005-01-01")))
  expect_equal(p$ocorrencias_parentalidade, 0)
  expect_equal(p$parentalidades_fora_da_janela, as.Date("2005-01-01"))
  parametros <- parametros_avaliacao
  parametros$contar_ocorrencias_somente_na_janela <- FALSE
  p2 <- calcular_periodo(solicitacao, data.frame(data_referencia = as.Date("2005-01-01")),
                         parametros = parametros)
  expect_equal(p2$ocorrencias_parentalidade, 1)
})

test_that("licença médica fracionária não é arredondada para anos", {
  p <- calcular_periodo(solicitacao, sem_datas,
                        data.frame(inicio = as.Date("2024-01-01"), fim = as.Date("2024-06-30")))
  expect_equal(p$dias_licenca_medica, 182)
  expect_equal(p$inicio_janela, as.Date("2022-11-28") - 182)
  expect_equal(p$duracao_total_anos, 4 + 182 / 365.25)
})

test_that("licenças médicas sobrepostas contam a parte comum uma vez só", {
  licencas <- data.frame(inicio = as.Date(c("2024-01-01", "2024-03-01")),
                         fim = as.Date(c("2024-04-30", "2024-06-30")))
  p <- calcular_periodo(solicitacao, sem_datas, licencas)
  expect_equal(p$dias_licenca_medica, as.numeric(as.Date("2024-06-30") - as.Date("2024-01-01")) + 1)
  # duas de seis meses sem sobreposição = soma das duas
  separadas <- data.frame(inicio = as.Date(c("2023-01-01", "2024-01-01")),
                          fim = as.Date(c("2023-06-30", "2024-06-30")))
  expect_equal(calcular_periodo(solicitacao, sem_datas, separadas)$dias_licenca_medica, 181 + 182)
})

test_that("só a parte da licença médica dentro da janela é somada", {
  licenca <- data.frame(inicio = as.Date("2010-01-01"), fim = as.Date("2010-12-31"))
  expect_equal(calcular_periodo(solicitacao, sem_datas, licenca)$dias_licenca_medica, 0)
})

test_that("várias condições individuais (PcD/cuidados) somam 2 anos cada", {
  p <- calcular_periodo(solicitacao, quantidade_condicoes = 3)
  expect_equal(p$anos_condicoes, 6)
  expect_equal(p$inicio_janela, as.Date("2016-11-28"))
})

test_that("combinação de todas as ampliações", {
  p <- calcular_periodo(solicitacao,
                        data.frame(data_referencia = as.Date("2023-06-04")),
                        data.frame(inicio = as.Date("2021-01-01"), fim = as.Date("2021-01-10")),
                        quantidade_condicoes = 1)
  # T = 4 + 2 + 2 anos (calendário) e 10 dias
  expect_equal(p$inicio_janela, as.Date("2018-11-28") - 10)
  expect_equal(p$anos_elegiveis, 2018:2026)
})

test_that("anos de fronteira: incluídos por padrão, excluídos se o parâmetro for FALSE", {
  parametros <- parametros_avaliacao
  parametros$incluir_anos_de_fronteira <- FALSE
  p <- calcular_periodo(solicitacao, parametros = parametros)
  expect_equal(p$anos_elegiveis, 2023:2025)
  artigos <- data.frame(ano = c(2021L, 2022L, 2026L, 2027L, NA))
  expect_equal(artigos_no_periodo(artigos, calcular_periodo(solicitacao)),
               c(FALSE, TRUE, TRUE, FALSE, FALSE))
})
