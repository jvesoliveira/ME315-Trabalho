# Testes da identificação de periódicos (seção 16.3)

montar_banco_identificacao <- function() {
  conexao <- criar_banco_teste()
  periodicos <- data.frame(
    source_id = c(10, 20, 30, 31, 40),
    titulo = c("Journal of Forecasting", "Econometrics", "Engineering", "Engineering",
               "PM&R"),
    editora = c("Wiley", "MDPI", "Elsevier", "Springer", "Wiley"),
    tipo = "journal", pais = NA, areas_atuais = NA, categorias_atuais = NA)
  periodicos$titulo_padronizado <- padronizar_titulo(periodicos$titulo)
  DBI::dbAppendTable(conexao, "periodicos", periodicos)
  DBI::dbAppendTable(conexao, "issns", data.frame(
    issn = c("02776693", "1099131X", "22251146", "20958099", "00137782", "19341482",
             "99999999", "99999999"),
    source_id = c(10, 10, 20, 30, 31, 40, 30, 31)))  # 99999999: ISSN conflitante
  DBI::dbAppendTable(conexao, "areas", data.frame(area_id = 1:2, nome = c("Math", "Econ")))
  DBI::dbAppendTable(conexao, "sjr_anual", data.frame(
    source_id = c(10, 10, 20, 30), ano = c(2022, 2023, 2023, 2023), sjr = c(1, 2, 1, NA), quartil = NA))
  DBI::dbAppendTable(conexao, "classificacoes", data.frame(
    source_id = c(10, 10, 10, 20, 30), ano = c(2022, 2023, 2023, 2023, 2023),
    area_id = c(1, 1, 2, 2, 1), area_consta_na_coluna_areas = 1,
    percentil_exato = NA, percentil = c(0.4, 0.7, 0.9, 0.3, NA)))
  conexao
}

artigos_teste <- function(issn, periodico) {
  preparar_artigos(data.frame(
    artigo_id = seq_along(issn), titulo = paste("Artigo", seq_along(issn)), ano = 2024L,
    doi = NA_character_, issn_original = issn, periodico_original = periodico,
    stringsAsFactors = FALSE))
}

test_that("padronização de ISSN e título", {
  expect_equal(padronizar_issn(c("1099-131x", " 0277 6693 ", "123", NA)),
               c("1099131X", "02776693", NA, NA))
  expect_equal(issn_valido(c("1099131X", "10991310")), c(TRUE, FALSE))
  expect_equal(padronizar_titulo("  Econometrics And   Statistics. "), "econometrics and statistics")
  expect_equal(padronizar_titulo("REVISTA BRASILEIRA DE FINANÇAS"), "revista brasileira de financas")
  expect_equal(padronizar_titulo("PM&amp;R"), padronizar_titulo("PM & R"))
  expect_equal(decodificar_entidades_html("Revista cl&#x00ed;nica"), "Revista clínica")
})

test_that("casos de correspondência: ISSN, ausente, sem correspondência, título, múltiplos, conflito", {
  conexao <- montar_banco_identificacao()
  on.exit(DBI::dbDisconnect(conexao))
  artigos <- artigos_teste(
    issn = c("1099131X",           # 1: ISSN eletrônico -> periódico 10
             "0277-6693",          # 2: ISSN impresso com hífen -> mesmo periódico 10
             NA,                   # 3: sem ISSN, título único -> 20
             "11111111",           # 4: ISSN não encontrado, título único -> confirmar
             NA,                   # 5: título com dois candidatos
             "99999999",           # 6: ISSN ligado a dois periódicos
             "12345679",           # 7: nada encontrado
             "22251146"),          # 8: ISSN de 20, mas título de outro periódico
    periodico = c("J. Forecasting", "x", "ECONOMETRICS", "Econometrics", "Engineering",
                  "qualquer", "Revista Inexistente", "Journal of Forecasting"))
  resultado <- identificar_periodicos(conexao, artigos)
  c <- resultado$correspondencias
  expect_equal(c$source_id[1:3], c(10, 10, 20))
  expect_equal(c$metodo[1:3], c("ISSN", "ISSN", "título"))
  expect_equal(c$situacao, c("identificado", "identificado", "identificado",
                             "confirmacao_necessaria", "escolha_necessaria", "escolha_necessaria",
                             "nao_identificado", "identificado"))
  expect_match(c$pendencia[8], "prevaleceu o ISSN")
  expect_setequal(resultado$candidatos$source_id[resultado$candidatos$artigo_id == 5], c(30, 31))
  # resumo: maior percentil entre anos e áreas
  r <- resultado$resumo_periodicos
  expect_equal(r$percentil_maximo[r$source_id == 10], 0.9)
  expect_equal(r$onde_maximo[r$source_id == 10], "2023 (Econ)")
  expect_true(is.na(r$percentil_maximo[r$source_id == 30])) # sem SJR válido
})

test_that("escolha do docente resolve candidatos e periódico sem SJR fica sem indicador", {
  conexao <- montar_banco_identificacao()
  on.exit(DBI::dbDisconnect(conexao))
  artigos <- artigos_teste(c(NA, NA), c("Engineering", "Engineering"))
  identificacao <- identificar_periodicos(conexao, artigos)
  periodo <- calcular_periodo(as.Date("2026-11-28"))
  tabela <- montar_tabela_avaliacao(artigos, identificacao, periodo,
                                    escolhas = list(`1` = 30, `2` = 999)) # 999 não é candidato
  expect_equal(tabela$situacao_final, c("sem_indicador", "pendente_escolha"))
  expect_match(tabela$metodo_final[1], "escolha do docente")
})

test_that("duplicidades: DOI, título+ano+periódico, e só aviso para título parecido", {
  artigos <- preparar_artigos(data.frame(
    artigo_id = 1:5,
    titulo = c("Um estudo", "Outro", "Outro", "Um Estudo!", "Terceiro"),
    ano = c(2020L, 2021L, 2021L, 2023L, 2022L),
    doi = c("10.1/abc", NA, NA, NA, "https://doi.org/10.1/ABC"),
    issn_original = NA, periodico_original = c("A", "B", "B", "C", "D")))
  expect_equal(artigos$situacao_duplicidade, c(
    "unico", "unico", "duplicata (título, ano e periódico)",
    "possível duplicata (revisar)", "duplicata (DOI)"))
  expect_equal(artigos$duplicata_de, c(NA, NA, 2L, NA, 1L))
})
