# Testes do PERCENTRANK.INC (seção 16.1)

test_that("reproduz os exemplos da documentação do Excel (PERCENTRANK.INC)", {
  # Exemplo da ajuda da Microsoft: matriz {13,12,11,8,4,3,2,1,1,1}
  valores <- c(13, 12, 11, 8, 4, 3, 2, 1, 1, 1)
  expect_equal(percentrank_inc(valores, 2, casas = 3), 0.333)
  expect_equal(percentrank_inc(valores, 4, casas = 3), 0.555) # truncado, não 0,556
  expect_equal(percentrank_inc(valores, 8, casas = 3), 0.666) # truncado, não 0,667
})

test_that("empates recebem o mesmo percentil (o menor)", {
  valores <- c(1, 1, 1, 2, 3)
  expect_equal(percentrank_inc(valores, c(1, 1, 1), casas = NA), c(0, 0, 0))
  expect_equal(percentrank_inc(valores, 2, casas = NA), 3 / 4)
})

test_that("extremos: menor valor = 0 e maior valor = 1", {
  valores <- c(0.5, 9.1, 3.2, 0.1)
  expect_equal(percentrank_inc(valores, 0.1), 0)
  expect_equal(percentrank_inc(valores, 9.1), 1)
})

test_that("valores ausentes ficam fora do grupo (não viram zero)", {
  com_na <- c(1, 2, NA, 3)
  expect_equal(percentrank_inc(com_na, 2, casas = NA), 0.5) # n = 3, e não 4
})

test_that("grupo com menos de dois valores não tem percentil", {
  expect_true(is.na(percentrank_inc(5, 5)))
  expect_true(is.na(percentrank_inc(c(NA, 5), 5)))
})

test_that("truncamento é exato mesmo com frações problemáticas em ponto flutuante", {
  # 29/100 * 1000 = 289.99999... em ponto flutuante; o certo é 0,290
  valores <- 0:100
  expect_equal(percentrank_inc(valores, 29, casas = 3), 0.29)
  expect_equal(truncar_casas(0.29, 3), 0.29)
  expect_equal(truncar_casas(0.6667, 3), 0.666)
})

test_that("SQL (RANK por ano e área) dá o mesmo resultado que a função em R", {
  conexao <- criar_banco_teste()
  on.exit(DBI::dbDisconnect(conexao))
  set.seed(315)
  n <- 60
  periodicos <- data.frame(source_id = 1:n, titulo = paste("P", 1:n),
                           titulo_padronizado = paste("p", 1:n), editora = NA,
                           tipo = "journal", pais = NA, areas_atuais = NA, categorias_atuais = NA)
  DBI::dbAppendTable(conexao, "periodicos", periodicos)
  DBI::dbAppendTable(conexao, "areas", data.frame(area_id = 1:2, nome = c("A", "B")))
  sjr <- expand.grid(source_id = 1:n, ano = 2022:2023)
  sjr$sjr <- round(runif(nrow(sjr), 0.1, 3), 1) # 1 casa: muitos empates
  sjr$sjr[sample(nrow(sjr), 10)] <- NA
  sjr$quartil <- NA
  DBI::dbAppendTable(conexao, "sjr_anual", sjr)
  classificacoes <- rbind(
    data.frame(sjr[, c("source_id", "ano")], area_id = 1L),
    data.frame(sjr[sjr$source_id <= 30, c("source_id", "ano")], area_id = 2L))
  classificacoes$area_consta_na_coluna_areas <- 1L
  classificacoes$percentil_exato <- NA_real_
  classificacoes$percentil <- NA_real_
  DBI::dbAppendTable(conexao, "classificacoes", classificacoes)

  calcular_percentis_sql(conexao, casas = 3, manter_area_fora = TRUE)
  do_banco <- DBI::dbGetQuery(conexao, "
    SELECT c.source_id, c.ano, c.area_id AS area, s.sjr, c.percentil
    FROM classificacoes c JOIN sjr_anual s USING (source_id, ano)")
  em_r <- percentis_por_grupo(do_banco[, c("source_id", "ano", "area", "sjr")], casas = 3)
  em_r <- em_r[order(em_r$source_id, em_r$ano, em_r$area), ]
  do_banco <- do_banco[order(do_banco$source_id, do_banco$ano, do_banco$area), ]
  expect_equal(do_banco$percentil, em_r$percentil)
  expect_true(all(is.na(do_banco$percentil[is.na(do_banco$sjr)])))
})

test_that("decisão A: com o parâmetro desligado, áreas fora da coluna Areas não entram", {
  conexao <- criar_banco_teste()
  on.exit(DBI::dbDisconnect(conexao))
  DBI::dbAppendTable(conexao, "periodicos", data.frame(
    source_id = 1:3, titulo = c("a", "b", "c"), titulo_padronizado = c("a", "b", "c"),
    editora = NA, tipo = "journal", pais = NA, areas_atuais = NA, categorias_atuais = NA))
  DBI::dbAppendTable(conexao, "areas", data.frame(area_id = 1, nome = "A"))
  DBI::dbAppendTable(conexao, "sjr_anual", data.frame(source_id = 1:3, ano = 2022,
                                                      sjr = c(1, 2, 3), quartil = NA))
  DBI::dbAppendTable(conexao, "classificacoes", data.frame(
    source_id = 1:3, ano = 2022, area_id = 1, area_consta_na_coluna_areas = c(1, 1, 0),
    percentil_exato = NA, percentil = NA))
  calcular_percentis_sql(conexao, casas = 3, manter_area_fora = FALSE)
  p <- DBI::dbGetQuery(conexao, "SELECT percentil FROM classificacoes ORDER BY source_id")$percentil
  expect_equal(p, c(0, 1, NA))
  calcular_percentis_sql(conexao, casas = 3, manter_area_fora = TRUE)
  p <- DBI::dbGetQuery(conexao, "SELECT percentil FROM classificacoes ORDER BY source_id")$percentil
  expect_equal(p, c(0, 0.5, 1))
})
