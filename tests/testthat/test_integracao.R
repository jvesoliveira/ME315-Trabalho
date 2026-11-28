# Teste de integração (seção 16.5): XML -> extração -> período -> identificação
# -> consulta SQLite -> percentis -> seleção -> pontuação -> dashboard -> PDF.
# Usa o banco real (project_apotheosis.sqlite); é pulado se ele não existir.

caminho_banco <- file.path(raiz_projeto, "project_apotheosis.sqlite")

test_that("fluxo completo com o XML de exemplo", {
  skip_if_not(file.exists(caminho_banco), "banco não construído")
  conexao <- conectar_banco(caminho_banco, somente_leitura = TRUE)
  on.exit(desconectar_banco(conexao))

  lattes <- ler_xml_lattes(file.path(raiz_projeto, "data", "exemplos", "lattes_exemplo.xml"))
  artigos <- preparar_artigos(lattes$artigos)
  periodo <- calcular_periodo(as.Date("2026-11-28"),
                              data.frame(data_referencia = lattes$licencas$data_nascimento_adocao))
  expect_equal(periodo$ocorrencias_parentalidade, 2)
  expect_equal(periodo$inicio_janela, as.Date("2018-11-28"))

  identificacao <- identificar_periodicos(conexao, artigos)
  expect_equal(sum(identificacao$correspondencias$situacao == "identificado"), 13)

  tabela <- montar_tabela_avaliacao(artigos, identificacao, periodo)
  selecao <- selecao_automatica(tabela, identificacao$percentis_anuais)
  resultado <- montar_resultado("docente@unicamp.br", lattes$identificacao, periodo, tabela,
                                selecao$selecionados, selecao$observacoes,
                                licencas_xml = lattes$licencas)
  expect_equal(nrow(resultado$selecao), 4)
  expect_true(all(resultado$selecao$percentil_maximo >= 0.25))
  # A pontuação é a soma exata dos percentis do banco para os artigos escolhidos
  expect_equal(resultado$pontuacao, sum(resultado$selecao$percentil_maximo))
  expect_true(resultado$atingiu)

  # O percentil máximo de um periódico confere com uma consulta direta no banco
  maximo_sql <- DBI::dbGetQuery(conexao, "
    SELECT MAX(c.percentil) AS p FROM classificacoes c
    INNER JOIN issns i ON i.source_id = c.source_id
    WHERE i.issn = '01692070' AND c.ano BETWEEN 2022 AND 2025")$p
  expect_equal(tabela$percentil_maximo[tabela$issn_padronizado == "01692070"][1], maximo_sql)

  skip_if(!nzchar(Sys.which("quarto")), "Quarto não instalado")
  pdf <- tempfile(fileext = ".pdf")
  withr::with_dir(raiz_projeto, gerar_relatorio_pdf(resultado, pdf))
  expect_gt(file.size(pdf), 10000)
})
