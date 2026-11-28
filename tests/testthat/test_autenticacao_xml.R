# Testes de acesso e da leitura do XML

test_that("domínios autorizados e recusados", {
  expect_true(validar_email_institucional("Prof@Unicamp.br")$valido)
  expect_true(validar_email_institucional("aluno@dac.unicamp.br")$valido)
  expect_true(validar_email_institucional("x@g.unicamp.br")$valido)
  expect_false(validar_email_institucional("x@gmail.com")$valido)
  expect_false(validar_email_institucional("x@unicamp.br.exemplo.com")$valido)
  expect_false(validar_email_institucional("sem-arroba")$valido)
})

test_that("senha confere pelo hash e bloqueia após tentativas erradas", {
  withr::local_envvar(APOTHEOSIS_SENHA_HASH = sodium::password_store("senha-geral-teste"))
  rm(list = ls(controle_tentativas), envir = controle_tentativas)
  expect_true(autenticar("a@unicamp.br", "senha-geral-teste")$ok)
  for (i in seq_len(parametros_acesso$maximo_tentativas)) autenticar("b@unicamp.br", "errada")
  bloqueado <- autenticar("b@unicamp.br", "senha-geral-teste")
  expect_false(bloqueado$ok)
  expect_match(bloqueado$mensagem, "Muitas tentativas")
  depois <- autenticar("b@unicamp.br", "senha-geral-teste",
                       agora = Sys.time() + (parametros_acesso$minutos_bloqueio + 1) * 60)
  expect_true(depois$ok)
})

test_that("XML de exemplo: artigos, licenças e PcD vazio", {
  lattes <- ler_xml_lattes(file.path(raiz_projeto, "data", "exemplos", "lattes_exemplo.xml"))
  expect_equal(nrow(lattes$artigos), 17)
  expect_equal(sum(is.na(lattes$artigos$doi)), 1)
  expect_equal(nrow(lattes$licencas), 2)
  expect_true(all(lattes$licencas$categoria == "parentalidade"))
  expect_true(all(lattes$licencas$completa))
  expect_true(is.na(lattes$pcd_xml)) # vazio = não informado
  expect_false("CPF" %in% names(unlist(lattes)))
})

test_that("arquivos inválidos são recusados com mensagem clara", {
  arquivo <- tempfile(fileext = ".xml")
  writeLines("isto não é xml", arquivo)
  expect_error(ler_xml_lattes(arquivo), "não é um XML válido")
  writeLines("<?xml version='1.0'?><OUTRA-COISA/>", arquivo)
  expect_error(ler_xml_lattes(arquivo), "não parece ser um Currículo Lattes")
})

test_that("tipo de licença desconhecido fica como não mapeado", {
  arquivo <- tempfile(fileext = ".xml")
  writeLines(paste0("<?xml version='1.0'?><CURRICULO-VITAE><DADOS-GERAIS PCD=''><LICENCAS>",
                    "<LICENCA TIPO-LICENCA='OUTRO-TIPO' DATA-INICIO-LICENCA='01012024' ",
                    "DATA-FIM-LICENCA='' DATA-NASCIMENTO-ADOCAO=''/></LICENCAS></DADOS-GERAIS>",
                    "</CURRICULO-VITAE>"), arquivo)
  lattes <- ler_xml_lattes(arquivo)
  expect_equal(lattes$licencas$categoria, "nao_mapeada")
  expect_false(lattes$licencas$completa)
  expect_equal(nrow(lattes$artigos), 0)
})
