# Roda todos os testes:  Rscript tests/rodar_testes.R   (a partir da raiz)
testthat::test_dir(file.path("tests", "testthat"), reporter = "summary")
