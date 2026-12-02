# =============================================================================
# construir_banco.R
# -----------------------------------------------------------------------------
# Monta (ou remonta) o banco project_apotheosis.sqlite a partir dos CSVs do
# Scimago em data/scimago/. Rodar a partir da pasta raiz do projeto:
#
#   Rscript scripts/construir_banco.R
#
# Toda a manipulação (tabelas, limpeza, percentis) está em SQL, visível, no
# documento scripts/manipulacao_banco.qmd. Este script apenas executa esse
# documento do começo ao fim (sem gerar HTML). Para ver cada passo com os
# resultados, abra o .qmd no RStudio e rode os chunks, ou clique em Render.
#
# Política de atualização: o banco é estático (2022-2025). Para trocar os
# CSVs, basta substituir os arquivos e rodar este script de novo; ele apaga e
# recria todas as tabelas. Feche a aplicação antes.
# =============================================================================

inicio <- Sys.time()
documento <- normalizePath(file.path("scripts", "manipulacao_banco.qmd"))

# knitr::knit executa todos os chunks (R e SQL) na ordem do documento.
# A saída em Markdown vai para uma pasta temporária: só interessa o banco.
invisible(knitr::knit(documento, output = file.path(tempdir(), "manipulacao_banco.md"),
            quiet = TRUE, envir = new.env()))

message("Banco pronto em ", round(difftime(Sys.time(), inicio, units = "secs")), " s.")
