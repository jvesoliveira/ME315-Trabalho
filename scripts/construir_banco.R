# =============================================================================
# construir_banco.R
# -----------------------------------------------------------------------------
# Monta (ou remonta) o banco project_apotheosis.sqlite a partir dos CSVs do
# Scimago em data/scimago/. Rodar a partir da pasta raiz do projeto:
#
#   Rscript scripts/construir_banco.R
#
# Política de atualização (pendência 11): o banco é estático (2022-2025). Para
# trocar os CSVs, basta substituir os arquivos e rodar este script de novo; ele
# apaga e recria todo o conteúdo dentro de uma transação.
# =============================================================================

source(file.path("R", "carregar_modulos.R"), encoding = "UTF-8")
carregar_modulos(".")

inicio <- Sys.time()
conexao <- conectar_banco(parametros_sistema$caminho_banco)
criar_esquema(conexao)
importar_scimago(conexao)

# Resumo para conferência
print(dbGetQuery(conexao, "
  SELECT c.ano,
         COUNT(DISTINCT c.area_id)   AS areas,
         COUNT(DISTINCT c.source_id) AS periodicos,
         SUM(c.percentil IS NULL)    AS sem_percentil
  FROM classificacoes AS c
  GROUP BY c.ano
  ORDER BY c.ano"))
desconectar_banco(conexao)
conexao_compactar <- conectar_banco(parametros_sistema$caminho_banco)
DBI::dbExecute(conexao_compactar, "VACUUM") # compacta o arquivo
desconectar_banco(conexao_compactar)
message("Banco pronto em ", round(difftime(Sys.time(), inicio, units = "secs")), " s: ",
        normalizePath(parametros_sistema$caminho_banco))
