# =============================================================================
# explorar_banco.R
# -----------------------------------------------------------------------------
# Roteiro curto para explorar o banco project_apotheosis.sqlite no RStudio,
# com SQL puro via DBI. Abra este arquivo e rode linha a linha (Ctrl+Enter).
# O banco é aberto SOMENTE PARA LEITURA: nada aqui altera os dados.
#
# Como o banco é construído: scripts/manipulacao_banco.qmd
# =============================================================================

library(DBI)
library(RSQLite)

# Rode a partir da pasta raiz do projeto (no RStudio: Session > Set Working
# Directory > To Project Directory, ou abra o arquivo .Rproj).
conexao <- dbConnect(RSQLite::SQLite(), "project_apotheosis.sqlite",
                     flags = RSQLite::SQLITE_RO, bigint = "numeric")

# 1. Quais tabelas existem e quantas linhas cada uma tem ---------------------
dbListTables(conexao)
sapply(dbListTables(conexao), function(tabela) {
  dbGetQuery(conexao, paste("SELECT COUNT(*) AS n FROM", tabela))$n
})

# 2. Colunas e tipos de uma tabela -------------------------------------------
dbGetQuery(conexao, "PRAGMA table_info(classificacoes)")

# 3. O SQL que criou cada tabela (guardado pelo próprio SQLite) ---------------
cat(dbGetQuery(conexao, "SELECT sql FROM sqlite_master WHERE type = 'table'")$sql,
    sep = ";\n\n")

# 4. Um periódico pelo ISSN ---------------------------------------------------
dbGetQuery(conexao, "
  SELECT p.source_id, p.titulo, p.editora, p.pais
  FROM issns AS i
  INNER JOIN periodicos AS p ON p.source_id = i.source_id
  WHERE i.issn = :issn", params = list(issn = "00092665"))

# 5. SJR e percentil desse periódico em cada ano e área -----------------------
dbGetQuery(conexao, "
  SELECT c.ano, ar.nome AS area, s.sjr, s.quartil, c.percentil
  FROM classificacoes AS c
  INNER JOIN sjr_anual AS s  ON s.source_id = c.source_id AND s.ano = c.ano
  INNER JOIN areas     AS ar ON ar.area_id  = c.area_id
  WHERE c.source_id = :fonte
  ORDER BY c.ano, ar.nome", params = list(fonte = 23340))

# 6. Quantos periódicos com percentil por área em 2025 ------------------------
dbGetQuery(conexao, "
  SELECT ar.nome AS area,
         COUNT(*)            AS periodicos,
         COUNT(c.percentil)  AS com_percentil,
         ROUND(AVG(s.sjr), 3) AS sjr_medio
  FROM classificacoes AS c
  INNER JOIN areas     AS ar ON ar.area_id = c.area_id
  INNER JOIN sjr_anual AS s  ON s.source_id = c.source_id AND s.ano = c.ano
  WHERE c.ano = 2025
  GROUP BY ar.nome
  ORDER BY periodicos DESC")

# 7. Os 10 maiores SJR de uma área e ano, com o percentil ---------------------
dbGetQuery(conexao, "
  SELECT p.titulo, s.sjr, c.percentil
  FROM classificacoes AS c
  INNER JOIN areas      AS ar ON ar.area_id  = c.area_id
  INNER JOIN sjr_anual  AS s  ON s.source_id = c.source_id AND s.ano = c.ano
  INNER JOIN periodicos AS p  ON p.source_id = c.source_id
  WHERE ar.nome = :area AND c.ano = :ano
  ORDER BY s.sjr DESC
  LIMIT 10", params = list(area = "Mathematics", ano = 2025))

# 8. Conferir um percentil "à mão" -------------------------------------------
# PERCENTRANK.INC = (quantos SJR do grupo são MENORES) / (n - 1), cortado em
# 3 casas. Aqui a conta é refeita só com COUNT, sem função de janela, para um
# periódico (Chemical Reviews, Chemistry, 2025), e comparada com o gravado.
dbGetQuery(conexao, "
  SELECT alvo.sjr,
         (SELECT COUNT(*) FROM classificacoes AS c2
            INNER JOIN sjr_anual AS s2 ON s2.source_id = c2.source_id AND s2.ano = c2.ano
           WHERE c2.ano = alvo.ano AND c2.area_id = alvo.area_id
             AND s2.sjr < alvo.sjr) AS menores,
         (SELECT COUNT(*) FROM classificacoes AS c2
            INNER JOIN sjr_anual AS s2 ON s2.source_id = c2.source_id AND s2.ano = c2.ano
           WHERE c2.ano = alvo.ano AND c2.area_id = alvo.area_id
             AND s2.sjr IS NOT NULL) AS n,
         alvo.percentil AS percentil_gravado
  FROM (SELECT c.ano, c.area_id, s.sjr, c.percentil
        FROM classificacoes AS c
        INNER JOIN sjr_anual AS s ON s.source_id = c.source_id AND s.ano = c.ano
        INNER JOIN areas     AS ar ON ar.area_id = c.area_id
        WHERE c.source_id = 23340 AND c.ano = 2025 AND ar.nome = 'Chemistry') AS alvo")
# percentil = trunc(menores / (n - 1), 3 casas)

dbDisconnect(conexao)
