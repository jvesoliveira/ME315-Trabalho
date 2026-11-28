# =============================================================================
# conexao_banco.R
# -----------------------------------------------------------------------------
# Funções para abrir e fechar a conexão com o SQLite e para criar o esquema.
#
# Pacotes:
#   - DBI: interface genérica de bancos de dados em R (dbConnect, dbGetQuery...)
#   - RSQLite: o "driver" que faz o DBI conversar com um arquivo SQLite
# =============================================================================

library(DBI)
library(RSQLite)

# Abre a conexão com o banco. "somente_leitura = TRUE" é usado pela aplicação:
# o banco do Scimago é montado uma vez (scripts/construir_banco.R) e a interface
# só consulta. Isso evita que um erro na interface altere os dados de referência.
conectar_banco <- function(caminho = parametros_sistema$caminho_banco,
                           somente_leitura = FALSE) {
  if (somente_leitura && !file.exists(caminho)) {
    stop(
      "Banco não encontrado em '", caminho, "'. ",
      "Rode primeiro: Rscript scripts/construir_banco.R"
    )
  }
  modo <- if (somente_leitura) RSQLite::SQLITE_RO else RSQLite::SQLITE_RWC
  # bigint = "numeric": alguns Sourceid têm 11 dígitos (passam do limite do
  # inteiro de 32 bits do R), então eles voltam do banco como número decimal.
  conexao <- dbConnect(RSQLite::SQLite(), caminho, flags = modo, bigint = "numeric")
  # O SQLite só respeita FOREIGN KEY se isso for ligado em cada conexão.
  dbExecute(conexao, "PRAGMA foreign_keys = ON")
  conexao
}

desconectar_banco <- function(conexao) {
  if (!is.null(conexao) && dbIsValid(conexao)) dbDisconnect(conexao)
}

# -----------------------------------------------------------------------------
# Esquema relacional (decidido na Etapa 2 a partir dos testes da Etapa 1)
#
#   areas            1 linha por área do Scimago (27)
#   periodicos       1 linha por periódico (Sourceid é estável entre anos/áreas)
#   issns            1 ou 2 ISSNs por periódico
#   sjr_anual        SJR de um periódico em um ano (é o mesmo em todas as áreas)
#   classificacoes   em quais áreas o periódico estava em cada ano + percentil
#   arquivos_importados  registro de auditoria da importação de cada CSV
#   avaliacoes / avaliacoes_artigos  resultados (só se a persistência for ligada)
# -----------------------------------------------------------------------------
comandos_criacao_esquema <- c(
  "CREATE TABLE IF NOT EXISTS areas (
     area_id INTEGER PRIMARY KEY,
     nome    TEXT NOT NULL UNIQUE
   )",

  "CREATE TABLE IF NOT EXISTS periodicos (
     source_id          INTEGER PRIMARY KEY,   -- Sourceid do Scimago
     titulo             TEXT NOT NULL,         -- título já sem entidades HTML
     titulo_padronizado TEXT NOT NULL,         -- usado na busca por título
     editora            TEXT,
     tipo               TEXT NOT NULL,
     pais               TEXT,
     areas_atuais       TEXT,                  -- coluna 'Areas' (auditoria)
     categorias_atuais  TEXT                   -- coluna 'Categories' (auditoria)
   )",

  # A chave é (issn, source_id) e não só issn: assim o banco ACEITA um ISSN
  # ligado a dois periódicos, e a identificação detecta esse conflito
  # (COUNT(DISTINCT source_id) > 1) em vez de a importação falhar.
  # Nos CSVs atuais isso não acontece (verificado na Etapa 1).
  "CREATE TABLE IF NOT EXISTS issns (
     issn      TEXT NOT NULL,                  -- 8 caracteres, sem hífen
     source_id INTEGER NOT NULL REFERENCES periodicos(source_id),
     PRIMARY KEY (issn, source_id)
   )",

  "CREATE TABLE IF NOT EXISTS sjr_anual (
     source_id INTEGER NOT NULL REFERENCES periodicos(source_id),
     ano       INTEGER NOT NULL,
     sjr       REAL,                           -- NULL quando o CSV vem vazio
     quartil   TEXT,
     PRIMARY KEY (source_id, ano)
   )",

  "CREATE TABLE IF NOT EXISTS classificacoes (
     source_id   INTEGER NOT NULL REFERENCES periodicos(source_id),
     ano         INTEGER NOT NULL,
     area_id     INTEGER NOT NULL REFERENCES areas(area_id),
     area_consta_na_coluna_areas INTEGER NOT NULL,  -- 1 = sim, 0 = não (decisão A)
     percentil_exato REAL,                     -- PERCENTRANK.INC sem truncar
     percentil       REAL,                     -- valor usado na pontuação
     PRIMARY KEY (source_id, ano, area_id)
   )",

  "CREATE TABLE IF NOT EXISTS arquivos_importados (
     arquivo            TEXT PRIMARY KEY,
     ano                INTEGER NOT NULL,
     area_id            INTEGER NOT NULL REFERENCES areas(area_id),
     linhas_lidas       INTEGER NOT NULL,
     linhas_descartadas_tipo INTEGER NOT NULL,
     linhas_sem_sjr     INTEGER NOT NULL,
     importado_em       TEXT NOT NULL
   )",

  "CREATE TABLE IF NOT EXISTS avaliacoes (
     avaliacao_id      INTEGER PRIMARY KEY AUTOINCREMENT,
     codigo            TEXT NOT NULL UNIQUE,
     email             TEXT NOT NULL,
     data_solicitacao  TEXT NOT NULL,
     inicio_janela     TEXT NOT NULL,
     duracao_anos      REAL NOT NULL,
     pontuacao         REAL NOT NULL,
     atingiu_criterio  INTEGER NOT NULL,
     criado_em         TEXT NOT NULL
   )",

  "CREATE TABLE IF NOT EXISTS avaliacoes_artigos (
     avaliacao_id INTEGER NOT NULL REFERENCES avaliacoes(avaliacao_id),
     ordem        INTEGER NOT NULL,
     titulo       TEXT NOT NULL,
     ano          INTEGER,
     source_id    INTEGER REFERENCES periodicos(source_id),
     percentil    REAL,
     contribuicao REAL NOT NULL,
     PRIMARY KEY (avaliacao_id, ordem)
   )",

  # Índices: as consultas da avaliação filtram por source_id e por
  # (ano, area_id); a busca por título filtra por titulo_padronizado.
  "CREATE INDEX IF NOT EXISTS idx_issns_source ON issns(source_id)",
  "CREATE INDEX IF NOT EXISTS idx_periodicos_titulo ON periodicos(titulo_padronizado)",
  "CREATE INDEX IF NOT EXISTS idx_classificacoes_grupo ON classificacoes(ano, area_id)"
)

criar_esquema <- function(conexao) {
  for (comando in comandos_criacao_esquema) dbExecute(conexao, comando)
  invisible(TRUE)
}
