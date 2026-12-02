# =============================================================================
# processamento_scimago.R
# -----------------------------------------------------------------------------
# Funções de apoio à construção do banco a partir dos 108 CSVs do Scimago
# (2022-2025 x 27 áreas).
#
# A MANIPULAÇÃO DOS DADOS É FEITA EM SQL, de forma visível, no documento
# scripts/manipulacao_banco.qmd (abra no RStudio e rode chunk a chunk).
# Aqui fica só o que o SQLite não sabe fazer sozinho:
#   1. listar os arquivos e tirar ano e área do nome do arquivo;
#   2. ler cada CSV (separador ";", aspas, BOM) e conferir as colunas;
#   3. a função calcular_percentis_sql(), usada pelos testes automáticos
#      (é o mesmo SQL do documento, com os parâmetros como argumentos).
#
# Leitura com read.table do R base (sem readr), para não depender de pacotes
# com bibliotecas compiladas que o Windows pode bloquear.
# =============================================================================

# Colunas esperadas, na ordem em que aparecem nos CSVs inspecionados na
# Etapa 1. "Total Docs. (AAAA)" muda de nome a cada ano, por isso é testada
# com expressão regular. "Publisher" aparece duas vezes (colunas 6 e 23).
colunas_esperadas_scimago <- c(
  "Rank", "Sourceid", "Title", "Type", "Issn", "Publisher", "Open Access",
  "Open Access Diamond", "SJR", "SJR Best Quartile", "H index",
  "Total Docs. (AAAA)", "Total Docs. (3years)", "Total Refs.",
  "Total Citations (3years)", "Citable Docs. (3years)",
  "Citations / Doc. (2years)", "Ref. / Doc.", "%Female", "Overton", "Country",
  "Region", "Publisher", "Coverage", "Categories", "Areas"
)

# -----------------------------------------------------------------------------
# 1. Localizar os arquivos e tirar ano e área do nome
# -----------------------------------------------------------------------------
# Na Etapa 1, 40 dos 108 nomes tinham DOIS espaços entre o ano e "Subject".
# Por isso a expressão usa " +" (um ou mais espaços).
listar_arquivos_scimago <- function(pasta = parametros_sistema$pasta_scimago) {
  arquivos <- list.files(pasta, pattern = "\\.csv$", full.names = TRUE)
  padrao <- "^scimagojr ([0-9]{4}) +Subject Area - (.+)\\.csv$"
  nomes <- basename(arquivos)
  reconhecidos <- grepl(padrao, nomes)
  if (any(!reconhecidos)) {
    warning("Arquivos ignorados (nome fora do padrão): ",
            paste(nomes[!reconhecidos], collapse = ", "))
  }
  tabela <- data.frame(
    caminho = arquivos[reconhecidos],
    arquivo = nomes[reconhecidos],
    ano = as.integer(sub(padrao, "\\1", nomes[reconhecidos])),
    area = sub(padrao, "\\2", nomes[reconhecidos]),
    stringsAsFactors = FALSE
  )
  tabela <- tabela[tabela$ano %in% parametros_avaliacao$anos_sjr, ]
  if (nrow(tabela) == 0) stop("Nenhum CSV do Scimago encontrado em ", pasta)

  # Conferência: mesmo número de áreas em todos os anos
  por_ano <- table(tabela$ano)
  if (length(unique(por_ano)) > 1 ||
      length(por_ano) != length(parametros_avaliacao$anos_sjr)) {
    warning("Quantidade de arquivos por ano diferente do esperado: ",
            paste(names(por_ano), por_ano, sep = "=", collapse = ", "))
  }
  tabela[order(tabela$ano, tabela$area), ]
}

# -----------------------------------------------------------------------------
# 2. Ler um CSV SEM transformar nada (tudo como texto)
# -----------------------------------------------------------------------------
# A conversão de tipos ("9,137" -> 9.137), o filtro de periódicos, a divisão
# dos ISSNs etc. são feitos depois, em SQL. Aqui só conferimos a estrutura e
# devolvemos as colunas que o projeto usa, com nomes sem espaço.
ler_csv_scimago_bruto <- function(caminho, ano, area) {
  # read.table do R base (sem pacotes extras): separador ";", textos entre
  # aspas, tudo como texto, e "UTF-8-BOM" descarta o BOM do início do arquivo
  dados <- utils::read.table(
    caminho,
    header = TRUE,
    sep = ";",
    quote = "\"",
    colClasses = "character", # tudo texto
    fileEncoding = "UTF-8-BOM",
    encoding = "UTF-8",
    na.strings = character(), # "" continua "", o SQL decide o que é ausente
    check.names = FALSE, # não renomear a 2ª coluna "Publisher"
    comment.char = "",
    strip.white = FALSE,
    stringsAsFactors = FALSE
  )
  nomes <- names(dados)
  nomes_comparaveis <- sub("^Total Docs\\. \\([0-9]{4}\\)$", "Total Docs. (AAAA)", nomes)
  if (!identical(nomes_comparaveis, colunas_esperadas_scimago)) {
    stop("Estrutura inesperada em '", basename(caminho), "'. Colunas: ",
         paste(nomes, collapse = " | "))
  }
  if (nomes[12] != sprintf("Total Docs. (%d)", ano)) {
    stop("O ano do nome do arquivo não bate com a coluna ", nomes[12],
         " em '", basename(caminho), "'")
  }
  # Linha mal formada: o read.table já para com erro ("line X did not have
  # 26 elements"), então não é preciso conferir de novo aqui.

  # Colunas escolhidas pela posição (já validada acima)
  data.frame(
    arquivo = basename(caminho),
    ano = as.integer(ano),
    area = area,
    sourceid = dados[[2]],
    title = dados[[3]],
    type = dados[[4]],
    issn = dados[[5]],
    publisher = dados[[6]],
    sjr = dados[[9]],
    sjr_best_quartile = dados[[10]],
    country = dados[[21]],
    categories = dados[[25]],
    areas = dados[[26]],
    stringsAsFactors = FALSE
  )
}

# -----------------------------------------------------------------------------
# 3. Carregar todos os CSVs numa tabela de ENTRADA do SQLite (scimago_bruto)
# -----------------------------------------------------------------------------
# É uma tabela TEMPORÁRIA: existe só nesta conexão e some quando ela fecha,
# então o arquivo .sqlite final fica só com as tabelas tratadas.
carregar_scimago_bruto <- function(conexao, pasta = parametros_sistema$pasta_scimago) {
  arquivos <- listar_arquivos_scimago(pasta)
  partes <- lapply(seq_len(nrow(arquivos)), function(i) {
    ler_csv_scimago_bruto(arquivos$caminho[i], arquivos$ano[i], arquivos$area[i])
  })
  dbWriteTable(conexao, "scimago_bruto", do.call(rbind, partes),
               temporary = TRUE, overwrite = TRUE)
  invisible(nrow(arquivos))
}

# -----------------------------------------------------------------------------
# 4. Percentis com SQL (equivalente ao PERCENTRANK.INC do Excel)
# -----------------------------------------------------------------------------
# PERCENTRANK.INC(matriz; x) = (quantidade de valores MENORES que x) / (n - 1)
#
# No SQL, a função de janela RANK() devolve 1 + (quantidade de valores menores),
# e dá o mesmo posto a valores empatados, exatamente como o Excel trata empates.
# "PARTITION BY ano, area_id" faz a conta separada para cada ano e área.
#
# Truncamento: o Excel corta em 3 casas (0,6667 vira 0,666). Para não depender
# de arredondamento de ponto flutuante, a conta é feita com INTEIROS:
#   (menores * 1000) / (n - 1)   -> divisão inteira no SQLite = truncamento
# e só depois dividida por 1000.0.
calcular_percentis_sql <- function(conexao,
                                   casas = parametros_avaliacao$casas_decimais_percentil,
                                   manter_area_fora = parametros_avaliacao$manter_area_fora_da_coluna_areas) {
  dbExecute(conexao, "UPDATE classificacoes SET percentil_exato = NULL, percentil = NULL")

  expressao_percentil <- if (is.na(casas)) {
    "CAST(postos.menores AS REAL) / postos.n_menos_1"
  } else {
    sprintf("CAST((postos.menores * %d) / postos.n_menos_1 AS REAL) / %d",
            10L^casas, 10L^casas)
  }

  sql <- sprintf("
    WITH validos AS (
      -- só periódicos do tipo journal com SJR preenchido entram no grupo;
      -- SJR ausente NÃO vira zero, simplesmente fica fora (seção 3.3)
      SELECT c.source_id, c.ano, c.area_id, s.sjr
      FROM classificacoes AS c
      INNER JOIN sjr_anual  AS s ON s.source_id = c.source_id AND s.ano = c.ano
      INNER JOIN periodicos AS p ON p.source_id = c.source_id
      WHERE s.sjr IS NOT NULL
        AND p.tipo = :tipo
        AND (c.area_consta_na_coluna_areas = 1 OR :manter_area_fora = 1)
    ),
    postos AS (
      SELECT source_id, ano, area_id,
             RANK()   OVER (PARTITION BY ano, area_id ORDER BY sjr) - 1 AS menores,
             COUNT(*) OVER (PARTITION BY ano, area_id) - 1              AS n_menos_1
      FROM validos
    )
    UPDATE classificacoes
    SET percentil_exato = CASE WHEN postos.n_menos_1 > 0
                               THEN CAST(postos.menores AS REAL) / postos.n_menos_1 END,
        percentil       = CASE WHEN postos.n_menos_1 > 0 THEN %s END
    FROM postos
    WHERE classificacoes.source_id = postos.source_id
      AND classificacoes.ano       = postos.ano
      AND classificacoes.area_id   = postos.area_id",
    expressao_percentil)

  dbExecute(conexao, sql, params = list(
    tipo = parametros_avaliacao$tipo_periodico_aceito,
    manter_area_fora = as.integer(manter_area_fora)
  ))
}
