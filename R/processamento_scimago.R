# =============================================================================
# processamento_scimago.R
# -----------------------------------------------------------------------------
# Importa os 108 CSVs do Scimago (2022-2025 x 27 áreas) para o SQLite e
# calcula os percentis (PERCENTRANK.INC) dentro do próprio banco, com SQL.
#
# Isto roda UMA vez (scripts/construir_banco.R), e não a cada acesso de
# docente: a aplicação só consulta o banco pronto. Assim nenhum CSV é lido
# durante o uso da plataforma.
#
# Pacote novo: readr (read_delim lê arquivos grandes bem mais rápido que o
# read.csv do R base e deixa declarar o separador e o decimal).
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
# 2. Ler um CSV, validando a estrutura antes de usar
# -----------------------------------------------------------------------------
ler_csv_scimago <- function(caminho, ano) {
  dados <- readr::read_delim(
    caminho,
    delim = ";",
    col_types = readr::cols(.default = readr::col_character()), # converto depois
    locale = readr::locale(encoding = "UTF-8"), # readr ignora BOM sozinho
    na = character(), # "" continua "", trato ausentes eu mesmo
    name_repair = "minimal", # não renomear a 2ª coluna "Publisher"
    progress = FALSE,
    show_col_types = FALSE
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
  problemas <- readr::problems(dados)
  if (nrow(problemas) > 0) {
    stop("Linhas mal formadas em '", basename(caminho), "'")
  }

  # Ficamos só com as colunas usadas pelo projeto (por posição, já validada).
  data.frame(
    source_id = as.numeric(dados[[2]]), # até 11 dígitos: numeric, não integer
    titulo = dados[[3]],
    tipo = dados[[4]],
    issn_texto = dados[[5]],
    editora = dados[[6]],
    sjr = converter_decimal_virgula(dados[[9]]), # "9,137" -> 9.137
    quartil = dados[[10]],
    pais = dados[[21]],
    categorias = dados[[25]],
    areas_coluna = dados[[26]],
    stringsAsFactors = FALSE
  )
}

# -----------------------------------------------------------------------------
# 3. Importação completa
# -----------------------------------------------------------------------------
importar_scimago <- function(conexao,
                             pasta = parametros_sistema$pasta_scimago,
                             mensagens = TRUE) {
  avisar <- function(...) if (mensagens) message(...)
  arquivos <- listar_arquivos_scimago(pasta)
  avisar("Arquivos encontrados: ", nrow(arquivos))

  # Cada CSV é lido uma única vez; as partes são empilhadas no fim.
  partes <- vector("list", nrow(arquivos))
  auditoria <- vector("list", nrow(arquivos))
  for (i in seq_len(nrow(arquivos))) {
    dados <- ler_csv_scimago(arquivos$caminho[i], arquivos$ano[i])
    eh_periodico <- dados$tipo == parametros_avaliacao$tipo_periodico_aceito
    dados <- dados[eh_periodico, ]
    dados$ano <- arquivos$ano[i]
    dados$area <- arquivos$area[i]
    partes[[i]] <- dados
    auditoria[[i]] <- data.frame(
      arquivo = arquivos$arquivo[i], ano = arquivos$ano[i], area = arquivos$area[i],
      linhas_lidas = length(eh_periodico),
      linhas_descartadas_tipo = sum(!eh_periodico),
      linhas_sem_sjr = sum(is.na(dados$sjr)),
      stringsAsFactors = FALSE
    )
  }
  scimago <- do.call(rbind, partes)
  auditoria <- do.call(rbind, auditoria)
  avisar("Linhas do tipo journal: ", nrow(scimago),
         " | descartadas por tipo: ", sum(auditoria$linhas_descartadas_tipo))

  validar_scimago(scimago)

  # Título limpo (sem entidades HTML) e padronizado para busca
  scimago$titulo <- decodificar_entidades_html(scimago$titulo)

  # Decisão A: a área do arquivo consta na coluna "Areas"?
  areas_listadas <- strsplit(scimago$areas_coluna, ";\\s*")
  scimago$area_consta <- as.integer(mapply(function(area, lista) area %in% trimws(lista),
                                           scimago$area, areas_listadas))

  # --- Tabelas -------------------------------------------------------------
  areas <- data.frame(area_id = seq_along(sort(unique(scimago$area))),
                      nome = sort(unique(scimago$area)))
  scimago$area_id <- match(scimago$area, areas$nome)

  # Um registro por periódico: uso a linha do ano mais recente
  scimago <- scimago[order(scimago$source_id, -scimago$ano), ]
  primeira <- !duplicated(scimago$source_id)
  periodicos <- data.frame(
    source_id = scimago$source_id[primeira],
    titulo = scimago$titulo[primeira],
    titulo_padronizado = padronizar_titulo(scimago$titulo[primeira]),
    editora = ifelse(scimago$editora[primeira] == "", NA, scimago$editora[primeira]),
    tipo = scimago$tipo[primeira],
    pais = scimago$pais[primeira],
    areas_atuais = scimago$areas_coluna[primeira],
    categorias_atuais = scimago$categorias[primeira]
  )

  # ISSNs: "0003486X, 19398980" vira duas linhas
  lista_issn <- strsplit(scimago$issn_texto[primeira], ",")
  issns <- data.frame(
    issn = padronizar_issn(trimws(unlist(lista_issn))), # "-" vira NA
    source_id = rep(periodicos$source_id, lengths(lista_issn))
  )
  issns <- unique(issns[!is.na(issns$issn), ])

  # SJR por (periódico, ano): é o mesmo em todas as áreas (validado acima)
  chave_ano <- paste(scimago$source_id, scimago$ano)
  sjr_anual <- scimago[!duplicated(chave_ano), c("source_id", "ano", "sjr", "quartil")]
  sjr_anual$quartil[sjr_anual$quartil %in% c("", "-")] <- NA

  classificacoes <- data.frame(
    source_id = scimago$source_id, ano = scimago$ano, area_id = scimago$area_id,
    area_consta_na_coluna_areas = scimago$area_consta,
    percentil_exato = NA_real_, percentil = NA_real_
  )

  auditoria$area_id <- match(auditoria$area, areas$nome)
  auditoria$importado_em <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  auditoria$area <- NULL

  # --- Gravação (tudo ou nada, dentro de uma transação) --------------------
  dbWithTransaction(conexao, {
    for (tabela in c("avaliacoes_artigos", "avaliacoes", "classificacoes",
                     "sjr_anual", "issns", "arquivos_importados",
                     "periodicos", "areas")) {
      dbExecute(conexao, paste("DELETE FROM", tabela))
    }
    dbAppendTable(conexao, "areas", areas)
    dbAppendTable(conexao, "periodicos", periodicos)
    dbAppendTable(conexao, "issns", issns)
    dbAppendTable(conexao, "sjr_anual", sjr_anual)
    dbAppendTable(conexao, "classificacoes", classificacoes)
    dbAppendTable(conexao, "arquivos_importados", auditoria)
    calcular_percentis_sql(conexao)
  })
  dbExecute(conexao, "ANALYZE") # estatísticas para o otimizador de consultas

  avisar("Periódicos: ", nrow(periodicos), " | ISSNs: ", nrow(issns),
         " | classificações (periódico x ano x área): ", nrow(classificacoes))
  invisible(list(periodicos = nrow(periodicos), classificacoes = nrow(classificacoes)))
}

# -----------------------------------------------------------------------------
# Validações (Etapa 1 mostrou que passam; o código confere de novo para o caso
# de os CSVs serem trocados no futuro)
# -----------------------------------------------------------------------------
validar_scimago <- function(scimago) {
  if (anyNA(scimago$source_id)) stop("Há Sourceid vazio ou não numérico.")

  # (Sourceid, ano, área) não pode repetir
  chave <- paste(scimago$source_id, scimago$ano, scimago$area)
  if (anyDuplicated(chave)) {
    stop("Sourceid repetido dentro de um mesmo arquivo: ",
         paste(head(chave[duplicated(chave)], 5), collapse = "; "))
  }

  # O SJR de um periódico num ano deve ser o mesmo em todas as áreas.
  # Se não for, a modelagem sjr_anual (source_id, ano) estaria errada.
  sjr_texto <- ifelse(is.na(scimago$sjr), "NA", format(scimago$sjr, digits = 10))
  distintos <- tapply(sjr_texto, paste(scimago$source_id, scimago$ano),
                      function(x) length(unique(x)))
  if (any(distintos > 1)) {
    stop("SJR diferente entre áreas para o mesmo periódico e ano: ",
         paste(head(names(distintos)[distintos > 1], 5), collapse = "; "))
  }

  # Título, tipo e ISSN devem ser estáveis entre arquivos
  for (coluna in c("titulo", "tipo", "issn_texto")) {
    variacoes <- tapply(scimago[[coluna]], scimago$source_id, function(x) length(unique(x)))
    if (any(variacoes > 1)) {
      warning("Sourceids com '", coluna, "' diferente entre arquivos: ",
              sum(variacoes > 1), ". Será usado o valor do ano mais recente.")
    }
  }
  invisible(TRUE)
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
