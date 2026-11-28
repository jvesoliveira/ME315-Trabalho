# =============================================================================
# identificacao_periodicos.R
# -----------------------------------------------------------------------------
# Relaciona cada artigo do Lattes a um periódico do Scimago e busca os
# indicadores no SQLite. Ordem (seção 6):
#
#   1. ISSN  -> 1 periódico: aceito automaticamente
#            -> mais de 1 periódico: conflito, o docente escolhe
#            -> nenhum: vai para o título
#   2. Título padronizado
#            -> ISSN ausente no XML e 1 periódico: aceito automaticamente
#            -> ISSN informado mas não encontrado, e 1 periódico pelo título:
#               o ISSN do XML não bate com o do periódico (conflito ISSN x
#               título), então NÃO é aceito sozinho: o docente confirma
#            -> mais de 1 periódico: o docente escolhe entre os candidatos
#            -> nenhum: periódico não identificado (sem pontuação)
#
# Os artigos da sessão vão para tabelas TEMPORÁRIAS do SQLite (TEMP TABLE):
# elas só existem nesta conexão e somem quando o docente sai, então nenhum
# dado do docente fica gravado no arquivo do banco.
# =============================================================================

identificar_periodicos <- function(conexao, artigos) {
  dbWriteTable(conexao, "artigos_sessao",
               artigos[, c("artigo_id", "issn_padronizado", "periodico_padronizado")],
               temporary = TRUE, overwrite = TRUE)

  # --- 1. Correspondência por ISSN ----------------------------------------
  # INNER JOIN entre os artigos e a tabela de ISSNs; GROUP BY conta quantos
  # periódicos diferentes cada ISSN encontrou.
  por_issn <- dbGetQuery(conexao, "
    SELECT a.artigo_id, i.source_id
    FROM artigos_sessao AS a
    INNER JOIN issns AS i ON i.issn = a.issn_padronizado
    ORDER BY a.artigo_id, i.source_id")

  # --- 2. Correspondência por título padronizado ---------------------------
  por_titulo <- dbGetQuery(conexao, "
    SELECT a.artigo_id, p.source_id
    FROM artigos_sessao AS a
    INNER JOIN periodicos AS p ON p.titulo_padronizado = a.periodico_padronizado
    WHERE a.periodico_padronizado IS NOT NULL AND a.periodico_padronizado <> ''
    ORDER BY a.artigo_id, p.source_id")

  # --- 3. Decisão artigo a artigo ------------------------------------------
  correspondencias <- do.call(rbind, lapply(seq_len(nrow(artigos)), function(i) {
    decidir_correspondencia(
      artigo = artigos[i, ],
      fontes_issn = por_issn$source_id[por_issn$artigo_id == artigos$artigo_id[i]],
      fontes_titulo = por_titulo$source_id[por_titulo$artigo_id == artigos$artigo_id[i]]
    )
  }))
  if (is.null(correspondencias)) correspondencias <- correspondencia_vazia()

  # --- 4. Candidatos (para a tela de revisão) ------------------------------
  candidatos <- rbind(
    if (nrow(por_issn)) data.frame(por_issn, origem = "ISSN"),
    if (nrow(por_titulo)) data.frame(por_titulo, origem = "título")
  )
  if (is.null(candidatos)) {
    candidatos <- data.frame(artigo_id = integer(), source_id = numeric(), origem = character())
  }
  candidatos <- candidatos[!duplicated(candidatos[, c("artigo_id", "source_id")]), ]

  # --- 5. Indicadores de todos os periódicos envolvidos ---------------------
  fontes <- unique(c(candidatos$source_id))
  # Tudo é buscado de uma vez, inclusive para os candidatos ainda não
  # escolhidos: quando o docente escolhe um candidato, não há nova consulta.
  indicadores <- buscar_indicadores(conexao, fontes)
  resumo <- buscar_resumo_periodicos(conexao, indicadores)
  dados_periodicos <- buscar_dados_periodicos(conexao, fontes)

  list(
    correspondencias = correspondencias,
    candidatos = merge(candidatos, dados_periodicos, by = "source_id", all.x = TRUE),
    indicadores = indicadores,
    resumo_periodicos = merge(dados_periodicos, resumo$resumo, by = "source_id", all.x = TRUE),
    percentis_anuais = resumo$anuais
  )
}

correspondencia_vazia <- function() {
  data.frame(artigo_id = integer(), source_id = numeric(), metodo = character(),
             situacao = character(), pendencia = character(), stringsAsFactors = FALSE)
}

# Regra de decisão de UM artigo (separada para poder ser testada sozinha)
decidir_correspondencia <- function(artigo, fontes_issn, fontes_titulo) {
  fontes_issn <- unique(fontes_issn)
  fontes_titulo <- unique(fontes_titulo)
  issn_informado <- !is.na(artigo$issn_padronizado)
  pendencias <- character()
  if (!is.na(artigo$issn_original) && !issn_informado) {
    pendencias <- c(pendencias, "ISSN do Lattes em formato inválido")
  } else if (issn_informado && !isTRUE(artigo$issn_digito_ok)) {
    pendencias <- c(pendencias, "ISSN do Lattes com dígito verificador inválido")
  }

  resultado <- function(source_id, metodo, situacao) {
    data.frame(artigo_id = artigo$artigo_id, source_id = source_id, metodo = metodo,
               situacao = situacao,
               pendencia = if (length(pendencias)) paste(pendencias, collapse = "; ") else NA_character_,
               stringsAsFactors = FALSE)
  }

  if (length(fontes_issn) == 1) {
    if (length(fontes_titulo) > 0 && !(fontes_issn %in% fontes_titulo)) {
      pendencias <- c(pendencias, paste(
        "o título informado corresponde a outro periódico do Scimago;",
        "prevaleceu o ISSN"))
    }
    return(resultado(fontes_issn, "ISSN", "identificado"))
  }
  if (length(fontes_issn) > 1) {
    pendencias <- c(pendencias, "ISSN ligado a mais de um periódico no Scimago")
    return(resultado(NA_real_, "ISSN", "escolha_necessaria"))
  }
  # Sem correspondência por ISSN: busca pelo título
  if (length(fontes_titulo) == 1 && !issn_informado) {
    return(resultado(fontes_titulo, "título", "identificado"))
  }
  if (length(fontes_titulo) == 1 && issn_informado) {
    pendencias <- c(pendencias, paste(
      "ISSN do Lattes não encontrado; o título corresponde a um periódico",
      "com outro ISSN (confirmar)"))
    return(resultado(NA_real_, "título", "confirmacao_necessaria"))
  }
  if (length(fontes_titulo) > 1) {
    pendencias <- c(pendencias, paste(length(fontes_titulo),
                                      "periódicos com o mesmo título (escolher)"))
    return(resultado(NA_real_, "título", "escolha_necessaria"))
  }
  pendencias <- c(pendencias, "periódico não encontrado no Scimago (por ISSN nem por título)")
  resultado(NA_real_, "nenhum", "nao_identificado")
}

# Indicadores (SJR e percentil) de 2022-2025 dos periódicos pedidos.
# Usa uma tabela temporária com os source_id e um INNER JOIN, em vez de
# montar um "IN (...)" gigante com texto colado (que seria frágil).
buscar_indicadores <- function(conexao, fontes) {
  dbWriteTable(conexao, "fontes_sessao", data.frame(source_id = as.numeric(fontes)),
               temporary = TRUE, overwrite = TRUE)
  if (length(fontes) == 0) {
    return(data.frame(source_id = numeric(), ano = integer(), area = character(),
                      sjr = numeric(), percentil = numeric(), area_consta = integer()))
  }
  dbGetQuery(conexao, "
    SELECT c.source_id, c.ano, ar.nome AS area, s.sjr, c.percentil,
           c.area_consta_na_coluna_areas AS area_consta
    FROM fontes_sessao AS f
    INNER JOIN classificacoes AS c  ON c.source_id = f.source_id
    INNER JOIN sjr_anual      AS s  ON s.source_id = c.source_id AND s.ano = c.ano
    INNER JOIN areas          AS ar ON ar.area_id  = c.area_id
    WHERE c.ano BETWEEN :ano_inicial AND :ano_final
    ORDER BY c.source_id, c.ano, ar.nome",
    params = list(ano_inicial = min(parametros_avaliacao$anos_sjr),
                  ano_final = max(parametros_avaliacao$anos_sjr)))
}

buscar_dados_periodicos <- function(conexao, fontes) {
  if (length(fontes) == 0) {
    return(data.frame(source_id = numeric(), titulo_scimago = character(),
                      issns_scimago = character(), editora = character()))
  }
  # (usa a tabela temporária fontes_sessao criada em buscar_indicadores)
  # GROUP_CONCAT junta os ISSNs de cada periódico em um texto só
  dbGetQuery(conexao, "
    SELECT p.source_id, p.titulo AS titulo_scimago,
           GROUP_CONCAT(i.issn, ', ') AS issns_scimago, p.editora
    FROM fontes_sessao AS f
    INNER JOIN periodicos AS p ON p.source_id = f.source_id
    LEFT JOIN issns AS i ON i.source_id = p.source_id
    GROUP BY p.source_id, p.titulo, p.editora")
}

# -----------------------------------------------------------------------------
# Resumo por periódico (agregações em SQL):
#   percentil_maximo  = MAX sobre anos e áreas  -> é o p_i do Case
#   percentis anuais  = MAX de cada ano (usados nos desempates entre periódicos)
# Depende da tabela temporária fontes_sessao criada em buscar_indicadores().
# -----------------------------------------------------------------------------
buscar_resumo_periodicos <- function(conexao, indicadores) {
  parametros_anos <- list(ano_inicial = min(parametros_avaliacao$anos_sjr),
                          ano_final = max(parametros_avaliacao$anos_sjr))
  # COUNT(c.percentil) conta só os não nulos: registros com SJR ausente não
  # entram no máximo nem viram zero.
  resumo <- dbGetQuery(conexao, "
    SELECT c.source_id,
           MAX(c.percentil)   AS percentil_maximo,
           COUNT(c.percentil) AS registros_validos
    FROM fontes_sessao AS f
    INNER JOIN classificacoes AS c ON c.source_id = f.source_id
    WHERE c.ano BETWEEN :ano_inicial AND :ano_final
    GROUP BY c.source_id", params = parametros_anos)

  anuais <- dbGetQuery(conexao, "
    SELECT c.source_id, c.ano, MAX(c.percentil) AS percentil
    FROM fontes_sessao AS f
    INNER JOIN classificacoes AS c ON c.source_id = f.source_id
    WHERE c.ano BETWEEN :ano_inicial AND :ano_final
      AND c.percentil IS NOT NULL
    GROUP BY c.source_id, c.ano
    ORDER BY c.source_id, c.ano", params = parametros_anos)

  # Em que ano(s) e área(s) o máximo apareceu (para o relatório)
  resumo$onde_maximo <- vapply(seq_len(nrow(resumo)), function(i) {
    if (is.na(resumo$percentil_maximo[i])) return(NA_character_)
    linhas <- indicadores[indicadores$source_id == resumo$source_id[i] &
                            !is.na(indicadores$percentil) &
                            indicadores$percentil == resumo$percentil_maximo[i], ]
    paste(paste0(linhas$ano, " (", linhas$area, ")"), collapse = "; ")
  }, character(1))
  resumo$sjr_no_maximo <- vapply(seq_len(nrow(resumo)), function(i) {
    linhas <- indicadores[indicadores$source_id == resumo$source_id[i] &
                            !is.na(indicadores$percentil) &
                            indicadores$percentil %in% resumo$percentil_maximo[i], ]
    if (nrow(linhas) == 0) NA_real_ else linhas$sjr[1]
  }, numeric(1))

  list(resumo = resumo, anuais = anuais)
}
