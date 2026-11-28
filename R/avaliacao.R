# =============================================================================
# avaliacao.R
# -----------------------------------------------------------------------------
# Cálculo da pontuação P e montagem do objeto "resultado".
#
# O objeto resultado é a ÚNICA fonte usada pelo dashboard e pelo PDF. Assim
# não existem dois cálculos que possam divergir (seção 12).
# =============================================================================

# P = soma de p_i * I(p_i >= 0,25), para os artigos selecionados (até 4)
calcular_pontuacao <- function(tabela, selecionados,
                               parametros = parametros_avaliacao) {
  selecionados <- unique(selecionados)
  if (length(selecionados) > parametros$maximo_artigos) {
    stop("A seleção tem ", length(selecionados), " artigos; o máximo é ",
         parametros$maximo_artigos, ".")
  }
  escolhidos <- tabela[match(selecionados, tabela$artigo_id), ]
  escolhidos <- escolhidos[!is.na(escolhidos$artigo_id), ]
  percentil <- escolhidos$percentil_maximo
  contribui <- !is.na(percentil) & percentil >= parametros$percentil_minimo_artigo
  escolhidos$contribuicao <- ifelse(contribui, percentil, 0)

  pontuacao <- sum(escolhidos$contribuicao)
  # Os percentis têm 3 casas; somar números decimais em ponto flutuante pode
  # dar 1.2499999999. Arredondar em 9 casas evita esse falso "não atingiu".
  pontuacao <- round(pontuacao, 9)

  parcelas <- formatar_numero(escolhidos$contribuicao[escolhidos$contribuicao > 0])
  memoria <- if (length(parcelas) == 0) {
    "P = 0 (nenhum artigo selecionado com percentil >= 0,25)"
  } else {
    paste0("P = ", paste(parcelas, collapse = " + "), " = ", formatar_numero(pontuacao))
  }

  list(
    artigos = escolhidos,
    pontuacao = pontuacao,
    pontuacao_minima = parametros$pontuacao_minima,
    atingiu = pontuacao >= parametros$pontuacao_minima,
    memoria = memoria
  )
}

# -----------------------------------------------------------------------------
# montar_resultado(): reúne tudo o que o dashboard e o PDF mostram
# -----------------------------------------------------------------------------
montar_resultado <- function(email, identificacao_docente, periodo, tabela,
                             selecionados, observacoes_selecao = character(),
                             declaracoes = list(), licencas_xml = NULL,
                             data_avaliacao = Sys.time()) {
  pontuacao <- calcular_pontuacao(tabela, selecionados)
  resultado <- list(
    codigo = gerar_codigo_avaliacao(email, data_avaliacao),
    email = email,
    docente = identificacao_docente,
    data_avaliacao = data_avaliacao,
    periodo = periodo,
    artigos = tabela,
    selecao = pontuacao$artigos,
    pontuacao = pontuacao$pontuacao,
    pontuacao_minima = pontuacao$pontuacao_minima,
    atingiu = pontuacao$atingiu,
    memoria = pontuacao$memoria,
    declaracoes = declaracoes,
    parametros = parametros_avaliacao
  )
  resultado$pendencias <- listar_pendencias(resultado, observacoes_selecao, licencas_xml)
  resultado$limitacoes <- limitacoes_metodologicas(periodo)
  resultado
}

gerar_codigo_avaliacao <- function(email, momento) {
  base <- paste(email, format(momento, "%Y%m%d%H%M%OS3"))
  paste0("APO-", format(momento, "%Y%m%d"), "-",
         toupper(substr(sodium::bin2hex(sodium::hash(charToRaw(base))), 1, 6)))
}

texto_situacao <- function(resultado) {
  if (resultado$atingiu) "Atingiu o critério de pontuação" else "Não atingiu o critério de pontuação"
}

listar_pendencias <- function(resultado, observacoes_selecao, licencas_xml) {
  tabela <- resultado$artigos
  no_periodo <- tabela[tabela$no_periodo, ]
  itens <- character()
  adicionar <- function(condicao, texto) if (condicao) itens <<- c(itens, texto)

  for (situacao in c("nao_identificado", "sem_indicador", "pendente_escolha", "duplicata")) {
    linhas <- no_periodo[no_periodo$situacao_final == situacao, ]
    adicionar(nrow(linhas) > 0, paste0(
      rotulos_situacao[[situacao]], ": ",
      paste0("\"", linhas$titulo, "\" (", linhas$ano, ", ", linhas$periodico_original, ")",
             collapse = "; ")))
  }
  com_pendencia <- no_periodo[!is.na(no_periodo$pendencia) &
                                no_periodo$situacao_final %in% c("elegivel", "abaixo_do_minimo"), ]
  adicionar(nrow(com_pendencia) > 0, paste0(
    "Observações de correspondência: ",
    paste0("\"", com_pendencia$titulo, "\": ", com_pendencia$pendencia, collapse = "; ")))
  possiveis <- no_periodo[no_periodo$situacao_duplicidade == "possível duplicata (revisar)", ]
  adicionar(nrow(possiveis) > 0, paste0(
    "Possíveis duplicatas (mesmo título, ano ou periódico diferentes): ",
    paste0("\"", possiveis$titulo, "\"", collapse = "; ")))
  fora <- sum(!tabela$no_periodo)
  adicionar(fora > 0, paste0(fora, " artigo(s) do Lattes fora do período de avaliação ",
                             "foram desconsiderados."))
  adicionar(any(is.na(tabela$ano)), "Há artigos sem ano de publicação no Lattes.")
  if (!is.null(licencas_xml) && nrow(licencas_xml) > 0) {
    incompletas <- sum(!licencas_xml$completa)
    adicionar(incompletas > 0, paste0(
      incompletas, " licença(s) do Lattes incompleta(s) ou de tipo não mapeado ",
      "(tratadas conforme a declaração do docente)."))
  }
  declaradas <- resultado$declaracoes$descricao
  adicionar(length(declaradas) > 0, paste0("Informações declaradas manualmente: ",
                                           paste(declaradas, collapse = "; ")))
  adicionar(length(resultado$periodo$parentalidades_fora_da_janela) > 0, paste0(
    "Ocorrências de parentalidade fora da janela (não contadas): ",
    paste(format(resultado$periodo$parentalidades_fora_da_janela, "%d/%m/%Y"),
          collapse = ", ")))
  itens <- c(itens, observacoes_selecao)
  selecionados_sem_contribuicao <- sum(resultado$selecao$contribuicao == 0)
  adicionar(selecionados_sem_contribuicao > 0, paste0(
    selecionados_sem_contribuicao, " artigo(s) selecionado(s) com percentil abaixo de 0,25 ",
    "(não somam pontos)."))
  itens
}

limitacoes_metodologicas <- function(periodo) {
  c(
    paste("Os indicadores representam o desempenho do periódico no Scimago entre",
          min(parametros_avaliacao$anos_sjr), "e", max(parametros_avaliacao$anos_sjr),
          "e não necessariamente no ano de publicação do artigo."),
    paste("O Lattes informa apenas o ano de publicação. Foram considerados os",
          "anos-calendário que intersectam a janela de avaliação:",
          paste(range(periodo$anos_elegiveis), collapse = " a "), "."),
    paste("Percentil calculado como PERCENTRANK.INC do Excel, por ano e área,",
          "somente com periódicos do tipo journal e SJR preenchido",
          if (!is.na(parametros_avaliacao$casas_decimais_percentil))
            paste0("(truncado em ", parametros_avaliacao$casas_decimais_percentil, " casas).")
          else "(sem truncamento)."),
    "Registros sem SJR não receberam valor zero nem foram imputados.",
    "Esta avaliação verifica apenas o critério de pontuação; não concede credenciamento."
  )
}

# -----------------------------------------------------------------------------
# Persistência opcional (desligada por padrão; ver configuracao.R)
# Grava só o resumo: nenhum dado de licença, saúde ou do XML.
# -----------------------------------------------------------------------------
salvar_resultado <- function(resultado, caminho = parametros_sistema$caminho_banco) {
  if (!isTRUE(parametros_sistema$persistir_resultados)) return(invisible(FALSE))
  conexao <- conectar_banco(caminho)
  on.exit(desconectar_banco(conexao))
  dbWithTransaction(conexao, {
    dbExecute(conexao, "
      INSERT INTO avaliacoes (codigo, email, data_solicitacao, inicio_janela,
                              duracao_anos, pontuacao, atingiu_criterio, criado_em)
      VALUES (:codigo, :email, :data, :inicio, :duracao, :pontuacao, :atingiu, :criado)",
      params = list(codigo = resultado$codigo, email = resultado$email,
                    data = format(resultado$periodo$data_solicitacao),
                    inicio = format(resultado$periodo$inicio_janela),
                    duracao = resultado$periodo$duracao_total_anos,
                    pontuacao = resultado$pontuacao, atingiu = as.integer(resultado$atingiu),
                    criado = format(resultado$data_avaliacao, "%Y-%m-%d %H:%M:%S")))
    id <- dbGetQuery(conexao, "SELECT last_insert_rowid() AS id")$id
    selecao <- resultado$selecao
    if (nrow(selecao) > 0) {
      dbAppendTable(conexao, "avaliacoes_artigos", data.frame(
        avaliacao_id = id, ordem = seq_len(nrow(selecao)), titulo = selecao$titulo,
        ano = selecao$ano, source_id = selecao$source_id_final,
        percentil = selecao$percentil_maximo, contribuicao = selecao$contribuicao))
    }
  })
  invisible(TRUE)
}
