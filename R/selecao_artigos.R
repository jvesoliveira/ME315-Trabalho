# =============================================================================
# selecao_artigos.R
# -----------------------------------------------------------------------------
# 1. Junta artigos + correspondência + indicadores em uma tabela única.
# 2. Classifica cada artigo (fora do período, sem indicador, elegível...).
# 3. Faz a seleção automática de até 4 artigos, priorizando o maior percentil.
#
# Tudo aqui trabalha com dados que já estão na memória (nenhuma consulta SQL):
# quando o docente troca a seleção, só a pontuação é recalculada.
# =============================================================================

# Rótulos usados na tela e no relatório
rotulos_situacao <- c(
  elegivel = "Contribui (percentil >= 0,25)",
  abaixo_do_minimo = "Percentil abaixo de 0,25 (não contribui)",
  sem_indicador = "Periódico sem SJR válido em 2022-2025",
  pendente_escolha = "Correspondência aguardando confirmação",
  nao_identificado = "Periódico não encontrado no Scimago",
  duplicata = "Duplicata de outro artigo",
  fora_do_periodo = "Fora do período de avaliação"
)

# escolhas: vetor nomeado artigo_id -> source_id, com as escolhas do docente
# para os artigos com correspondência ambígua ("escolha_necessaria" ou
# "confirmacao_necessaria"). Use NA para "nenhum destes".
montar_tabela_avaliacao <- function(artigos, identificacao, periodo, escolhas = NULL) {
  tabela <- merge(artigos, identificacao$correspondencias, by = "artigo_id", all.x = TRUE,
                  sort = FALSE)
  tabela <- tabela[order(tabela$artigo_id), ]
  tabela$source_id_final <- tabela$source_id
  tabela$metodo_final <- ifelse(tabela$situacao == "identificado", tabela$metodo, NA)

  # Aplica as escolhas do docente (só valem candidatos daquele artigo)
  if (length(escolhas) > 0) {
    for (id in names(escolhas)) {
      linha <- which(tabela$artigo_id == as.integer(id))
      escolhido <- escolhas[[id]]
      if (length(linha) != 1 || tabela$situacao[linha] == "identificado") next
      candidatos <- identificacao$candidatos$source_id[
        identificacao$candidatos$artigo_id == as.integer(id)]
      if (!is.na(escolhido) && escolhido %in% candidatos) {
        tabela$source_id_final[linha] <- escolhido
        tabela$metodo_final[linha] <- paste0(tabela$metodo[linha], " + escolha do docente")
      }
    }
  }

  tabela <- merge(tabela, identificacao$resumo_periodicos,
                  by.x = "source_id_final", by.y = "source_id", all.x = TRUE, sort = FALSE)
  tabela <- tabela[order(tabela$artigo_id), ]
  rownames(tabela) <- NULL

  tabela$no_periodo <- artigos_no_periodo(tabela, periodo)
  limiar <- parametros_avaliacao$percentil_minimo_artigo
  tabela$situacao_final <- with(tabela, ifelse(
    !no_periodo, "fora_do_periodo", ifelse(
      !is.na(duplicata_de), "duplicata", ifelse(
        situacao == "nao_identificado", "nao_identificado", ifelse(
          is.na(source_id_final), "pendente_escolha", ifelse(
            is.na(percentil_maximo), "sem_indicador", ifelse(
              percentil_maximo >= limiar, "elegivel", "abaixo_do_minimo")))))))
  tabela$contribuicao_potencial <- ifelse(tabela$situacao_final == "elegivel",
                                          tabela$percentil_maximo, 0)
  tabela
}

# Pode ser selecionado (automática ou manualmente)? Só artigos do período,
# não duplicados e com periódico identificado e indicador disponível.
artigos_selecionaveis <- function(tabela) {
  tabela$situacao_final %in% c("elegivel", "abaixo_do_minimo")
}

# -----------------------------------------------------------------------------
# Seleção automática (seção 7)
# -----------------------------------------------------------------------------
# Ordena pelos critérios aprovados e pega até 4 artigos que CONTRIBUEM
# (percentil >= 0,25). Se houver empate de percentil exatamente na fronteira
# da 4ª vaga, aplica os desempates entre periódicos (seção 3.4):
#   1. maior percentil máximo (já é a ordenação principal)
#   2. menor desvio-padrão dos percentis anuais, nos anos em comum
#   3. maior média dos percentis anuais, nos anos em comum
# Se ainda assim empatar (ou não houver ao menos 2 anos em comum), nenhum
# critério novo é inventado: o empate é registrado e o docente decide.
# Importante: esse desempate NUNCA muda a pontuação, porque artigos empatados
# têm o mesmo p_i. Ele só define QUAL artigo aparece na seleção.
selecao_automatica <- function(tabela, anuais,
                               maximo = parametros_avaliacao$maximo_artigos) {
  candidatos <- tabela[tabela$situacao_final == "elegivel", ]
  observacoes <- character()
  if (nrow(candidatos) == 0) {
    return(list(selecionados = integer(), observacoes = observacoes))
  }
  candidatos <- candidatos[order(-candidatos$percentil_maximo, candidatos$artigo_id), ]
  if (nrow(candidatos) <= maximo) {
    return(list(selecionados = candidatos$artigo_id, observacoes = observacoes))
  }

  percentil_corte <- candidatos$percentil_maximo[maximo]
  acima <- candidatos[candidatos$percentil_maximo > percentil_corte, ]
  empatados <- candidatos[candidatos$percentil_maximo == percentil_corte, ]
  vagas <- maximo - nrow(acima)

  if (nrow(empatados) > vagas) {
    desempate <- desempatar_periodicos(empatados, anuais)
    empatados <- desempate$ordenados
    observacoes <- c(observacoes, sprintf(
      "%d artigos empatados com percentil %s disputando %d vaga(s). %s",
      nrow(desempate$ordenados), formatar_numero(percentil_corte), vagas,
      desempate$explicacao))
  }
  list(selecionados = c(acima$artigo_id, head(empatados$artigo_id, vagas)),
       observacoes = observacoes)
}

desempatar_periodicos <- function(empatados, anuais) {
  fontes <- unique(empatados$source_id_final)
  if (length(fontes) == 1) {
    return(list(ordenados = empatados, explicacao = paste(
      "Todos estão no mesmo periódico, então os critérios de desempate não se",
      "aplicam; a pré-seleção segue a ordem do Lattes e pode ser trocada sem",
      "alterar a pontuação.")))
  }
  anos_por_fonte <- lapply(fontes, function(f) anuais$ano[anuais$source_id == f])
  anos_comuns <- Reduce(intersect, anos_por_fonte)
  if (length(anos_comuns) < 2) {
    return(list(ordenados = empatados, explicacao = paste(
      "Não há pelo menos dois anos em comum entre os periódicos para comparar",
      "desvio-padrão e média; empate não resolvido. A pré-seleção segue a ordem",
      "do Lattes e deve ser revisada pelo docente (a pontuação não muda).")))
  }
  estatisticas <- data.frame(source_id_final = fontes, t(vapply(fontes, function(f) {
    valores <- anuais$percentil[anuais$source_id == f & anuais$ano %in% anos_comuns]
    c(desvio = stats::sd(valores), media = mean(valores))
  }, numeric(2))))
  empatados <- merge(empatados, estatisticas, by = "source_id_final", sort = FALSE)
  # arredondo em 10 casas só para não separar valores iguais por ruído numérico
  empatados <- empatados[order(round(empatados$desvio, 10), -round(empatados$media, 10),
                               empatados$artigo_id), ]
  chave <- paste(round(empatados$desvio, 10), round(empatados$media, 10))
  resolvido <- !any(duplicated(chave))
  list(ordenados = empatados, explicacao = paste0(
    "Desempate pelos anos em comum (", paste(sort(anos_comuns), collapse = ", "),
    "): menor desvio-padrão e, depois, maior média dos percentis anuais.",
    if (!resolvido) paste(" Persistiu empate entre periódicos com mesmo desvio e mesma",
                          "média; a pré-seleção segue a ordem do Lattes (a pontuação não muda).")
    else ""))
}

formatar_numero <- function(valor, casas = 3) {
  ifelse(is.na(valor), "-", formatC(valor, format = "f", digits = casas, decimal.mark = ","))
}
