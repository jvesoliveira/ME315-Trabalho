# =============================================================================
# calculo_periodo.R
# -----------------------------------------------------------------------------
# Calcula a janela de avaliação (Artigo Y do Case, com as regras aprovadas):
#
#   T = 4 + 2n + D_m + 2k
#
#   n   = ocorrências de parentalidade (cada uma +2 anos, sem teto)
#   D_m = duração efetiva das licenças médicas (união dos intervalos, em dias)
#   k   = pessoas com deficiência/condição de cuidados especiais (+2 anos cada)
#
# A janela termina na data da solicitação e começa T "para trás":
#   início = (data da solicitação - (4 + 2n + 2k) anos de calendário) - D_m dias
# Os anos inteiros são subtraídos no calendário e a licença médica em dias,
# para não arredondar frações (seção 4.2).
#
# DECISÃO B (configuracao.R): só contam parentalidades e licenças médicas que
# caem dentro da janela. Como a janela cresce quando uma ocorrência é contada,
# e uma janela maior pode alcançar outra ocorrência, o cálculo é repetido até a
# janela parar de mudar (no máximo uma volta por ocorrência).
# =============================================================================

# Volta "anos" anos no calendário. seq() do R trata 29/02 indo para 01/03.
subtrair_anos <- function(data, anos) {
  if (anos == 0) return(data)
  seq(data, by = paste0("-", anos, " years"), length.out = 2)[2]
}

# União de intervalos de datas: períodos sobrepostos contam uma vez só.
# Recebe data.frame com colunas inicio e fim (Date) e devolve os intervalos
# já fundidos.
unir_intervalos <- function(intervalos) {
  intervalos <- intervalos[!is.na(intervalos$inicio) & !is.na(intervalos$fim) &
                             intervalos$fim >= intervalos$inicio, c("inicio", "fim")]
  if (nrow(intervalos) == 0) return(intervalos)
  intervalos <- intervalos[order(intervalos$inicio), ]
  fundidos <- intervalos[1, ]
  for (i in seq_len(nrow(intervalos))[-1]) {
    ultimo <- nrow(fundidos)
    if (intervalos$inicio[i] <= fundidos$fim[ultimo] + 1) { # sobrepõe ou encosta
      fundidos$fim[ultimo] <- max(fundidos$fim[ultimo], intervalos$fim[i])
    } else {
      fundidos <- rbind(fundidos, intervalos[i, ])
    }
  }
  rownames(fundidos) <- NULL
  fundidos
}

# Dias corridos (contando o primeiro e o último dia) da união dos intervalos,
# opcionalmente cortados a uma janela [limite_inicio, limite_fim].
dias_da_uniao <- function(intervalos, limite_inicio = NULL, limite_fim = NULL) {
  if (nrow(intervalos) == 0) return(0)
  if (!is.null(limite_inicio)) intervalos$inicio <- pmax(intervalos$inicio, limite_inicio)
  if (!is.null(limite_fim)) intervalos$fim <- pmin(intervalos$fim, limite_fim)
  uniao <- unir_intervalos(intervalos)
  if (nrow(uniao) == 0) return(0)
  sum(as.numeric(uniao$fim - uniao$inicio) + 1)
}

# -----------------------------------------------------------------------------
# calcular_periodo()
#   data_solicitacao: Date
#   parentalidades:   data.frame(data_referencia = Date, origem = chr)
#                     data_referencia = nascimento/adoção (ou início da licença)
#   licencas_medicas: data.frame(inicio = Date, fim = Date, origem = chr)
#   quantidade_condicoes: inteiro k
# -----------------------------------------------------------------------------
calcular_periodo <- function(data_solicitacao,
                             parentalidades = data.frame(data_referencia = as.Date(character())),
                             licencas_medicas = data.frame(inicio = as.Date(character()),
                                                           fim = as.Date(character())),
                             quantidade_condicoes = 0L,
                             parametros = parametros_avaliacao) {
  data_solicitacao <- as.Date(data_solicitacao)
  k <- as.integer(quantidade_condicoes)
  if (is.na(k) || k < 0) stop("Quantidade de condições inválida.")

  # Mesmo filho com duas licenças (ex.: licença dividida) conta uma vez:
  # as ocorrências são identificadas pela data de nascimento/adoção.
  datas_parentalidade <- sort(unique(parentalidades$data_referencia[
    !is.na(parentalidades$data_referencia)]))

  so_na_janela <- isTRUE(parametros$contar_ocorrencias_somente_na_janela)
  n <- 0L
  dias_medicos <- 0
  for (iteracao in 1:100) {
    anos_inteiros <- parametros$anos_periodo_padrao +
      parametros$anos_por_parentalidade * n +
      parametros$anos_por_condicao_especial * k
    inicio <- subtrair_anos(data_solicitacao, anos_inteiros) - round(dias_medicos)

    if (so_na_janela) {
      novo_n <- sum(datas_parentalidade >= inicio & datas_parentalidade <= data_solicitacao)
      novos_dias <- dias_da_uniao(licencas_medicas, inicio, data_solicitacao)
    } else {
      novo_n <- sum(datas_parentalidade <= data_solicitacao)
      novos_dias <- dias_da_uniao(licencas_medicas, NULL, data_solicitacao)
    }
    if (novo_n == n && novos_dias == dias_medicos) break
    n <- novo_n
    dias_medicos <- novos_dias
  }

  # Anos-calendário elegíveis (seção 4.5 e decisão 2)
  ano_inicio <- as.integer(format(inicio, "%Y"))
  ano_fim <- as.integer(format(data_solicitacao, "%Y"))
  if (!isTRUE(parametros$incluir_anos_de_fronteira)) {
    if (format(inicio, "%m-%d") != "01-01") ano_inicio <- ano_inicio + 1L
    if (format(data_solicitacao, "%m-%d") != "12-31") ano_fim <- ano_fim - 1L
  }

  dentro <- datas_parentalidade >= inicio & datas_parentalidade <= data_solicitacao
  list(
    data_solicitacao = data_solicitacao,
    inicio_janela = inicio,
    fim_janela = data_solicitacao,
    anos_padrao = parametros$anos_periodo_padrao,
    ocorrencias_parentalidade = n,
    anos_parentalidade = parametros$anos_por_parentalidade * n,
    dias_licenca_medica = dias_medicos,
    anos_licenca_medica = dias_medicos / parametros$dias_por_ano,
    condicoes_especiais = k,
    anos_condicoes = parametros$anos_por_condicao_especial * k,
    duracao_total_anos = parametros$anos_periodo_padrao +
      parametros$anos_por_parentalidade * n +
      parametros$anos_por_condicao_especial * k +
      dias_medicos / parametros$dias_por_ano,
    duracao_total_dias = as.numeric(data_solicitacao - inicio),
    anos_elegiveis = if (ano_fim >= ano_inicio) ano_inicio:ano_fim else integer(0),
    parentalidades_consideradas = datas_parentalidade[if (so_na_janela) dentro else
      datas_parentalidade <= data_solicitacao],
    parentalidades_fora_da_janela = datas_parentalidade[!dentro],
    iteracoes = iteracao
  )
}

# Artigo elegível = ano de publicação dentro dos anos-calendário da janela.
# O Lattes só informa o ano, então não há como ser mais preciso que isso.
artigos_no_periodo <- function(artigos, periodo) {
  !is.na(artigos$ano) & artigos$ano %in% periodo$anos_elegiveis
}
