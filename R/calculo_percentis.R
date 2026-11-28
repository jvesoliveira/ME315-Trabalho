# =============================================================================
# calculo_percentis.R
# -----------------------------------------------------------------------------
# Implementação em R do PERCENTRANK.INC (ORDEM.PERCENTUAL.INC) do Excel.
#
# O cálculo "oficial" dos percentis é feito no SQLite (processamento_scimago.R,
# função calcular_percentis_sql) porque roda uma vez só, sobre 200 mil linhas.
# Esta versão em R serve para:
#   1. testar a fórmula contra exemplos do Excel (tests/testthat);
#   2. conferir, de forma independente, se o SQL calculou certo.
#
# Por que não usar quantile() ou ecdf()?
#   - ecdf(x)(v) = (quantidade de valores <= v) / n   -> conta o próprio valor
#   - PERCENTRANK.INC = (quantidade de valores <  v) / (n - 1)
#   Para o maior valor do grupo, ecdf dá 1 e o Excel também, mas para o menor
#   o ecdf dá 1/n e o Excel dá 0; com empates a diferença é ainda maior.
# =============================================================================

# Corta (não arredonda) um número em "casas" casas decimais, como o argumento
# "significância" do Excel. Ex.: truncar_casas(0.6667, 3) = 0.666
truncar_casas <- function(valor, casas = 3) {
  if (is.na(casas)) return(valor)
  fator <- 10^casas
  # o 1e-9 evita que 0.29 * 1000 = 289.99999999 vire 289 por erro de máquina
  floor(valor * fator + 1e-9) / fator
}

# percentrank_inc(valores_do_grupo, valor)
#   valores_do_grupo: todos os SJR válidos de um (ano, área)
#   valor: o(s) SJR que se quer posicionar (precisa estar no grupo; no projeto
#          sempre está, pois cada periódico é comparado com o próprio grupo)
percentrank_inc <- function(valores_do_grupo, valor,
                            casas = parametros_avaliacao$casas_decimais_percentil) {
  valores_do_grupo <- valores_do_grupo[!is.na(valores_do_grupo)] # ausente fica fora
  n <- length(valores_do_grupo)
  if (n < 2) return(rep(NA_real_, length(valor))) # divisão por n - 1 = 0
  ordenados <- sort(valores_do_grupo)
  # findInterval(..., left.open = TRUE) conta quantos valores são estritamente
  # menores que cada "valor" (busca binária: rápido mesmo com milhares de linhas)
  menores <- findInterval(valor, ordenados, left.open = TRUE)
  if (is.na(casas)) return(menores / (n - 1))
  # mesma conta com inteiros usada no SQL: (menores * 10^casas) %/% (n - 1)
  ((menores * 10^casas) %/% (n - 1)) / 10^casas
}

# Calcula o percentil de TODOS os registros de uma tabela com colunas
# ano, area e sjr (versão vetorizada, um grupo por vez).
percentis_por_grupo <- function(tabela,
                                casas = parametros_avaliacao$casas_decimais_percentil) {
  tabela$percentil <- NA_real_
  grupos <- split(seq_len(nrow(tabela)), paste(tabela$ano, tabela$area))
  for (linhas in grupos) {
    sjr <- tabela$sjr[linhas]
    validos <- !is.na(sjr)
    tabela$percentil[linhas[validos]] <- percentrank_inc(sjr, sjr[validos], casas)
  }
  tabela
}
