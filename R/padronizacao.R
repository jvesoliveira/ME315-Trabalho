# =============================================================================
# padronizacao.R
# -----------------------------------------------------------------------------
# Funções pequenas de limpeza de texto usadas tanto na importação do Scimago
# quanto na leitura do Lattes. Ficam num arquivo só para garantir que os DOIS
# lados da comparação sejam padronizados exatamente da mesma forma.
#
# Pacote novo: stringi (stri_trans_general remove acentos de forma confiável
# em qualquer sistema operacional, o que o iconv nem sempre faz).
# =============================================================================

# Alguns títulos do Scimago vêm com entidades HTML, por exemplo
# "PM&amp;R" e "Revista cl&#x00ed;nica". Esta função troca as entidades pelo
# caractere correspondente.
decodificar_entidades_html <- function(texto) {
  texto <- as.character(texto)
  com_entidade <- !is.na(texto) & grepl("&", texto, fixed = TRUE)
  if (!any(com_entidade)) return(texto)

  decodificar_um <- function(t) {
    # entidades numéricas hexadecimais (&#x00ed;) e decimais (&#237;)
    hexas <- regmatches(t, gregexpr("&#[xX][0-9a-fA-F]+;", t))[[1]]
    for (h in unique(hexas)) {
      codigo <- strtoi(gsub("&#[xX]|;", "", h), 16L)
      t <- gsub(h, intToUtf8(codigo), t, fixed = TRUE)
    }
    decimais <- regmatches(t, gregexpr("&#[0-9]+;", t))[[1]]
    for (d in unique(decimais)) {
      codigo <- as.integer(gsub("&#|;", "", d))
      t <- gsub(d, intToUtf8(codigo), t, fixed = TRUE)
    }
    # entidades nomeadas mais comuns (o &amp; fica por último de propósito)
    t <- gsub("&quot;", "\"", t, fixed = TRUE)
    t <- gsub("&apos;", "'", t, fixed = TRUE)
    t <- gsub("&lt;", "<", t, fixed = TRUE)
    t <- gsub("&gt;", ">", t, fixed = TRUE)
    t <- gsub("&amp;", "&", t, fixed = TRUE)
    t
  }
  texto[com_entidade] <- vapply(texto[com_entidade], decodificar_um, character(1),
                                USE.NAMES = FALSE)
  texto
}

# Padronização de título para comparação (seção 6.4 do projeto):
# ignora maiúsculas/minúsculas, acentos, pontuação e espaços excedentes.
# Exemplo: "Econometrics And Statistics" e "Econometrics and Statistics"
# viram "econometrics and statistics".
padronizar_titulo <- function(titulo) {
  titulo <- decodificar_entidades_html(titulo)
  titulo <- stringi::stri_trans_general(titulo, "Latin-ASCII") # remove acentos
  titulo <- tolower(titulo)
  titulo <- gsub("&", " and ", titulo, fixed = TRUE)
  titulo <- gsub("[^a-z0-9 ]", " ", titulo) # pontuação vira espaço
  titulo <- gsub(" +", " ", titulo)
  trimws(titulo)
}

# Padronização do ISSN (seção 6.2): remove hífens e espaços, deixa o X final
# maiúsculo. Retorna NA quando não sobra algo com cara de ISSN.
padronizar_issn <- function(issn) {
  issn <- toupper(gsub("[^0-9Xx]", "", as.character(issn)))
  issn[is.na(issn) | !grepl("^[0-9]{7}[0-9X]$", issn)] <- NA_character_
  issn
}

# Verifica o dígito verificador do ISSN (módulo 11). Um ISSN com dígito errado
# ainda é procurado no banco, mas o problema é registrado como pendência.
issn_valido <- function(issn_padronizado) {
  vapply(issn_padronizado, function(issn) {
    if (is.na(issn)) return(FALSE)
    digitos <- as.integer(strsplit(substr(issn, 1, 7), "")[[1]])
    soma <- sum(digitos * (8:2))
    verificador <- (11 - soma %% 11) %% 11
    esperado <- if (verificador == 10) "X" else as.character(verificador)
    substr(issn, 8, 8) == esperado
  }, logical(1), USE.NAMES = FALSE)
}

# Converte "9,137" (decimal com vírgula, como no CSV do Scimago) em 9.137.
converter_decimal_virgula <- function(texto) {
  texto <- trimws(as.character(texto))
  texto[texto == ""] <- NA_character_
  as.numeric(gsub(",", ".", texto, fixed = TRUE))
}

# Datas do Lattes vêm como "DDMMAAAA" (ex.: "04062023").
converter_data_lattes <- function(texto) {
  texto <- trimws(as.character(texto))
  texto[is.na(texto) | !grepl("^[0-9]{8}$", texto)] <- NA_character_
  as.Date(texto, format = "%d%m%Y")
}
