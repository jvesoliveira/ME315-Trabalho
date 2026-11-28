# =============================================================================
# processamento_lattes.R
# -----------------------------------------------------------------------------
# Prepara os artigos extraídos do XML para a identificação no Scimago:
#   - padroniza ISSN e título do periódico (sem apagar os originais)
#   - confere o dígito verificador do ISSN
#   - marca duplicidades (seção 5.2)
# =============================================================================

preparar_artigos <- function(artigos) {
  artigos$issn_padronizado <- padronizar_issn(artigos$issn_original)
  artigos$issn_digito_ok <- issn_valido(artigos$issn_padronizado)
  artigos$periodico_padronizado <- padronizar_titulo(artigos$periodico_original)
  artigos$titulo_padronizado <- padronizar_titulo(artigos$titulo)
  artigos$doi_padronizado <- padronizar_doi(artigos$doi)
  marcar_duplicidades(artigos)
}

# "https://doi.org/10.1080/ABC" e "10.1080/abc" são o mesmo DOI
padronizar_doi <- function(doi) {
  doi <- tolower(trimws(doi))
  doi <- sub("^(https?://)?(dx\\.)?doi\\.org/", "", doi)
  doi <- sub("^doi:\\s*", "", doi)
  doi[!is.na(doi) & doi == ""] <- NA_character_
  doi
}

# Regras de duplicidade, da mais forte para a mais fraca:
#   1. mesmo DOI                                      -> "duplicata (DOI)"
#   2. mesmo título + mesmo ano + mesmo periódico     -> "duplicata (título, ano e periódico)"
#   3. mesmo título, mas ano ou periódico diferentes  -> "possível duplicata" (só aviso)
# Nos casos 1 e 2 o primeiro registro fica como principal e os demais não
# entram na seleção automática; nada é apagado. No caso 3 nada muda além do
# aviso, porque semelhança de título sozinha não prova duplicidade.
marcar_duplicidades <- function(artigos) {
  n <- nrow(artigos)
  artigos$duplicata_de <- rep(NA_integer_, n)
  artigos$situacao_duplicidade <- rep("unico", n)
  if (n < 2) return(artigos)

  marcar <- function(artigos, chave, rotulo) {
    for (i in seq_len(nrow(artigos))) {
      if (is.na(chave[i]) || !is.na(artigos$duplicata_de[i])) next
      anteriores <- which(seq_len(nrow(artigos)) < i & chave == chave[i] &
                            is.na(artigos$duplicata_de))
      if (length(anteriores) > 0) {
        artigos$duplicata_de[i] <- artigos$artigo_id[anteriores[1]]
        artigos$situacao_duplicidade[i] <- rotulo
      }
    }
    artigos
  }

  artigos <- marcar(artigos, artigos$doi_padronizado, "duplicata (DOI)")
  chave_completa <- ifelse(is.na(artigos$titulo_padronizado), NA,
                           paste(artigos$titulo_padronizado, artigos$ano,
                                 artigos$periodico_padronizado, sep = "|"))
  artigos <- marcar(artigos, chave_completa, "duplicata (título, ano e periódico)")

  repetidos <- !is.na(artigos$titulo_padronizado) &
    (duplicated(artigos$titulo_padronizado) |
       duplicated(artigos$titulo_padronizado, fromLast = TRUE))
  # o registro principal de uma duplicata confirmada não recebe o aviso
  possivel <- repetidos & artigos$situacao_duplicidade == "unico" &
    !(artigos$artigo_id %in% artigos$duplicata_de)
  artigos$situacao_duplicidade[possivel] <- "possível duplicata (revisar)"
  artigos
}
