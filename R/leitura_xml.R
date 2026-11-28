# =============================================================================
# leitura_xml.R
# -----------------------------------------------------------------------------
# Lê o currículo Lattes em XML e devolve só o que a avaliação precisa:
#   - identificação mínima (nome, número Lattes, data de atualização)
#   - artigos publicados em periódicos
#   - licenças (DADOS-GERAIS/LICENCAS/LICENCA)
#   - atributo PCD de DADOS-GERAIS
#
# Pacote novo: xml2. Funções principais:
#   read_xml()       lê o arquivo (respeita a codificação declarada, ISO-8859-1)
#   xml_find_all()   encontra nós por um caminho XPath
#   xml_find_first() pega o primeiro nó filho que casa com o caminho
#   xml_attr()       lê um atributo (no Lattes, quase tudo é atributo)
#
# Privacidade: o XML tem CPF, passaporte, RG, nome dos pais, endereço etc.
# Nada disso é lido aqui de propósito. O arquivo enviado é apagado assim que a
# leitura termina (ver interface_servidor.R).
# =============================================================================

library(xml2)

ler_xml_lattes <- function(caminho) {
  tamanho_mb <- file.size(caminho) / 1024^2
  if (is.na(tamanho_mb)) stop("Não foi possível abrir o arquivo enviado.")
  if (tamanho_mb > parametros_sistema$tamanho_maximo_xml_mb) {
    stop("Arquivo grande demais para um currículo Lattes (",
         round(tamanho_mb, 1), " MB).")
  }

  # 1. É um XML válido? (read_xml não carrega DTD externo nem expande entidades
  #    externas por padrão, o que protege contra XML malicioso)
  documento <- tryCatch(
    read_xml(caminho),
    error = function(erro) stop("O arquivo enviado não é um XML válido.", call. = FALSE)
  )

  # 2. Tem a estrutura do Lattes?
  raiz <- xml_root(documento)
  if (xml_name(raiz) != "CURRICULO-VITAE") {
    stop("O XML não parece ser um Currículo Lattes (elemento raiz '",
         xml_name(raiz), "').", call. = FALSE)
  }
  dados_gerais <- xml_find_first(raiz, "./DADOS-GERAIS")
  if (inherits(dados_gerais, "xml_missing")) {
    stop("O XML não tem o bloco DADOS-GERAIS do Lattes.", call. = FALSE)
  }

  list(
    identificacao = list(
      nome = xml_attr(dados_gerais, "NOME-COMPLETO"),
      numero_lattes = xml_attr(raiz, "NUMERO-IDENTIFICADOR"),
      atualizado_em = converter_data_lattes(xml_attr(raiz, "DATA-ATUALIZACAO"))
    ),
    artigos = extrair_artigos(raiz),
    licencas = extrair_licencas(dados_gerais),
    # "" no XML significa "não informado", e não "não possui" (seção 5.3)
    pcd_xml = vazio_para_na(xml_attr(dados_gerais, "PCD"))
  )
}

vazio_para_na <- function(texto) {
  texto <- trimws(as.character(texto))
  texto[is.na(texto) | texto == ""] <- NA_character_
  texto
}

# -----------------------------------------------------------------------------
# Artigos: PRODUCAO-BIBLIOGRAFICA/ARTIGOS-PUBLICADOS/ARTIGO-PUBLICADO
# Os campos são lidos pelo NOME do atributo, nunca pela posição.
# Outras seções (textos em jornais, eventos, capítulos) não são artigos em
# periódicos e ficam de fora.
# -----------------------------------------------------------------------------
extrair_artigos <- function(raiz) {
  nos <- xml_find_all(raiz, "./PRODUCAO-BIBLIOGRAFICA/ARTIGOS-PUBLICADOS/ARTIGO-PUBLICADO")
  if (length(nos) == 0) return(tabela_artigos_vazia())

  # xml_find_first em um conjunto de nós devolve um filho para CADA artigo,
  # então cada linha abaixo é vetorizada (sem laço).
  basicos <- xml_find_first(nos, "./DADOS-BASICOS-DO-ARTIGO")
  detalhes <- xml_find_first(nos, "./DETALHAMENTO-DO-ARTIGO")

  artigos <- data.frame(
    sequencia_lattes = vazio_para_na(xml_attr(nos, "SEQUENCIA-PRODUCAO")),
    titulo = vazio_para_na(xml_attr(basicos, "TITULO-DO-ARTIGO")),
    ano = suppressWarnings(as.integer(xml_attr(basicos, "ANO-DO-ARTIGO"))),
    natureza = vazio_para_na(xml_attr(basicos, "NATUREZA")),
    doi = vazio_para_na(xml_attr(basicos, "DOI")),
    periodico_original = vazio_para_na(xml_attr(detalhes, "TITULO-DO-PERIODICO-OU-REVISTA")),
    issn_original = vazio_para_na(xml_attr(detalhes, "ISSN")),
    volume = vazio_para_na(xml_attr(detalhes, "VOLUME")),
    serie = vazio_para_na(xml_attr(detalhes, "SERIE")),
    pagina_inicial = vazio_para_na(xml_attr(detalhes, "PAGINA-INICIAL")),
    pagina_final = vazio_para_na(xml_attr(detalhes, "PAGINA-FINAL")),
    stringsAsFactors = FALSE
  )
  artigos$quantidade_autores <- vapply(nos, function(no) length(xml_find_all(no, "./AUTORES")),
                                       integer(1))
  artigos$artigo_id <- seq_len(nrow(artigos)) # identificador interno da sessão
  artigos
}

tabela_artigos_vazia <- function() {
  data.frame(
    sequencia_lattes = character(), titulo = character(), ano = integer(),
    natureza = character(), doi = character(), periodico_original = character(),
    issn_original = character(), volume = character(), serie = character(),
    pagina_inicial = character(), pagina_final = character(),
    quantidade_autores = integer(), artigo_id = integer(),
    stringsAsFactors = FALSE
  )
}

# -----------------------------------------------------------------------------
# Licenças: DADOS-GERAIS/LICENCAS/LICENCA
# Cada registro é classificado como parentalidade, médica ou "não mapeado"
# segundo as listas de configuracao.R. Registros sem data ficam marcados como
# incompletos para o docente completar no formulário.
# -----------------------------------------------------------------------------
extrair_licencas <- function(dados_gerais) {
  nos <- xml_find_all(dados_gerais, "./LICENCAS/LICENCA")
  licencas <- data.frame(
    tipo_lattes = vazio_para_na(xml_attr(nos, "TIPO-LICENCA")),
    inicio = converter_data_lattes(xml_attr(nos, "DATA-INICIO-LICENCA")),
    fim = converter_data_lattes(xml_attr(nos, "DATA-FIM-LICENCA")),
    data_nascimento_adocao = converter_data_lattes(xml_attr(nos, "DATA-NASCIMENTO-ADOCAO")),
    stringsAsFactors = FALSE
  )
  licencas$categoria <- classificar_tipo_licenca(licencas$tipo_lattes)
  licencas$completa <- licenca_completa(licencas)
  licencas$origem <- rep("Lattes", nrow(licencas))
  licencas
}

classificar_tipo_licenca <- function(tipo_lattes) {
  tipo <- toupper(trimws(tipo_lattes))
  ifelse(tipo %in% parametros_avaliacao$tipos_licenca_parentalidade, "parentalidade",
         ifelse(tipo %in% parametros_avaliacao$tipos_licenca_medica, "medica",
                "nao_mapeada"))
}

# Uma licença está completa quando tem o que a regra dela precisa:
#   parentalidade: data de nascimento/adoção OU data de início (para saber se
#                  cai na janela e para não contar o mesmo filho duas vezes)
#   médica: início e fim, com fim >= início
licenca_completa <- function(licencas) {
  if (nrow(licencas) == 0) return(logical(0))
  datas_ok <- !is.na(licencas$inicio) & !is.na(licencas$fim) & licencas$fim >= licencas$inicio
  ifelse(licencas$categoria == "parentalidade",
         !is.na(licencas$data_nascimento_adocao) | !is.na(licencas$inicio),
         ifelse(licencas$categoria == "medica", datas_ok, FALSE))
}
