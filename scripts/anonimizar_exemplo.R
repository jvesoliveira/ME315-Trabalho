# =============================================================================
# anonimizar_exemplo.R
# -----------------------------------------------------------------------------
# Gera data/exemplos/lattes_exemplo.xml a partir de um XML Lattes real,
# apagando documentos e dados pessoais que a aplicação não usa (CPF,
# passaporte, RG, nomes dos pais, nascimento, raça/cor, endereços).
# Assim o exemplo pode ir para o GitHub sem expor ninguém.
#
#   Rscript scripts/anonimizar_exemplo.R caminho/original.xml
# =============================================================================
library(xml2)
argumentos <- commandArgs(trailingOnly = TRUE)
documento <- read_xml(argumentos[1])
dados_gerais <- xml_find_first(documento, "/CURRICULO-VITAE/DADOS-GERAIS")
sensiveis <- c("CPF", "NUMERO-DO-PASSAPORTE", "NUMERO-IDENTIDADE", "ORGAO-EMISSOR",
               "UF-ORGAO-EMISSOR", "DATA-DE-EMISSAO", "NOME-DO-PAI", "NOME-DA-MAE",
               "DATA-NASCIMENTO", "CIDADE-NASCIMENTO", "UF-NASCIMENTO", "RACA-OU-COR")
for (atributo in sensiveis) {
  if (!is.na(xml_attr(dados_gerais, atributo))) xml_set_attr(dados_gerais, atributo, "")
}
xml_remove(xml_find_all(documento, "/CURRICULO-VITAE/DADOS-GERAIS/ENDERECO"))
write_xml(documento, file.path("data", "exemplos", "lattes_exemplo.xml"), encoding = "ISO-8859-1")
message("Exemplo anonimizado salvo em data/exemplos/lattes_exemplo.xml")
