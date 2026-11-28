# =============================================================================
# gerar_hash_senha.R
# -----------------------------------------------------------------------------
# Gera o hash da senha geral para colocar na variável de ambiente
# APOTHEOSIS_SENHA_HASH. A senha é digitada no terminal e não é gravada.
#
#   Rscript scripts/gerar_hash_senha.R
#
# Depois, no arquivo .Renviron do servidor (nunca no GitHub):
#   APOTHEOSIS_SENHA_HASH='<hash gerado>'
# Para trocar a senha (rotação), gere um novo hash, substitua e reinicie o app.
# =============================================================================
cat("Digite a senha geral: ")
senha <- if (interactive()) readline() else readLines(file("stdin"), n = 1)
if (nchar(senha) < 10) stop("Use uma senha com pelo menos 10 caracteres.")
hash <- sodium::password_store(senha)
cat("\nHash (copie a linha abaixo para o .Renviron):\n")
cat(sprintf("APOTHEOSIS_SENHA_HASH='%s'\n", hash))
