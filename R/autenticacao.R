# =============================================================================
# autenticacao.R
# -----------------------------------------------------------------------------
# Acesso por e-mail institucional + senha geral compartilhada (seção 10).
#
# LIMITAÇÃO (precisa ficar clara na apresentação): conferir o domínio do
# e-mail NÃO prova que a pessoa é dona daquele e-mail. A senha geral é só uma
# barreira administrativa, não uma autenticação individual forte.
#
# Pacote novo: sodium (interface para a biblioteca libsodium).
#   password_store()  gera o hash da senha (scrypt, com "sal" aleatório)
#   password_verify() confere uma senha digitada contra o hash
# scrypt é uma função de hash de senha propositalmente lenta e que gasta
# memória, do mesmo tipo que Argon2id e bcrypt citados na especificação.
# A senha nunca fica no código nem em texto puro: só o hash, numa variável
# de ambiente (ver scripts/gerar_hash_senha.R e o README).
# =============================================================================

# Normaliza e confere o domínio. Aceita só domínios EXATOS da lista: um
# e-mail como "alguem@unicamp.br.exemplo.com" é recusado.
validar_email_institucional <- function(email,
                                        dominios = parametros_acesso$dominios_autorizados) {
  email <- tolower(trimws(as.character(email)))
  if (is.na(email) || !grepl("^[a-z0-9._%+-]+@[a-z0-9.-]+$", email)) {
    return(list(valido = FALSE, email = email,
                mensagem = "Digite um e-mail válido."))
  }
  dominio <- sub("^.*@", "", email)
  if (!(dominio %in% dominios)) {
    return(list(valido = FALSE, email = email, mensagem = paste0(
      "Use seu e-mail institucional (", paste0("@", dominios, collapse = ", "), ").")))
  }
  list(valido = TRUE, email = email, mensagem = "")
}

hash_senha_configurado <- function() {
  hash <- Sys.getenv(parametros_acesso$variavel_hash_senha, unset = "")
  if (nzchar(hash)) hash else parametros_acesso$hash_senha_padrao
}

conferir_senha_geral <- function(senha, hash = hash_senha_configurado()) {
  if (!nzchar(hash)) stop("A senha geral não foi configurada no servidor (",
                          parametros_acesso$variavel_hash_senha, ").")
  if (is.null(senha) || !nzchar(senha)) return(FALSE)
  isTRUE(tryCatch(sodium::password_verify(hash, senha), error = function(e) FALSE))
}

# -----------------------------------------------------------------------------
# Limite de tentativas: guarda, em memória do servidor, as falhas recentes por
# e-mail. Depois de N falhas seguidas, aquele e-mail fica bloqueado por alguns
# minutos. Como é compartilhado entre sessões, abrir outra aba não "zera" o
# contador. (Reiniciar o servidor zera; para esta versão é suficiente.)
# -----------------------------------------------------------------------------
controle_tentativas <- new.env(parent = emptyenv())

situacao_bloqueio <- function(email, agora = Sys.time()) {
  registro <- controle_tentativas[[email]]
  if (is.null(registro) || is.null(registro$bloqueado_ate) || registro$bloqueado_ate <= agora) {
    return(list(bloqueado = FALSE))
  }
  list(bloqueado = TRUE,
       minutos = ceiling(as.numeric(difftime(registro$bloqueado_ate, agora, units = "mins"))))
}

registrar_tentativa <- function(email, sucesso, agora = Sys.time()) {
  if (sucesso) {
    controle_tentativas[[email]] <- NULL
    return(invisible())
  }
  registro <- controle_tentativas[[email]]
  if (is.null(registro)) registro <- list(falhas = 0L, bloqueado_ate = NULL)
  registro$falhas <- registro$falhas + 1L
  if (registro$falhas >= parametros_acesso$maximo_tentativas) {
    registro$bloqueado_ate <- agora + parametros_acesso$minutos_bloqueio * 60
    registro$falhas <- 0L
  }
  controle_tentativas[[email]] <- registro
  invisible()
}

# Fluxo completo do login (seção 10.2). Devolve list(ok, email, mensagem).
autenticar <- function(email, senha, agora = Sys.time()) {
  conferencia <- validar_email_institucional(email)
  if (!conferencia$valido) return(list(ok = FALSE, email = NA, mensagem = conferencia$mensagem))
  email <- conferencia$email

  bloqueio <- situacao_bloqueio(email, agora)
  if (bloqueio$bloqueado) {
    return(list(ok = FALSE, email = email, mensagem = paste0(
      "Muitas tentativas incorretas. Tente de novo em ", bloqueio$minutos, " minuto(s).")))
  }
  correta <- conferir_senha_geral(senha)
  registrar_tentativa(email, correta, agora)
  if (!correta) return(list(ok = FALSE, email = email, mensagem = "Senha incorreta."))
  list(ok = TRUE, email = email, mensagem = "")
}
