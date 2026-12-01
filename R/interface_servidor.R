# =============================================================================
# interface_servidor.R
# -----------------------------------------------------------------------------
# Lógica da interface Shiny. Esta parte só ORQUESTRA: chama as funções de
# processamento (R/*.R) e mostra os resultados. Nenhuma regra de cálculo fica
# aqui, para que tela, testes e PDF usem exatamente o mesmo código.
#
# Conceitos de Shiny usados:
#   reactiveValues  "caixa" com o estado da sessão (etapa atual, dados lidos...)
#   observeEvent    executa algo quando um botão/entrada muda
#   renderUI        monta um pedaço de HTML no servidor
#   isolate         lê um valor reativo SEM criar dependência (evita que a
#                   página inteira seja redesenhada e apague o que foi digitado)
# =============================================================================

library(shiny)

data_de_hoje <- function() as.Date(format(Sys.time(), tz = "America/Sao_Paulo"))

servidor_principal <- function(input, output, session) {

  # Conexão própria desta sessão, somente leitura. As tabelas temporárias
  # (artigos do docente) só existem nela e somem quando a sessão termina.
  conexao <- tryCatch(conectar_banco(somente_leitura = TRUE), error = function(e) e)
  session$onSessionEnded(function() {
    if (!inherits(conexao, "error")) desconectar_banco(conexao)
  })

  estado <- reactiveValues(
    email = NULL, mensagem_login = NULL, tentativas_login = 0L, etapa = 1L, ultima_atividade = Sys.time(),
    lattes = NULL, artigos = NULL, identificacao = NULL, erro_xml = NULL,
    data_solicitacao = NULL, respostas = list(),
    parentalidades_declaradas = data.frame(data_referencia = as.Date(character())),
    licencas_medicas_declaradas = data.frame(inicio = as.Date(character()), fim = as.Date(character())),
    declaracoes = list(descricao = character()), periodo = NULL,
    escolhas = list(), tabela = NULL, selecao = integer(), observacoes_selecao = character(),
    resultado = NULL
  )

  limpar_dados_do_docente <- function() {
    for (campo in c("lattes", "artigos", "identificacao", "erro_xml", "data_solicitacao",
                    "periodo", "tabela", "resultado")) estado[[campo]] <- NULL
    estado$respostas <- list()
    estado$escolhas <- list()
    estado$selecao <- integer()
    estado$observacoes_selecao <- character()
    estado$parentalidades_declaradas <- data.frame(data_referencia = as.Date(character()))
    estado$licencas_medicas_declaradas <- data.frame(inicio = as.Date(character()),
                                                     fim = as.Date(character()))
    estado$declaracoes <- list(descricao = character())
    estado$etapa <- 1L
  }

  encerrar_sessao <- function(mensagem) {
    limpar_dados_do_docente()
    estado$email <- NULL
    estado$mensagem_login <- mensagem
  }

  # ---------------------------------------------------------------------------
  # Página: depende só do login e da etapa
  # ---------------------------------------------------------------------------
  output$pagina <- renderUI({
    if (inherits(conexao, "error")) {
      return(div(class = "apo-container", aviso(tipo = "erro", style = "margin-top:40px",
        strong("Banco de dados indisponível. "), conditionMessage(conexao))))
    }
    if (is.null(estado$email)) {
      estado$tentativas_login # redesenha o login a cada tentativa (mostra a mensagem)
      return(componente_login(estado$mensagem_login, isolate(input$login_email)))
    }
    etapa <- estado$etapa
    tagList(
      componente_topo(isolate(estado$email)),
      div(class = "apo-container",
          componente_etapas(etapa),
          switch(etapa,
                 isolate(pagina_envio()), isolate(pagina_complementos()),
                 isolate(pagina_periodo()), isolate(pagina_artigos()),
                 isolate(pagina_resultado())))
    )
  })

  # ---------------------------------------------------------------------------
  # Login, saída e inatividade
  # ---------------------------------------------------------------------------
  observeEvent(input$entrar, {
    resposta <- tryCatch(autenticar(input$login_email, input$login_senha),
                         error = function(e) list(ok = FALSE, mensagem = conditionMessage(e)))
    if (isTRUE(resposta$ok)) {
      estado$mensagem_login <- NULL
      estado$ultima_atividade <- Sys.time()
      estado$email <- resposta$email
    } else {
      estado$mensagem_login <- resposta$mensagem
      estado$tentativas_login <- estado$tentativas_login + 1L
    }
  })

  observeEvent(input$sair, encerrar_sessao("Você saiu da plataforma."))
  observeEvent(input$atividade_usuario, estado$ultima_atividade <- Sys.time())
  observe({
    invalidateLater(60 * 1000)
    if (!is.null(isolate(estado$email))) {
      parado <- difftime(Sys.time(), isolate(estado$ultima_atividade), units = "mins")
      if (parado > parametros_acesso$minutos_inatividade) {
        encerrar_sessao("Sua sessão foi encerrada após um período sem uso.")
      }
    }
  })

  # ---------------------------------------------------------------------------
  # Etapa 1: envio do XML
  # ---------------------------------------------------------------------------
  pagina_envio <- function() {
    div(class = "apo-cartao",
      h3("Envie seu currículo Lattes"),
      p(class = "texto-suave",
        "Na Plataforma Lattes, abra seu currículo e use a opção de exportar em XML. ",
        "O arquivo é lido apenas para esta avaliação e apagado do servidor logo após a leitura."),
      fileInput("arquivo_xml", NULL, accept = c(".xml", "text/xml", "application/xml"),
                buttonLabel = "Escolher arquivo", placeholder = "Nenhum arquivo selecionado"),
      uiOutput("resumo_xml")
    )
  }

  observeEvent(input$arquivo_xml, {
    arquivo <- input$arquivo_xml
    on.exit(unlink(arquivo$datapath), add = TRUE) # apaga o XML enviado (LGPD)
    estado$erro_xml <- NULL
    lido <- tryCatch({
      lattes <- ler_xml_lattes(arquivo$datapath)
      artigos <- preparar_artigos(lattes$artigos)
      identificacao <- identificar_periodicos(conexao, artigos)
      list(lattes = lattes, artigos = artigos, identificacao = identificacao)
    }, error = function(e) e)
    if (inherits(lido, "error")) {
      estado$lattes <- NULL
      estado$erro_xml <- conditionMessage(lido)
      return()
    }
    estado$lattes <- lido$lattes
    estado$artigos <- lido$artigos
    estado$identificacao <- lido$identificacao
    estado$data_solicitacao <- data_de_hoje()
    estado$escolhas <- list()
    estado$respostas <- list()
  })

  output$resumo_xml <- renderUI({
    if (!is.null(estado$erro_xml)) return(aviso(tipo = "erro", estado$erro_xml))
    lattes <- estado$lattes
    if (is.null(lattes)) return(NULL)
    artigos <- estado$artigos
    licencas <- lattes$licencas
    tagList(
      aviso(tipo = "sucesso", strong("Currículo lido com sucesso. ")),
      tabela_simples(data.frame(
        Item = c("Docente", "Número do Lattes", "Atualizado em", "Artigos em periódicos",
                 "Artigos com DOI", "Artigos com ISSN", "Licenças registradas",
                 "Campo PcD no Lattes", "Data da solicitação"),
        Valor = c(lattes$identificacao$nome, lattes$identificacao$numero_lattes,
                  formatar_data(lattes$identificacao$atualizado_em), nrow(artigos),
                  sum(!is.na(artigos$doi)), sum(!is.na(artigos$issn_padronizado)),
                  nrow(licencas),
                  if (is.na(lattes$pcd_xml)) "não preenchido" else lattes$pcd_xml,
                  formatar_data(estado$data_solicitacao))
      )),
      div(class = "apo-botoes", span(),
          actionButton("ir_complementos", "Continuar", class = "btn-primario"))
    )
  })

  observeEvent(input$ir_complementos, estado$etapa <- 2L)

  # ---------------------------------------------------------------------------
  # Etapa 2: questionário dinâmico (só pergunta o que o XML não respondeu)
  # ---------------------------------------------------------------------------
  pagina_complementos <- function() {
    lattes <- estado$lattes
    licencas <- lattes$licencas
    respostas <- estado$respostas
    sim_nao <- c("Não" = "nao", "Sim" = "sim")
    resposta_ou_vazio <- function(campo) if (is.null(respostas[[campo]])) character(0) else respostas[[campo]]

    tem_medica_xml <- any(licencas$categoria == "medica" & licencas$completa)

    bloco_licencas <- if (nrow(licencas) == 0) {
      aviso("Nenhuma licença foi encontrada no seu Lattes. Isso não significa que você não ",
            "tenha tido licenças: se for o caso, informe nas perguntas abaixo.")
    } else {
      pendentes <- which(!licencas$completa | licencas$categoria == "nao_mapeada")
      tagList(
        tabela_simples(data.frame(
          Tipo = licencas$tipo_lattes, Início = formatar_data(licencas$inicio),
          Fim = formatar_data(licencas$fim),
          `Nascimento/adoção` = formatar_data(licencas$data_nascimento_adocao),
          Tratamento = ifelse(licencas$completa & licencas$categoria == "parentalidade",
                              "Parentalidade reconhecida automaticamente",
                              ifelse(licencas$completa & licencas$categoria == "medica",
                                     "Licença médica reconhecida automaticamente",
                                     "Precisa de complemento (abaixo)")),
          check.names = FALSE)),
        lapply(pendentes, function(i) div(class = "apo-aviso alerta",
          strong(sprintf("Licença \"%s\" do Lattes: ", licencas$tipo_lattes[i])),
          "o tipo não é reconhecido automaticamente ou faltam datas. Como ela deve ser considerada?",
          selectInput(paste0("licenca_categoria_", i), NULL,
                      choices = c("Selecione..." = "", "Parentalidade (nascimento/adoção)" = "parentalidade",
                                  "Licença médica" = "medica", "Não se aplica" = "ignorar"),
                      selected = if (licencas$categoria[i] != "nao_mapeada") licencas$categoria[i] else ""),
          campo_periodo(paste0("licenca_datas_", i), "Início e fim da licença",
                         start = licencas$inicio[i], end = licencas$fim[i],
                         format = "dd/mm/yyyy", language = "pt-BR", separator = "até"),
          campo_data(paste0("licenca_nascimento_", i),
                    "Data do nascimento ou adoção (só para parentalidade)",
                    value = licencas$data_nascimento_adocao[i], format = "dd/mm/yyyy",
                    language = "pt-BR")
        ))
      )
    }

    pcd_xml <- lattes$pcd_xml
    pergunta_pcd <- if (is.na(pcd_xml)) {
      radioButtons("pcd_docente", "Você é pessoa com deficiência (PcD)?", sim_nao,
                   selected = resposta_ou_vazio("pcd_docente"), inline = TRUE)
    } else {
      valor_sugerido <- if (toupper(pcd_xml) %in% c("SIM", "S", "TRUE", "1")) "sim" else
        if (toupper(pcd_xml) %in% c("NAO", "NÃO", "N", "FALSE", "0")) "nao" else character(0)
      radioButtons("pcd_docente", sprintf(
        "Seu Lattes informa PcD = \"%s\". Confirme: você é pessoa com deficiência?", pcd_xml),
        sim_nao, selected = if (length(resposta_ou_vazio("pcd_docente"))) respostas$pcd_docente
        else valor_sugerido, inline = TRUE)
    }

    tagList(
      div(class = "apo-cartao",
        h3("Licenças encontradas no Lattes"),
        bloco_licencas),
      div(class = "apo-cartao",
        h3("Parentalidade"),
        p(class = "texto-suave pequeno", "Cada ocorrência de nascimento ou adoção dentro do período ",
          "acrescenta ", parametros_avaliacao$anos_por_parentalidade, " anos. ",
          "Ocorrências já registradas no Lattes não precisam ser repetidas."),
        radioButtons("tem_parentalidade_extra",
                     "Há ocorrências de parentalidade que NÃO estão no Lattes?", sim_nao,
                     selected = resposta_ou_vazio("tem_parentalidade_extra"), inline = TRUE),
        conditionalPanel("input.tem_parentalidade_extra == 'sim'",
          div(style = "display:flex;gap:12px;align-items:flex-end;flex-wrap:wrap",
              div(style = "min-width:240px", campo_data("nova_parentalidade",
                  "Data do nascimento ou da adoção", value = NA, format = "dd/mm/yyyy", language = "pt-BR")),
              actionButton("adicionar_parentalidade", "Adicionar", class = "btn-secundario",
                           style = "margin-bottom:15px")),
          uiOutput("lista_parentalidades"))),
      div(class = "apo-cartao",
        h3("Licença médica"),
        p(class = "texto-suave pequeno", "A duração efetiva é somada ao período (em dias). ",
          "Períodos sobrepostos contam uma vez só."),
        radioButtons("tem_licenca_medica",
                     if (tem_medica_xml) "Há outros períodos de licença médica, além dos do Lattes?"
                     else "Você teve licença médica que deva ser considerada?", sim_nao,
                     selected = resposta_ou_vazio("tem_licenca_medica"), inline = TRUE),
        conditionalPanel("input.tem_licenca_medica == 'sim'",
          div(style = "display:flex;gap:12px;align-items:flex-end;flex-wrap:wrap",
              div(style = "min-width:300px", campo_periodo("nova_licenca_medica", "Início e fim",
                  start = NA, end = NA, format = "dd/mm/yyyy", language = "pt-BR", separator = "até")),
              actionButton("adicionar_licenca_medica", "Adicionar", class = "btn-secundario",
                           style = "margin-bottom:15px")),
          uiOutput("lista_licencas_medicas"))),
      div(class = "apo-cartao",
        h3("Deficiência e cuidados especiais"),
        p(class = "texto-suave pequeno", "Cada pessoa (você, seu cônjuge ou cada dependente) com ",
          "deficiência ou condição que demande cuidados especiais contínuos acrescenta ",
          parametros_avaliacao$anos_por_condicao_especial, " anos. Não são pedidos documentos ",
          "nem diagnósticos, apenas a sua declaração."),
        pergunta_pcd,
        radioButtons("conjuge_condicao", paste("Seu cônjuge tem deficiência ou condição que demande",
                                               "cuidados especiais contínuos?"),
                     c(sim_nao, "Não tenho cônjuge" = "nao_aplica"),
                     selected = resposta_ou_vazio("conjuge_condicao"), inline = TRUE),
        numericInput("dependentes_condicao", paste("Quantos dependentes têm deficiência ou condição",
                                                   "que demande cuidados especiais contínuos?"),
                     value = if (is.null(respostas$dependentes_condicao)) 0 else respostas$dependentes_condicao,
                     min = 0, max = 20, step = 1, width = "260px")),
      uiOutput("erros_complementos"),
      div(class = "apo-botoes",
          actionButton("voltar_envio", "Voltar", class = "btn-secundario"),
          actionButton("ir_periodo", "Calcular período de avaliação", class = "btn-primario"))
    )
  }

  observeEvent(input$voltar_envio, estado$etapa <- 1L)

  # Listas de ocorrências declaradas, com opção de remover
  observeEvent(input$adicionar_parentalidade, {
    data <- input$nova_parentalidade
    if (length(data) == 0 || is.na(data)) {
      showNotification("Escolha a data do nascimento ou da adoção.", type = "warning")
      return()
    }
    if (data > data_de_hoje()) {
      showNotification("A data não pode estar no futuro.", type = "warning")
      return()
    }
    estado$parentalidades_declaradas <- unique(rbind(estado$parentalidades_declaradas,
                                                     data.frame(data_referencia = data)))
  })
  observeEvent(input$adicionar_licenca_medica, {
    datas <- input$nova_licenca_medica
    if (length(datas) != 2 || anyNA(datas)) {
      showNotification("Informe o início e o fim da licença.", type = "warning")
      return()
    }
    if (datas[2] < datas[1]) {
      showNotification("O fim da licença deve ser igual ou posterior ao início.", type = "warning")
      return()
    }
    estado$licencas_medicas_declaradas <- unique(rbind(estado$licencas_medicas_declaradas,
                                                       data.frame(inicio = datas[1], fim = datas[2])))
  })
  output$lista_parentalidades <- renderUI({
    lista <- estado$parentalidades_declaradas
    if (nrow(lista) == 0) return(p(class = "texto-suave pequeno", "Nenhuma ocorrência adicionada."))
    tagList(
      checkboxGroupInput("remover_parentalidades", "Ocorrências adicionadas (marque para remover):",
                         choices = setNames(seq_len(nrow(lista)), formatar_data(lista$data_referencia))),
      actionButton("confirmar_remocao_parentalidades", "Remover marcadas", class = "btn-link-discreto"))
  })
  observeEvent(input$confirmar_remocao_parentalidades, {
    remover <- as.integer(input$remover_parentalidades)
    if (length(remover)) estado$parentalidades_declaradas <- estado$parentalidades_declaradas[-remover, , drop = FALSE]
  })
  output$lista_licencas_medicas <- renderUI({
    lista <- estado$licencas_medicas_declaradas
    if (nrow(lista) == 0) return(p(class = "texto-suave pequeno", "Nenhum período adicionado."))
    rotulos <- paste(formatar_data(lista$inicio), "até", formatar_data(lista$fim),
                     sprintf("(%d dias)", as.integer(lista$fim - lista$inicio) + 1L))
    tagList(
      checkboxGroupInput("remover_licencas_medicas", "Períodos adicionados (marque para remover):",
                         choices = setNames(seq_len(nrow(lista)), rotulos)),
      actionButton("confirmar_remocao_licencas", "Remover marcados", class = "btn-link-discreto"))
  })
  observeEvent(input$confirmar_remocao_licencas, {
    remover <- as.integer(input$remover_licencas_medicas)
    if (length(remover)) estado$licencas_medicas_declaradas <- estado$licencas_medicas_declaradas[-remover, , drop = FALSE]
  })

  erros_complementos <- reactiveVal(character())
  output$erros_complementos <- renderUI({
    erros <- erros_complementos()
    if (length(erros) == 0) return(NULL)
    aviso(tipo = "erro", strong("Antes de continuar:"), tags$ul(class = "apo-lista", lapply(erros, tags$li)))
  })

  # Junta XML + respostas e calcula o período
  observeEvent(input$ir_periodo, {
    lattes <- estado$lattes
    licencas <- lattes$licencas
    erros <- character()
    declaracoes <- character()

    respostas <- list(
      tem_parentalidade_extra = input$tem_parentalidade_extra,
      tem_licenca_medica = input$tem_licenca_medica,
      pcd_docente = input$pcd_docente,
      conjuge_condicao = input$conjuge_condicao,
      dependentes_condicao = input$dependentes_condicao
    )
    estado$respostas <- respostas
    for (campo in c("tem_parentalidade_extra", "tem_licenca_medica", "pcd_docente", "conjuge_condicao")) {
      if (is.null(respostas[[campo]])) erros <- c(erros, "Responda todas as perguntas de sim/não.")
    }
    dependentes <- suppressWarnings(as.integer(respostas$dependentes_condicao))
    if (length(dependentes) == 0 || is.na(dependentes) || dependentes < 0) {
      erros <- c(erros, "Informe a quantidade de dependentes (0 se nenhum).")
      dependentes <- 0L
    }

    # Licenças do Lattes: as completas e reconhecidas entram direto; as demais
    # seguem a classificação feita pelo docente.
    parentalidades <- data.frame(data_referencia = as.Date(character()))
    medicas <- data.frame(inicio = as.Date(character()), fim = as.Date(character()))
    for (i in seq_len(nrow(licencas))) {
      categoria <- licencas$categoria[i]
      inicio <- licencas$inicio[i]
      fim <- licencas$fim[i]
      nascimento <- licencas$data_nascimento_adocao[i]
      if (!licencas$completa[i] || categoria == "nao_mapeada") {
        categoria <- input[[paste0("licenca_categoria_", i)]]
        datas <- input[[paste0("licenca_datas_", i)]]
        inicio <- if (length(datas) == 2) datas[1] else NA
        fim <- if (length(datas) == 2) datas[2] else NA
        nascimento <- input[[paste0("licenca_nascimento_", i)]]
        if (length(nascimento) == 0) nascimento <- NA
        if (is.null(categoria) || categoria == "") {
          erros <- c(erros, sprintf("Classifique a licença \"%s\" do Lattes.", licencas$tipo_lattes[i]))
          next
        }
        declaracoes <- c(declaracoes, sprintf("Licença \"%s\" do Lattes classificada pelo docente como %s",
                                              licencas$tipo_lattes[i],
                                              c(parentalidade = "parentalidade", medica = "licença médica",
                                                ignorar = "não aplicável")[[categoria]]))
      }
      if (categoria == "parentalidade") {
        referencia <- if (!is.na(nascimento)) nascimento else inicio
        if (is.na(referencia)) {
          erros <- c(erros, sprintf("Informe a data de nascimento/adoção da licença \"%s\".", licencas$tipo_lattes[i]))
        } else {
          parentalidades <- rbind(parentalidades, data.frame(data_referencia = as.Date(referencia)))
        }
      } else if (categoria == "medica") {
        if (is.na(inicio) || is.na(fim) || fim < inicio) {
          erros <- c(erros, sprintf("Informe início e fim válidos da licença \"%s\".", licencas$tipo_lattes[i]))
        } else {
          medicas <- rbind(medicas, data.frame(inicio = as.Date(inicio), fim = as.Date(fim)))
        }
      }
    }

    if (identical(respostas$tem_parentalidade_extra, "sim")) {
      extras <- estado$parentalidades_declaradas
      if (nrow(extras) == 0) erros <- c(erros, "Adicione as ocorrências de parentalidade ou marque \"Não\".")
      parentalidades <- rbind(parentalidades, extras)
      if (nrow(extras)) declaracoes <- c(declaracoes, paste0(
        "Parentalidade declarada (nascimento/adoção em ", paste(formatar_data(extras$data_referencia), collapse = ", "), ")"))
    }
    if (identical(respostas$tem_licenca_medica, "sim")) {
      extras <- estado$licencas_medicas_declaradas
      if (nrow(extras) == 0) erros <- c(erros, "Adicione os períodos de licença médica ou marque \"Não\".")
      medicas <- rbind(medicas, extras)
      if (nrow(extras)) declaracoes <- c(declaracoes, paste0(
        "Licença médica declarada (", paste(formatar_data(extras$inicio), "a", formatar_data(extras$fim), collapse = "; "), ")"))
    }

    condicoes <- 0L
    if (identical(respostas$pcd_docente, "sim")) {
      condicoes <- condicoes + 1L
      declaracoes <- c(declaracoes, if (is.na(lattes$pcd_xml)) "Docente PcD (declarado)"
                       else "Docente PcD (informado no Lattes e confirmado)")
    }
    if (identical(respostas$conjuge_condicao, "sim")) {
      condicoes <- condicoes + 1L
      declaracoes <- c(declaracoes, "Cônjuge com deficiência ou condição de cuidados especiais (declarado)")
    }
    if (dependentes > 0) {
      condicoes <- condicoes + dependentes
      declaracoes <- c(declaracoes, sprintf("%d dependente(s) com deficiência ou condição de cuidados especiais (declarado)", dependentes))
    }

    erros_complementos(unique(erros))
    if (length(erros) > 0) return()

    periodo <- calcular_periodo(estado$data_solicitacao, parentalidades, medicas, condicoes)
    estado$periodo <- periodo
    estado$declaracoes <- list(descricao = declaracoes)
    atualizar_tabela_e_selecao()
    estado$etapa <- 3L
  })

  # Recalcula a tabela (artigos x periódicos x período) e a seleção automática.
  # Só roda quando o período ou as escolhas de periódico mudam.
  atualizar_tabela_e_selecao <- function() {
    tabela <- montar_tabela_avaliacao(estado$artigos, estado$identificacao, estado$periodo,
                                      estado$escolhas)
    automatica <- selecao_automatica(tabela, estado$identificacao$percentis_anuais)
    estado$tabela <- tabela
    estado$selecao <- automatica$selecionados
    estado$observacoes_selecao <- automatica$observacoes
  }

  # ---------------------------------------------------------------------------
  # Etapa 3: período de avaliação
  # ---------------------------------------------------------------------------
  pagina_periodo <- function() {
    periodo <- estado$periodo
    tabela <- estado$tabela
    tagList(
      div(class = "apo-grade",
          indicador("Data da solicitação", formatar_data(periodo$data_solicitacao)),
          indicador("Início da janela", formatar_data(periodo$inicio_janela)),
          indicador("Duração total", paste(formatar_numero(periodo$duracao_total_anos, 2), "anos")),
          indicador("Artigos no período", sum(tabela$no_periodo))),
      div(class = "apo-cartao", style = "margin-top:20px",
        h3("Como o período foi calculado"),
        div(class = "apo-formula", sprintf("T = 4 + 2n + Dm + 2k = 4 + 2×%d + %s + 2×%d = %s anos",
            periodo$ocorrencias_parentalidade, formatar_numero(periodo$anos_licenca_medica, 2),
            periodo$condicoes_especiais, formatar_numero(periodo$duracao_total_anos, 2))),
        tabela_simples(data.frame(
          Componente = c("Período padrão", "Parentalidade (n)", "Licença médica (Dm)",
                         "PcD e cuidados especiais (k)"),
          Quantidade = c("-", periodo$ocorrencias_parentalidade,
                         paste(periodo$dias_licenca_medica, "dias"), periodo$condicoes_especiais),
          Acréscimo = c(paste(periodo$anos_padrao, "anos"),
                        paste("+", periodo$anos_parentalidade, "anos"),
                        paste("+", formatar_numero(periodo$anos_licenca_medica, 2), "anos"),
                        paste("+", periodo$anos_condicoes, "anos")))),
        p(class = "pequeno texto-suave", style = "margin-top:12px",
          sprintf("Janela: %s a %s. Como o Lattes informa só o ano de publicação, entram os artigos de %s.",
                  formatar_data(periodo$inicio_janela), formatar_data(periodo$fim_janela),
                  paste(range(periodo$anos_elegiveis), collapse = " a "))),
        if (length(periodo$parentalidades_fora_da_janela)) aviso(tipo = "alerta",
          "Ocorrências de parentalidade fora da janela não foram contadas: ",
          paste(formatar_data(periodo$parentalidades_fora_da_janela), collapse = ", "), "."),
        if (length(estado$declaracoes$descricao)) tagList(h3("Informações declaradas"),
          tags$ul(class = "apo-lista", lapply(estado$declaracoes$descricao, tags$li)))
      ),
      div(class = "apo-botoes",
          actionButton("voltar_complementos", "Voltar", class = "btn-secundario"),
          actionButton("ir_artigos", "Ver artigos", class = "btn-primario"))
    )
  }
  observeEvent(input$voltar_complementos, estado$etapa <- 2L)
  observeEvent(input$ir_artigos, estado$etapa <- 4L)

  # ---------------------------------------------------------------------------
  # Etapa 4: correspondências pendentes e seleção dos artigos
  # ---------------------------------------------------------------------------
  pagina_artigos <- function() {
    tagList(
      uiOutput("bloco_escolhas"),
      div(class = "apo-cartao",
        h3("Seleção dos artigos"),
        p(class = "texto-suave pequeno",
          "Os artigos abaixo estão no período e têm periódico identificado no Scimago. ",
          "A seleção automática marcou até ", parametros_avaliacao$maximo_artigos,
          " artigos com maior percentil. Clique nas linhas para marcar ou desmarcar."),
        uiOutput("painel_pontuacao"),
        uiOutput("filtros_selecao"),
        DT::DTOutput("tabela_selecao"),
        div(style = "margin-top:10px",
            actionButton("restaurar_selecao", "Restaurar seleção automática", class = "btn-link-discreto"))),
      div(class = "apo-cartao",
        h3("Demais artigos do currículo"),
        p(class = "texto-suave pequeno", "Mostrados para transparência; não podem ser selecionados."),
        uiOutput("outros_artigos")),
      div(class = "apo-botoes",
          actionButton("voltar_periodo", "Voltar", class = "btn-secundario"),
          actionButton("ir_resultado", "Confirmar seleção e ver resultado", class = "btn-primario"))
    )
  }
  observeEvent(input$voltar_periodo, estado$etapa <- 3L)

  output$bloco_escolhas <- renderUI({
    req(estado$etapa == 4L)
    identificacao <- isolate(estado$identificacao)
    artigos <- isolate(estado$artigos)
    periodo <- isolate(estado$periodo)
    pendentes <- identificacao$correspondencias[
      identificacao$correspondencias$situacao %in% c("escolha_necessaria", "confirmacao_necessaria"), ]
    pendentes <- pendentes[pendentes$artigo_id %in% artigos$artigo_id[artigos_no_periodo(artigos, periodo)], ]
    if (nrow(pendentes) == 0) return(NULL)
    escolhas_atuais <- isolate(estado$escolhas)
    div(class = "apo-cartao",
      h3("Confirme o periódico destes artigos"),
      p(class = "texto-suave pequeno", "Não foi possível identificar o periódico com segurança. ",
        "Escolha o registro correto do Scimago ou \"Nenhum destes\"."),
      lapply(pendentes$artigo_id, function(id) {
        artigo <- artigos[artigos$artigo_id == id, ]
        candidatos <- identificacao$candidatos[identificacao$candidatos$artigo_id == id, ]
        rotulos <- sprintf("%s (ISSN %s%s)", candidatos$titulo_scimago, candidatos$issns_scimago,
                           ifelse(is.na(candidatos$editora), "", paste0("; ", candidatos$editora)))
        atual <- escolhas_atuais[[as.character(id)]]
        div(class = "apo-aviso",
          strong(artigo$titulo), br(),
          span(class = "pequeno texto-suave", sprintf("%s · Lattes: %s · ISSN %s", artigo$ano,
               artigo$periodico_original, ifelse(is.na(artigo$issn_original), "não informado", artigo$issn_original))),
          radioButtons(paste0("escolha_", id), NULL,
                       choices = c(setNames(as.character(candidatos$source_id), rotulos), "Nenhum destes" = "nenhum"),
                       selected = if (is.null(atual)) character(0) else if (is.na(atual)) "nenhum" else as.character(atual)))
      }),
      actionButton("aplicar_escolhas", "Aplicar escolhas", class = "btn-secundario")
    )
  })

  observeEvent(input$aplicar_escolhas, {
    pendentes <- estado$identificacao$correspondencias$artigo_id[
      estado$identificacao$correspondencias$situacao %in% c("escolha_necessaria", "confirmacao_necessaria")]
    escolhas <- list()
    for (id in pendentes) {
      valor <- input[[paste0("escolha_", id)]]
      if (is.null(valor)) next
      escolhas[[as.character(id)]] <- if (valor == "nenhum") NA_real_ else as.numeric(valor)
    }
    estado$escolhas <- escolhas
    atualizar_tabela_e_selecao()
    showNotification("Escolhas aplicadas; a seleção automática foi refeita.", type = "message")
  })

  # linhas que aparecem na tabela de seleção
  artigos_para_selecao <- reactive({
    tabela <- estado$tabela
    req(tabela)
    selecionaveis <- tabela[artigos_selecionaveis(tabela), ]
    
    # Filtro por área: mantém os artigos cujo periódico aparece nessa área
    # do Scimago em algum ano de 2022 a 2025
    area <- input$filtro_area
    if (!is.null(area) && area != "todas") {
      areas <- areas_por_periodico()
      selecionaveis <- selecionaveis[
        selecionaveis$source_id_final %in% areas$source_id[areas$area == area], ]
    }
    # Filtro por revista (título do periódico no Scimago)
    revista <- input$filtro_revista
    if (!is.null(revista) && revista != "todas") {
      selecionaveis <- selecionaveis[selecionaveis$titulo_scimago %in% revista, ]
    }
    selecionaveis[order(-selecionaveis$percentil_maximo, selecionaveis$artigo_id), ]
  })
  
  # Áreas em que cada periódico aparece (já buscadas no banco junto com os
  # indicadores; o filtro não faz nenhuma consulta nova)
  areas_por_periodico <- reactive({
    indicadores <- estado$identificacao$indicadores
    req(indicadores)
    unique(indicadores[, c("source_id", "area")])
  })
  
  output$filtros_selecao <- renderUI({
    tabela <- estado$tabela
    req(tabela)
    selecionaveis <- tabela[artigos_selecionaveis(tabela), ]
    areas <- areas_por_periodico()
    todas_areas <- dbGetQuery(conexao, "SELECT nome FROM areas ORDER BY nome")$nome
    quantidade <- vapply(todas_areas, function(area) {
      sum(selecionaveis$source_id_final %in% areas$source_id[areas$area == area])
    }, integer(1))
    opcoes_area <- setNames(todas_areas, sprintf("%s (%d artigo%s)", todas_areas, quantidade,
                                                 ifelse(quantidade == 1, "", "s")))
    opcoes_revista <- sort(unique(selecionaveis$titulo_scimago))
    tagList(
      div(class = "apo-filtros",
          selectInput("filtro_area", "Filtrar por área",
                      choices = c("Todas as áreas" = "todas", opcoes_area),
                      selected = isolate(input$filtro_area)),
          selectInput("filtro_revista", "Filtrar por revista",
                      choices = c("Todas as revistas" = "todas", opcoes_revista),
                      selected = isolate(input$filtro_revista))),
      p(class = "pequeno texto-suave",
        "Os filtros mudam só o que aparece na tabela. Os artigos já marcados continuam ",
        "selecionados e a pontuação não muda.")
    )
  })

  output$tabela_selecao <- DT::renderDT({
    dados <- artigos_para_selecao()
    linhas_selecionadas <- which(dados$artigo_id %in% isolate(estado$selecao))
    exibicao <- data.frame(
      Ano = dados$ano, Artigo = dados$titulo, `Periódico (Scimago)` = dados$titulo_scimago,
      `Percentil máximo` = formatar_numero(dados$percentil_maximo),
      `Onde (ano e área)` = dados$onde_maximo,
      Identificação = dados$metodo_final,
      Situação = ifelse(dados$situacao_final == "elegivel", "Contribui", "Abaixo de 0,25"),
      check.names = FALSE)
    DT::datatable(exibicao, rownames = FALSE,
                  selection = list(mode = "multiple", selected = linhas_selecionadas),
                  options = list(dom = "t", paging = FALSE, ordering = FALSE,
                                 language = list(emptyTable = "Nenhum artigo com periódico nesta área ou revista.")))
  })
  proxy_tabela <- DT::dataTableProxy("tabela_selecao")

  observeEvent(input$tabela_selecao_rows_selected, ignoreNULL = FALSE, {
    dados <- artigos_para_selecao()
    # artigos marcados que o filtro está escondendo continuam selecionados
    escondidos <- setdiff(estado$selecao, dados$artigo_id)
    escolhidos <- c(escondidos, dados$artigo_id[input$tabela_selecao_rows_selected])
    if (length(escolhidos) > parametros_avaliacao$maximo_artigos) {
      showNotification(sprintf("Selecione no máximo %d artigos.", parametros_avaliacao$maximo_artigos),
                       type = "warning")
      DT::selectRows(proxy_tabela, which(dados$artigo_id %in% estado$selecao))
      return()
    }
    estado$selecao <- escolhidos
  })

  observeEvent(input$restaurar_selecao, {
    automatica <- selecao_automatica(estado$tabela, estado$identificacao$percentis_anuais)
    estado$selecao <- automatica$selecionados
    estado$observacoes_selecao <- automatica$observacoes
    DT::selectRows(proxy_tabela, which(artigos_para_selecao()$artigo_id %in% automatica$selecionados))
  })

  # Pontuação ao vivo: só soma a seleção (nenhuma consulta ao banco)
  output$painel_pontuacao <- renderUI({
    req(estado$tabela)
    pontuacao <- calcular_pontuacao(estado$tabela, estado$selecao)
    tagList(
      div(style = "display:flex;justify-content:space-between;align-items:baseline;flex-wrap:wrap;gap:8px",
          div(strong("Pontuação da seleção: "), span(style = "font-size:1.3rem;font-weight:700",
              formatar_numero(pontuacao$pontuacao)), span(class = "texto-suave",
              sprintf(" / mínimo %s", formatar_numero(pontuacao$pontuacao_minima, 2)))),
          span(class = paste("apo-etiqueta", if (pontuacao$atingiu) "ok" else "atencao"),
               if (pontuacao$atingiu) "Atinge o critério" else "Não atinge o critério")),
      barra_pontuacao(pontuacao$pontuacao),
      div(class = "pequeno texto-suave", pontuacao$memoria),
      explicacao_pontuacao(),
      if (length(estado$observacoes_selecao)) aviso(tipo = "alerta", estado$observacoes_selecao)
    )
  })

  output$outros_artigos <- renderUI({
    tabela <- estado$tabela
    req(tabela)
    outros <- tabela[!artigos_selecionaveis(tabela), ]
    if (nrow(outros) == 0) return(p(class = "texto-suave pequeno", "Nenhum."))
    outros <- outros[order(outros$situacao_final, -outros$ano), ]
    tabela_simples(data.frame(Ano = outros$ano, Artigo = outros$titulo,
                              `Periódico (Lattes)` = outros$periodico_original,
                              Motivo = unname(rotulos_situacao[outros$situacao_final]), check.names = FALSE))
  })

  observeEvent(input$ir_resultado, {
    estado$resultado <- montar_resultado(
      email = estado$email, identificacao_docente = estado$lattes$identificacao,
      periodo = estado$periodo, tabela = estado$tabela, selecionados = estado$selecao,
      observacoes_selecao = estado$observacoes_selecao, declaracoes = estado$declaracoes,
      licencas_xml = estado$lattes$licencas)
    tryCatch(salvar_resultado(estado$resultado),
             error = function(e) showNotification("Não foi possível salvar o histórico.", type = "warning"))
    estado$etapa <- 5L
  })

  # ---------------------------------------------------------------------------
  # Etapa 5: dashboard de resultado
  # ---------------------------------------------------------------------------
  pagina_resultado <- function() {
    resultado <- estado$resultado
    periodo <- resultado$periodo
    selecao <- resultado$selecao
    tagList(
      div(class = "apo-grade",
          indicador("Pontuação obtida", formatar_numero(resultado$pontuacao),
                    if (resultado$atingiu) "sucesso" else "erro"),
          indicador("Pontuação mínima", formatar_numero(resultado$pontuacao_minima, 2)),
          indicador("Situação", texto_situacao(resultado), if (resultado$atingiu) "sucesso" else "erro",
                    valor_texto = TRUE)),
      p(class = "pequeno texto-suave", style = "margin-top:10px",
        "Esta avaliação verifica apenas o critério de pontuação; ela não concede credenciamento."),
      div(class = "apo-cartao",
        h3("Memória de cálculo"),
        div(class = "apo-formula", resultado$memoria),
        barra_pontuacao(resultado$pontuacao),
        p(class = "pequeno texto-suave", "P = Σ pᵢ · I(pᵢ ≥ 0,25), com pᵢ = maior percentil do ",
          "periódico entre todas as áreas e os anos de ", min(parametros_avaliacao$anos_sjr), " a ",
          max(parametros_avaliacao$anos_sjr), ".")),
      div(class = "apo-cartao",
        h3("Artigos considerados"),
        if (nrow(selecao) == 0) p("Nenhum artigo selecionado.") else tabela_simples(data.frame(
          Artigo = paste0(selecao$titulo, ifelse(is.na(selecao$doi), "", paste0(" · DOI ", selecao$doi))),
          Ano = selecao$ano,
          Periódico = paste0(selecao$titulo_scimago, " · ISSN ", selecao$issns_scimago),
          Identificação = selecao$metodo_final,
          `Percentil máx.` = formatar_numero(selecao$percentil_maximo),
          `Ano e área do máximo` = selecao$onde_maximo,
          Contribuição = formatar_numero(selecao$contribuicao), check.names = FALSE),
          colunas_numericas = c("Percentil máx.", "Contribuição"))),
      div(class = "apo-cartao",
        h3("Período de avaliação"),
        tabela_simples(data.frame(
          Item = c("Data da solicitação", "Período padrão", "Ampliação por parentalidade",
                   "Ampliação por licença médica", "Ampliação por PcD e cuidados especiais",
                   "Duração total", "Período analisado"),
          Valor = c(formatar_data(periodo$data_solicitacao), paste(periodo$anos_padrao, "anos"),
                    sprintf("%d ocorrência(s): +%d anos", periodo$ocorrencias_parentalidade, periodo$anos_parentalidade),
                    sprintf("%s dias: +%s anos", periodo$dias_licenca_medica, formatar_numero(periodo$anos_licenca_medica, 2)),
                    sprintf("%d pessoa(s): +%d anos", periodo$condicoes_especiais, periodo$anos_condicoes),
                    paste(formatar_numero(periodo$duracao_total_anos, 2), "anos"),
                    sprintf("%s a %s (artigos de %s)", formatar_data(periodo$inicio_janela),
                            formatar_data(periodo$fim_janela), paste(range(periodo$anos_elegiveis), collapse = " a ")))))),
      div(class = "apo-cartao",
        h3("Pendências"),
        if (length(resultado$pendencias) == 0) p("Nenhuma pendência registrada.")
        else tags$ul(class = "apo-lista", lapply(resultado$pendencias, tags$li))),
      div(class = "apo-botoes",
          div(actionButton("voltar_artigos", "Alterar seleção", class = "btn-secundario"), " ",
              actionButton("nova_avaliacao", "Nova avaliação", class = "btn-link-discreto")),
          downloadButton("baixar_pdf", "Baixar relatório em PDF", class = "btn-primario"))
    )
  }
  observeEvent(input$voltar_artigos, estado$etapa <- 4L)
  observeEvent(input$nova_avaliacao, limpar_dados_do_docente())

  output$baixar_pdf <- downloadHandler(
    filename = function() paste0("avaliacao_", estado$resultado$codigo, ".pdf"),
    content = function(arquivo) {
      withProgress(message = "Gerando o relatório...", value = 0.3, {
        gerar_relatorio_pdf(estado$resultado, arquivo)
      })
    },
    contentType = "application/pdf"
  )
}