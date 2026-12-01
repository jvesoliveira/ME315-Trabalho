# =============================================================================
# interface_componentes.R
# -----------------------------------------------------------------------------
# Peças visuais da interface (só HTML; nenhuma regra de negócio aqui).
# A mesma função ui_principal() é usada pelo app.qmd (Quarto) e pelo app.R.
# =============================================================================

library(shiny)

# O CSS e o JavaScript de www/ entram como uma "dependência HTML" do
# htmltools: o Shiny (e o Quarto) copiam os arquivos e colocam as tags
# <link> e <script> no cabeçalho da página automaticamente.
dependencia_visual <- function() {
  htmltools::htmlDependency(
    name = "apotheosis", version = "1.0.0",
    src = c(file = normalizePath("www")),
    stylesheet = "css/apotheosis.css",
    script = "js/apotheosis.js",
    head = paste0(
      '<meta name="viewport" content="width=device-width, initial-scale=1">',
      '<link rel="preconnect" href="https://fonts.googleapis.com">',
      '<link rel="stylesheet" href="https://fonts.googleapis.com/css2?',
      'family=Cinzel:wght@600;700&family=Inter:wght@400;500;600;700&display=swap">')
  )
}

ui_principal <- function() {
  htmltools::attachDependencies(uiOutput("pagina"), dependencia_visual())
}

nomes_etapas <- c("Currículo Lattes", "Complementos", "Período", "Artigos", "Resultado")

componente_topo <- function(email) {
  tags$header(class = "apo-topo", div(class = "apo-container",
    div(class = "marca", "Project Apotheosis",
        tags$small("Critério de pontuação · credenciamento docente")),
    div(class = "apo-topo-acoes",
        span(class = "email", email),
        tags$button(id = "alternar_tema", type = "button", class = "btn btn-link-discreto",
                    title = "Alternar modo claro/escuro", "◐ Tema"),
        actionButton("sair", "Sair", class = "btn-link-discreto"))
  ))
}

componente_etapas <- function(atual) {
  tags$ol(class = "apo-etapas", lapply(seq_along(nomes_etapas), function(i) {
    classe <- if (i == atual) "atual" else if (i < atual) "feita" else ""
    tags$li(class = classe, span(class = "numero", if (i < atual) "✓" else i), nomes_etapas[i])
  }))
}

componente_login <- function(mensagem = NULL, email = NULL) {
  div(class = "apo-container", div(class = "apo-login",
    div(style = "text-align:right", tags$button(id = "alternar_tema", type = "button",
                                                class = "btn btn-link-discreto", "◐ Tema")),
    div(class = "apo-cartao",
      h2("Project Apotheosis"),
      div(class = "subtitulo", "Avaliação do critério de pontuação para credenciamento docente"),
      textInput("login_email", "E-mail institucional", value = if (is.null(email)) "" else email,
                placeholder = "nome@unicamp.br"),
      passwordInput("login_senha", "Senha de acesso"),
      if (!is.null(mensagem) && nzchar(mensagem)) div(class = "apo-aviso erro", mensagem),
      actionButton("entrar", "Entrar", class = "btn-primario", width = "100%"),
      p(class = "texto-suave pequeno", style = "margin-top:16px;margin-bottom:0",
        "Acesso para e-mails @unicamp.br, @dac.unicamp.br e @g.unicamp.br. ",
        "A senha é a senha geral divulgada pela coordenação.")
    )
  ))
}

aviso <- function(..., tipo = "") div(class = paste("apo-aviso", tipo), ...)

indicador <- function(rotulo, valor, classe = "", valor_texto = FALSE) {
  div(class = paste("apo-indicador", classe),
      div(class = "rotulo", rotulo),
      div(class = paste("valor", if (valor_texto) "texto"), valor))
}

barra_pontuacao <- function(pontuacao, minima = parametros_avaliacao$pontuacao_minima,
                            escala = parametros_avaliacao$maximo_artigos) {
  largura <- min(100, 100 * pontuacao / escala)
  posicao_meta <- 100 * minima / escala
  div(class = "apo-barra",
      div(class = paste("preenchido", if (pontuacao >= minima) "atingiu"),
          style = sprintf("width:%.1f%%", largura)),
      div(class = "meta", style = sprintf("left:%.1f%%", posicao_meta),
          title = paste("Mínimo exigido:", formatar_numero(minima, 2))))
}

# Tabela HTML simples (para quadros pequenos que não precisam de busca/ordem)
tabela_simples <- function(dados, colunas_numericas = character()) {
  div(class = "apo-rolagem", tags$table(class = "apo-tabela-simples",
    tags$thead(tags$tr(lapply(names(dados), function(nome)
      tags$th(class = if (nome %in% colunas_numericas) "numero", nome)))),
    tags$tbody(lapply(seq_len(nrow(dados)), function(i) tags$tr(lapply(names(dados), function(nome)
      tags$td(class = if (nome %in% colunas_numericas) "numero",
              if (is.na(dados[[nome]][i])) "-" else as.character(dados[[nome]][i]))))))
  ))
}

formatar_data <- function(data) ifelse(is.na(data), "-", format(as.Date(data), "%d/%m/%Y"))

# Campos de data em português. Quando não há data inicial (NA), o Shiny avisa
# que não conseguiu converter o valor, mas o campo aparece vazio, que é o que
# queremos; por isso o aviso é silenciado.
campo_data <- function(...) suppressWarnings(dateInput(..., weekstart = 0))
campo_periodo <- function(...) suppressWarnings(dateRangeInput(..., weekstart = 0))

# Explicação curta da pontuação, conforme o Case
explicacao_pontuacao <- function() {
  div(class = "apo-aviso",
      strong("Como a pontuação é calculada"),
      tags$ul(class = "apo-lista pequeno",
              tags$li(HTML("<b>P = p<sub>1</sub> + p<sub>2</sub> + p<sub>3</sub> + p<sub>4</sub></b>: ",
                           "soma das notas dos até 4 artigos selecionados (Artigo X do Case).")),
              tags$li(HTML("<b>Nota do artigo (p<sub>i</sub>)</b>: maior percentil do periódico entre ",
                           "todas as áreas do Scimago e os anos de 2022 a 2025.")),
              tags$li(HTML("<b>Percentil</b>: posição do SJR do periódico dentro da sua área e do seu ano, ",
                           "de 0 (menor SJR) a 1 (maior SJR).")),
              tags$li(HTML("Só somam pontos os artigos com nota <b>maior ou igual a 0,25</b>; os demais contam zero.")),
              tags$li(HTML("O critério é atingido quando <b>P &ge; 1,25</b>."))
      )
  )
}