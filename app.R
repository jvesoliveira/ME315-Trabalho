# =============================================================================
# app.R
# -----------------------------------------------------------------------------
# Ponto de entrada alternativo, em Shiny "puro", com a MESMA interface e o
# MESMO servidor do app.qmd. Existe porque alguns serviços de hospedagem
# (como o shinyapps.io) publicam apps Shiny mas não documentos Quarto.
#
#   shiny::runApp()          (na pasta do projeto)
# =============================================================================
source(file.path("R", "carregar_modulos.R"), encoding = "UTF-8")
carregar_modulos(".")

interface <- bslib::page(
  title = "Project Apotheosis",
  theme = bslib::bs_theme(version = 5),
  lang = "pt-BR",
  ui_principal()
)

shinyApp(interface, servidor_principal)
