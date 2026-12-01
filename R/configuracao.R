# =============================================================================
# configuracao.R
# -----------------------------------------------------------------------------
# Todas as regras e decisões metodológicas do projeto ficam reunidas aqui.
# A ideia é que nenhuma regra que afete a pontuação fique "escondida" dentro de
# outra função: se o professor mudar uma interpretação, basta alterar este
# arquivo (e rodar os testes de novo).
#
# As decisões marcadas como "DECISÃO" vieram da Etapa 1 (diagnóstico) e foram
# adotadas pelas recomendações. Elas estão documentadas no README.
# =============================================================================

parametros_avaliacao <- list(

  # ---------------------------------------------------------------------------
  # Artigo X (Case_ME315): pontuação
  # ---------------------------------------------------------------------------
  pontuacao_minima = 1.25, # P mínimo exigido
  percentil_minimo_artigo = 0.25, # I(p_i >= 0,25)
  maximo_artigos = 4, # até quatro artigos indicados

  # Anos do Scimago usados para avaliar QUALQUER artigo elegível.
  # Regra aprovada: o ano de publicação só define a elegibilidade temporal;
  # os indicadores vêm sempre de 2022 a 2025.
  anos_sjr = 2022:2025,

  # Tipo de fonte aceito no Scimago (o resto é descartado na importação).
  tipo_periodico_aceito = "journal",

  # DECISÃO 1 (PERCENTRANK.INC): o Excel trunca o resultado em 3 casas por
  # padrão (argumento "significância" = 3). Use NA para não truncar.
  casas_decimais_percentil = 3,

  # DECISÃO A: o Scimago coloca alguns periódicos no arquivo de uma área que
  # não aparece na coluna "Areas" (que traz a classificação ATUAL do periódico).
  # TRUE = respeitar o arquivo (o periódico conta naquela área e ano).
  manter_area_fora_da_coluna_areas = TRUE,

  # ---------------------------------------------------------------------------
  # Artigo Y (Case_ME315): período de avaliação (regras aprovadas pelo professor)
  # ---------------------------------------------------------------------------
  anos_periodo_padrao = 4,
  anos_por_parentalidade = 2, # +2 anos por ocorrência, sem teto
  anos_por_condicao_especial = 2, # +2 anos por pessoa (PcD/cuidados), sem teto
  dias_por_ano = 365.25, # só para EXIBIR a licença médica em anos

  # DECISÃO B: só contam ocorrências de parentalidade e licenças médicas que
  # caem dentro da janela de avaliação (para licença médica, só a parte que cai
  # dentro da janela). FALSE = contar todas as ocorrências declaradas.
  contar_ocorrencias_somente_na_janela = TRUE,

  # DECISÃO 2 (anos de fronteira): o Lattes só informa o ANO do artigo. Um
  # artigo é elegível se o ano dele intersecta a janela, nas duas pontas.
  # Artigos com ano posterior ao ano da solicitação ficam de fora.
  incluir_anos_de_fronteira = TRUE,

  # DECISÕES 3 e 4 (tipos de licença do Lattes). Só PATERNIDADE foi confirmado
  # no XML de exemplo. Qualquer outro valor é tratado como "não mapeado" e o
  # docente é convidado a classificar e completar o registro no formulário.
  tipos_licenca_parentalidade = c("PATERNIDADE"),
  tipos_licenca_medica = character(0)
)

# -----------------------------------------------------------------------------
# Acesso (autenticação por e-mail institucional + senha geral)
# -----------------------------------------------------------------------------
parametros_acesso <- list(
  dominios_autorizados = c("unicamp.br", "dac.unicamp.br", "g.unicamp.br"),
  maximo_tentativas = 5, # tentativas erradas seguidas antes do bloqueio
  minutos_bloqueio = 15,
  minutos_inatividade = 30, # sessão encerrada após este tempo sem uso
  # Nome da variável de ambiente que guarda o HASH da senha geral (nunca a senha)
  variavel_hash_senha = "APOTHEOSIS_SENHA_HASH",
  hash_senha_padrao = '$7$C6..../....hVKZX.JZ5UzBCMq21dB3l346Qv2fTFmWEBsRKw9SFCC$xKBqvaMHNme9w5bY5iPUqOLUV7jtikUxZmeR/MzuG13'
)

# -----------------------------------------------------------------------------
# Banco de dados e arquivos
# -----------------------------------------------------------------------------
parametros_sistema <- list(
  # Caminho do banco. Pode ser trocado pela variável de ambiente APOTHEOSIS_BANCO
  # (útil na hospedagem, onde a pasta persistente costuma ser outra).
  caminho_banco = Sys.getenv("APOTHEOSIS_BANCO", "project_apotheosis.sqlite"),
  pasta_scimago = file.path("data", "scimago"),
  # Persistir o resultado final das avaliações (pendência 14). Desligado por
  # padrão: nenhum dado do docente é gravado em disco.
  persistir_resultados = identical(Sys.getenv("APOTHEOSIS_PERSISTIR"), "1"),
  tamanho_maximo_xml_mb = 10
)
