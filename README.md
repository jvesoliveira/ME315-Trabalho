# Project Apotheosis

Aplicação web em **R + Shiny + Quarto + SQLite** que verifica se um docente atinge o critério de pontuação do credenciamento (Artigo X do `Case_ME315.pdf`), a partir do currículo Lattes em XML e dos rankings Scimago (SJR) de 2022 a 2025.

A aplicação **não concede credenciamento**: ela só informa se a pontuação mínima de 1,25 foi atingida e mostra a memória de cálculo.

Disciplina: ME315, Manipulação de Banco de Dados (UNICAMP).

---

## 1. Como instalar

Requisitos:

| Programa | Versão testada | Para quê |
|---|---|---|
| R | 4.3.3 | linguagem do projeto |
| Quarto | 1.6.42 | executa o `app.qmd` e gera o PDF (formato typst, sem LaTeX) |
| Pacotes R | ver abaixo | |

```r
install.packages(c("shiny", "bslib", "DBI", "RSQLite", "xml2", "readr", "stringi",
                   "sodium", "DT", "htmltools", "knitr", "rmarkdown", "testthat", "withr"))
```

Use um ambiente em UTF-8 (padrão no RStudio, no Windows 10+ e no macOS). No Linux, se aparecer "invalid input found on input connection", rode antes `export LANG=C.UTF-8`.

## 2. Como executar

Todos os comandos são rodados **na pasta raiz do projeto**.

```bash
# 1) Montar o banco a partir dos 108 CSVs (uma vez, cerca de 20 s)
Rscript scripts/construir_banco.R

# 2) Gerar o hash da senha geral e guardá-lo no .Renviron (ver seção 6)
Rscript scripts/gerar_hash_senha.R

# 3) Abrir a aplicação
quarto serve app.qmd
```

Alternativa sem Quarto, com a mesma interface: `Rscript -e "shiny::runApp()"` (usa o `app.R`). O PDF continua precisando do Quarto instalado.

O banco `project_apotheosis.sqlite` já acompanha o projeto. O passo 1 só é necessário se os CSVs forem trocados.

## 3. Como testar

```bash
Rscript tests/rodar_testes.R
```

São 108 verificações em 6 arquivos. Todas passam.

| Arquivo | O que cobre |
|---|---|
| `test_percentis.R` | exemplos do PERCENTRANK.INC da documentação do Excel, empates, extremos, ausentes, grupos pequenos, SQL igual a R |
| `test_periodo.R` | 4 anos, parentalidade (1 e várias), licença fracionária e sobreposta, PcD, combinação, fronteira |
| `test_identificacao.R` | ISSN impresso/eletrônico, ISSN ausente, sem correspondência, título único, múltiplos candidatos, conflitos, duplicatas |
| `test_pontuacao.R` | 4 artigos, menos de 4, abaixo de 0,25, exatamente 1,25, seleção manual, empates |
| `test_autenticacao_xml.R` | domínios, senha por hash, bloqueio, XML inválido, licença não mapeada |
| `test_integracao.R` | fluxo completo com o XML de exemplo e o banco real, até o PDF |

## 4. Organização

```text
project-apotheosis/
├── app.qmd                     documento Quarto que executa a aplicação
├── app.R                       mesma aplicação em Shiny puro (para hospedagens sem Quarto)
├── project_apotheosis.sqlite   banco com os dados do Scimago e os percentis
├── R/
│   ├── configuracao.R          TODAS as regras e decisões metodológicas (parâmetros)
│   ├── carregar_modulos.R      carrega os arquivos abaixo na ordem
│   ├── conexao_banco.R         conexão e esquema relacional (CREATE TABLE)
│   ├── padronizacao.R          limpeza de ISSN, títulos, datas e decimais
│   ├── processamento_scimago.R importação dos CSVs e percentis em SQL
│   ├── calculo_percentis.R     PERCENTRANK.INC em R (testes e conferência)
│   ├── leitura_xml.R           leitura do Lattes com xml2
│   ├── processamento_lattes.R  padronização dos artigos e duplicidades
│   ├── calculo_periodo.R       janela de avaliação e ampliações
│   ├── identificacao_periodicos.R  artigo -> periódico (SQL) e indicadores
│   ├── selecao_artigos.R       classificação dos artigos e seleção automática
│   ├── avaliacao.R             pontuação, pendências e objeto "resultado"
│   ├── relatorio_pdf.R         geração do PDF
│   ├── autenticacao.R          e-mail institucional, senha geral, bloqueio
│   ├── interface_componentes.R peças visuais
│   └── interface_servidor.R    lógica das telas (só orquestra)
├── relatorio/relatorio.qmd     modelo do PDF
├── www/css, www/js             tema visual e modo escuro
├── data/scimago/               108 CSVs (2022–2025 × 27 áreas)
├── data/exemplos/              XML Lattes de exemplo, sem dados pessoais
├── scripts/                    construir banco, gerar hash, anonimizar exemplo
├── docs/                       capturas de tela e PDF de exemplo
└── tests/                      testes testthat
```

O fluxo dos dados é:

```
CSVs Scimago ──(1 vez)──> SQLite (periodicos, issns, sjr_anual, classificacoes + percentil)
                                         │
XML Lattes ─> artigos ─> TEMP TABLE ─> JOIN por ISSN/título ─> MAX(percentil) por periódico
                                         │
questionário ─> período ─> artigos elegíveis ─> seleção (até 4) ─> P ─> dashboard e PDF
```

## 5. Dados e modelo relacional

### 5.1. Os CSVs do Scimago (diagnóstico da Etapa 1)

- 108 arquivos, 27 áreas × 4 anos. Separador `;`, decimal `,`, UTF-8 sem BOM, 26 colunas em todos.
- O nome tem às vezes dois espaços (`scimagojr 2025  Subject Area - ...`). A leitura usa uma expressão regular que aceita isso.
- `Publisher` aparece duas vezes (idênticas) e `Total Docs. (AAAA)` muda de nome por ano. A importação valida o cabeçalho e para se algo for diferente.
- Só o arquivo 2023/Environmental Science tinha tipos diferentes de `journal` (72 linhas). Eles são descartados no código.
- 13.546 linhas sem SJR: ficam no banco com `sjr = NULL` e não entram no cálculo do percentil.

### 5.2. Tabelas

| Tabela | Chave | Conteúdo | Linhas |
|---|---|---|---|
| `areas` | `area_id` | 27 áreas | 27 |
| `periodicos` | `source_id` (Sourceid) | título, título padronizado, editora, tipo | 31.449 |
| `issns` | (`issn`, `source_id`) | 1 ou 2 ISSNs por periódico | 52.537 |
| `sjr_anual` | (`source_id`, `ano`) | SJR e quartil do periódico no ano | 122.442 |
| `classificacoes` | (`source_id`, `ano`, `area_id`) | em que área o periódico estava, e o percentil | 206.664 |
| `arquivos_importados` | `arquivo` | auditoria da importação | 108 |
| `avaliacoes`, `avaliacoes_artigos` | | resultados (só se a persistência for ligada) | 0 |

Por que assim (testado na Etapa 1):

- `Sourceid` nunca repete dentro de um arquivo, e título, ISSN e tipo são iguais em todos os arquivos. Por isso ele é a chave de `periodicos`.
- O SJR de um periódico é **o mesmo em todas as áreas** de um ano. Por isso ele fica em `sjr_anual` (uma vez por ano), e não repetido por área.
- O percentil depende da área (é calculado dentro de cada grupo ano × área). Por isso ele fica em `classificacoes`.
- A chave de `issns` é (`issn`, `source_id`) para o banco aceitar um ISSN compartilhado. Isso não ocorre nos dados atuais, mas se ocorrer a identificação detecta o conflito em vez de a importação falhar.

### 5.3. Onde o SQL trabalha

| Operação | Arquivo | Comandos |
|---|---|---|
| Percentil por ano e área | `processamento_scimago.R` | `WITH`, `INNER JOIN`, `WHERE`, `RANK() OVER (PARTITION BY ... ORDER BY)`, `COUNT(*) OVER`, `UPDATE ... FROM` |
| Artigo → periódico por ISSN e por título | `identificacao_periodicos.R` | `INNER JOIN` com tabela temporária |
| Indicadores 2022–2025 | idem | `INNER JOIN` de 4 tabelas, `BETWEEN`, `ORDER BY` |
| Percentil máximo e percentis anuais | idem | `GROUP BY`, `MAX`, `COUNT` |
| ISSNs de cada periódico | idem | `LEFT JOIN`, `GROUP_CONCAT` |
| Resumo por ano | `scripts/construir_banco.R` | `COUNT(DISTINCT)`, `SUM`, `GROUP BY` |

O percentil é calculado **uma vez**, na construção do banco. Durante o uso, cada docente gera só 4 consultas pequenas (cerca de 0,3 s no total), e trocar a seleção de artigos não faz nenhuma consulta: só a soma é refeita.

**Como o SQL reproduz o PERCENTRANK.INC.** O Excel calcula (quantidade de valores menores que x) / (n − 1). `RANK()` devolve 1 + (quantidade de menores) e dá o mesmo posto a empates, como o Excel. A conta é feita com inteiros, `(menores * 1000) / (n − 1)`, para o truncamento em 3 casas não sofrer erro de ponto flutuante. A função `percentrank_inc()` em R faz a mesma conta de forma independente. Os 193.118 percentis do banco foram comparados com ela, sem nenhuma diferença.

## 6. Senha geral e segurança

1. Rode `Rscript scripts/gerar_hash_senha.R` e digite a senha (pelo menos 10 caracteres).
2. Copie a linha gerada para um arquivo `.Renviron` na raiz do projeto (há um modelo em `.Renviron.exemplo`):
   ```
   APOTHEOSIS_SENHA_HASH='$7$C6..../....'
   ```
3. Reinicie a aplicação. Para **trocar a senha** (rotação), repita os passos 1 e 2.

O que foi implementado:

- A senha nunca fica no código nem em texto puro, só o hash (scrypt, via `sodium`, da mesma família de Argon2id/bcrypt). O `.Renviron` está no `.gitignore`.
- São aceitos só os domínios exatos `@unicamp.br`, `@dac.unicamp.br` e `@g.unicamp.br`.
- Após 5 senhas erradas seguidas, o e-mail fica bloqueado por 15 minutos.
- A sessão é encerrada após 30 minutos sem uso, e os dados do docente são apagados da memória.
- O XML enviado é apagado do servidor logo após a leitura. CPF, RG, passaporte, endereço e outros dados pessoais do XML nem são lidos.
- Os artigos do docente ficam em tabelas **temporárias** do SQLite, que somem quando a sessão termina. O banco é aberto em modo somente leitura pela aplicação.
- Nada sobre licenças, saúde ou dependentes é gravado em disco. A persistência de resultados está **desligada**; se ligada (`APOTHEOSIS_PERSISTIR=1`), grava só código, e-mail, datas e pontuação.

**Limitação importante:** conferir o domínio não prova que a pessoa é dona do e-mail, e uma senha compartilhada pode circular. É uma barreira administrativa, não uma autenticação individual. Para uso real seria necessário login institucional (SSO) ou confirmação por e-mail.

## 7. Metodologia e decisões

Todas as regras estão em `R/configuracao.R`, como parâmetros. Mudar uma interpretação é mudar uma linha, e os testes mostram o efeito.

### 7.1. Regras aprovadas pelo professor (seguidas como estão)

- $P = \sum_{i=1}^{4} p_i\, I(p_i \ge 0{,}25)$, mínimo 1,25, até 4 artigos.
- $p_i$ é o **maior** percentil do periódico entre todas as áreas e todos os anos de 2022 a 2025, **qualquer que seja o ano do artigo**.
- Percentil = PERCENTRANK.INC por ano × área, só com `journal` e SJR preenchido. Ausente não vira zero e não é imputado.
- Período: $T = 4 + 2n + D_m + 2k$, contado para trás a partir da data em que o docente inicia a solicitação. Parentalidade +2 anos por ocorrência e PcD/cuidados +2 anos por pessoa, **sem teto**. Licença médica pela duração efetiva, sem arredondar, com sobreposições contadas uma vez.
- Identificação: ISSN primeiro, depois título padronizado, depois revisão manual.
- Desempate entre periódicos: maior percentil máximo, depois menor desvio-padrão, depois maior média dos percentis anuais, nos anos em comum.

O `Case.pdf` original fala em +50% com teto de 6 anos (parentalidade) e de 5 anos (PcD). O relatório segue as regras aprovadas acima.

### 7.2. Decisões tomadas na Etapa 1 (pendências resolvidas pela recomendação)

| # | Decisão | Parâmetro | Valor |
|---|---|---|---|
| 1 | O percentil é **truncado em 3 casas**, como o `PERCENTRANK.INC` com a significância padrão do Excel (0,6667 → 0,666) | `casas_decimais_percentil` | `3` (use `NA` para não truncar) |
| A | Periódicos que estão no arquivo de uma área, mas não na coluna `Areas` (761 linhas), **contam** naquela área | `manter_area_fora_da_coluna_areas` | `TRUE` |
| 2 | Anos de fronteira: entra todo artigo cujo **ano intersecta a janela**, nas duas pontas. Artigo posterior ao ano da solicitação fica fora | `incluir_anos_de_fronteira` | `TRUE` |
| 3/4 | Só `PATERNIDADE` é reconhecido automaticamente (único valor confirmado). Outro tipo, ou licença sem datas, vai para o formulário, e o docente classifica e completa | `tipos_licenca_parentalidade`, `tipos_licenca_medica` | `"PATERNIDADE"`, vazio |
| B | Só contam parentalidades e licenças médicas **dentro da janela** (da licença médica, só a parte dentro). A janela é recalculada até estabilizar | `contar_ocorrencias_somente_na_janela` | `TRUE` |
| — | O mesmo nascimento/adoção registrado duas vezes conta **uma** ocorrência | (fixo) | |
| 5 | Vários candidatos por título: o docente escolhe (título, ISSN, editora) ou "nenhum destes" | (fluxo) | |
| — | ISSN informado mas não encontrado, com título de outro periódico: o docente **confirma** (não é aceito sozinho) | (fluxo) | |
| 6/7 | Empate sem solução (ou menos de 2 anos em comum): é registrado como pendência e o docente decide. **Não muda a pontuação**, porque os empatados têm o mesmo $p_i$ | (fluxo) | |
| — | Duplicata por DOI ou por título + ano + periódico: fica fora da seleção automática. Título igual com ano/periódico diferente: só aviso | (fluxo) | |
| 11 | Banco SJR estático; para atualizar, trocar os CSVs e rodar `construir_banco.R` | | |
| 14–16 | Sem persistência de dados do docente; XML apagado após a leitura | `persistir_resultados` | `FALSE` |

## 8. Hospedagem (pendência 18)

O projeto não depende de caminhos absolutos. O caminho do banco pode ser trocado pela variável `APOTHEOSIS_BANCO`.

| Opção | Roda `app.qmd`? | Observações |
|---|---|---|
| **Posit Connect Cloud** (recomendado) | sim | publica direto do GitHub; definir `APOTHEOSIS_SENHA_HASH` nas variáveis secretas; HTTPS incluso |
| shinyapps.io | não (usar `app.R`) | o plano gratuito não tem Quarto, então o **PDF não funciona** lá sem ajuste; disco não persistente (sem problema, pois nada é gravado) |
| Servidor próprio (Shiny Server/Docker) | sim | instalar R, pacotes e Quarto; colocar atrás de HTTPS (por exemplo, Caddy ou Nginx) |

Como a aplicação só lê o banco e não grava dados do docente, a falta de disco persistente dos planos gratuitos não é problema. Isso muda se a persistência de resultados for ligada.

## 9. Exemplo de uso

Com o XML de exemplo (`data/exemplos/lattes_exemplo.xml`) e solicitação em 28/11/2026:

- Duas licenças-paternidade no Lattes (2023 e 2026) dão +4 anos. A janela vai de 28/11/2018 a 28/11/2026, com artigos de 2018 a 2026.
- 13 dos 17 artigos são identificados por ISSN. Os 3 da Revista Brasileira de Finanças não estão no Scimago, e 3 artigos são anteriores a 2018.
- Seleção automática: P = 0,998 + 0,941 + 0,941 + 0,897 = 3,777, que atinge o critério.

As capturas de tela e o PDF gerado estão em `docs/`.

## 10. Pendências que continuam abertas

1. **Validar os percentis contra uma planilha do professor.** A fórmula reproduz os exemplos da documentação do Excel, mas ainda não foi comparada com valores calculados por ele.
2. **Valores possíveis de `TIPO-LICENCA`.** É preciso o XSD oficial do Lattes (CNPq) ou mais XMLs para mapear maternidade, adoção e licença médica automaticamente. Até lá, o docente classifica no formulário.
3. **Confirmar com o professor a decisão B** (só ocorrências dentro da janela) e o truncamento em 3 casas.
4. **Hospedagem definitiva** e publicação no GitHub.
5. **Tema visual**: a proposta (marfim, dourado, Cinzel/Inter, modo escuro) está implementada, mas aguarda aprovação.
6. Em servidores com vários processos, o limite de tentativas de login é contado por processo. Para esta versão, com um processo, isso basta.
