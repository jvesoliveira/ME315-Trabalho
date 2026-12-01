# ME315-Trabalho

Sistema desenvolvido como trabalho final da disciplina **ME315 – Manipulação de Banco de Dados**, da Unicamp.

O PROMETHEUS é uma site desenvolvido em R e Shiny que auxilia docentes na avaliação da produção científica, utilizando dados do **Scimago Journal Rank (SJR)** e informações dos artigos disponíveis no Currículo Lattes.

O projeto busca automatizar e facilitar a seleção de artigos e apresentar os resultados de maneira simples e organizada.

## Funcionalidades

- Importação de currículos Lattes no formato XML.
- Consulta aos indicadores do Scimago Journal Rank.
- Cálculo de percentis dos periódicos por área e ano.
- Seleção e classificação automática de artigos.
- Consideração de períodos adicionais de avaliação, conforme as regras estabelecidas.
- Geração de relatório em PDF.
- Acesso restrito a usuários com e-mail institucional autorizado.

## Como executar

1. Acesse o repositório e clique em **Code → Download ZIP**.
2. Extraia os arquivos em seu computador.
3. Abra o projeto no RStudio.
4. Execute o arquivo `app.qmd`.
5. Clique em **Run Document** e aguarde o carregamento do site.

Após a inicialização, o sistema estará disponível no navegador.

(OBS: Caso o **Run Document** não execute de primeira, rode o primeiro chunck de `app.qmd` e depois **Run Document**.

## Como utilizar

Para realizar uma avaliação:

1. Acesse o site utilizando um e-mail com domínio unicamp.
2. Informe as credenciais de acesso.
3. Exporte seu Currículo Lattes no formato XML pelo [Portal Lattes](https://lattes.cnpq.br/).
4. Envie o arquivo XML no site.
5. Confira os artigos identificados e as informações dos periódicos.
6. Analise os resultados e gere o relatório em PDF.

## Senha de Acesso para pesquisadores
- RQ2W5CHu33
  
## Base de dados

O projeto utiliza dados do [Scimago Journal Rank (SJR)](https://www.scimagojr.com/), referentes ao período de **2022 a 2025**.

A base contempla:
- 27 áreas de conhecimento.
- 4 anos de referência.
- 108 arquivos CSV.
- Dados de periódicos, ISSNs, indicadores SJR e classificações por percentil.

Os dados são organizados em um banco SQLite, permitindo consultas e análises durante a execução do site.

## Metodologia

A avaliação considera os percentis dos periódicos nas diferentes áreas e anos, seguindo os critérios definidos para o trabalho.

As principais regras metodológicas estão centralizadas em `R/configuracao.R`, facilitando a manutenção e a atualização dos parâmetros.

A identificação dos periódicos prioriza:
1. ISSN;
2. Título padronizado;
3. Conferência manual, quando necessário.

## Estrutura do projeto

```text
project-apotheosis/
│
├── app.qmd                  # Aplicação principal
├── app.R                    # Versão em Shiny
├── project_apotheosis.sqlite # Banco de dados
│
├── R/                       # Módulos e regras do sistema
│
├── data/
│   ├── scimago/             # Dados do Scimago
│   └── exemplos/             # XML de exemplo
│
├── scripts/                 # Scripts auxiliares
├── relatorio/               # Modelo do relatório PDF
├── docs/                    # Documentação e capturas de tela
└── tests/                   # Testes automatizados
```

## Segurança e privacidade

O sistema foi desenvolvido considerando os seguintes cuidados:

- Restrição de acesso a domínios institucionais autorizados.
- Armazenamento de senha por meio de hash.
- Bloqueio temporário após tentativas consecutivas de acesso inválidas.
- Encerramento automático de sessões inativas.
- Exclusão do XML após sua leitura.
- Utilização de tabelas temporárias para os dados dos docentes.
- Persistência dos resultados desativada por padrão.

## Material disponibilizado
| **Links** | **Descrição** |
| :--- | :--- |
| [CASE](https://drive.google.com/file/d/1arIe9ZSdt2snlUX5epi9psrCYzMJlSQe/view) | Orientação do que deve ser feito |
| [Scimago Journal Rank](https://www.scimagojr.com/) | Página onde será extraido o banco de dados |
| [Mapas Mentais](https://opensource.posit.co/resources/cheatsheets/) | Glossário de comandos |

## Regras do trabalho
1) Grupos de, no mínimo 3 e no máximo 5 alunos (posso fazer sozinho? Não)
2) Os grupos podem conter alunos de qualquer turma
3) O que será avaliado no trabalho?
    - É útil? (funciona)
    - É fácil de usar? (qualquer professor do instituto consegue?)
    - É bonito?
    - Roda rápido?
    - É seguro?
    - É melhor do que o dos outros grupos?
4) O case será apresentado e vocês deverão perguntar tudo o que quiserem
    - Não existe pergunta boba (bobo é entregar algo que não foi solicitado)
    - Enquanto mais vocês perguntem/imaginem, melhor
    - A aula de hoje é só o case, aproveitem a chance
5) O que preciso entregar?
    - Código no GitHub
    - Site/App/Shiny
    - Tem que rodar na nuvem
    - Se possível, deve ter senha de segurança para entrar (não sei se é possível)
  
## Prazo de Entrega
03/12/2026

## Desenvolvedores do Projeto
- João Vitor Expedito Silva de Oliveira RA: 294836
- João Victor Lima Moraes RA: 277176
- Lucas Rocha Ribeiro RA: 275314
- Pedro Henrique Silva de Santana RA: 266707
---

Desenvolvido para a disciplina ME315 – Unicamp.
