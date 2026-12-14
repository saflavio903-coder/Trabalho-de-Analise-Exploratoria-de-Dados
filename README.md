# Trabalho Prático de Análise Exploratória de Dados (AED)

Relatório de Análise Exploratória de Dados desenvolvido em **R** e **Quarto** para a disciplina de **Análise Exploratória de Dados** do curso de **Bacharelado em Estatística — Universidade Federal do Amazonas (UFAM)**.

## Sobre o Projeto

O estudo analisa exclusivamente o conjunto de dados **`student-por.csv`** (*Student Performance*, UCI Machine Learning Repository), contendo 649 registros e 33 variáveis sobre o desempenho em Língua Portuguesa de estudantes de duas escolas secundárias portuguesas — Gabriel Pereira (`GP`) e Mousinho da Silveira (`MS`).

Todas as análises têm natureza estritamente **descritiva e exploratória** (sem testes de hipóteses, intervalos de confiança ou interpretações causais), contemplando:

- **Etapa 1:** Conhecimento, classificação e auditoria de qualidade dos dados;
- **Etapa 2:** Análise exploratória univariada da nota final (`G3`);
- **Etapa 3:** Associação entre variáveis qualitativas (`school` × `address`);
- **Etapa 4:** Associação entre variáveis quantitativas (`G1` × `G3`);
- **Etapa 5:** Associação entre variável qualitativa e quantitativa (`school` × `G3`) e decomposição de variância ($R^2$);
- **Etapa 6:** Exploração multivariada (`age`, `absences`, `G1`, `G2`, `G3`), padronização, matriz de correlações, gráficos multivariados e distâncias euclidianas;
- **Etapa 7:** Síntese integrada das conclusões e limitações da análise;
- **Etapas 8 e 9:** Reprodutibilidade integral e publicação Web via GitHub Pages;
- **Declaração de uso de Inteligência Artificial.**

## Estrutura do Repositório

```text
.
├── scripts_analise.R  # Script R autocontido com todos os cálculos, tabelas e gráficos
├── index.qmd          # Arquivo-fonte Quarto descritivo (carrega scripts_analise.R sem exibir código)
├── index.html         # Relatório final renderizado (autocontido) para GitHub Pages
├── student-por.csv    # Conjunto de dados original (UCI Machine Learning Repository)
├── styles.css         # Folha de estilos editorial para a apresentação HTML
├── .gitignore         # Arquivos temporários ignorados pelo Git
└── README.md          # Documentação do repositório
```

## Como Reproduzir Localmente

1. Instale o **R** ($\ge 4.2$) e o **Quarto** (ou utilize o Quarto integrado ao RStudio).
2. Instale os pacotes R necessários (caso ainda não estejam instalados):

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "scales", "knitr", "rmarkdown"))
```

3. Para executar e validar o script analítico de ponta a ponta em sessão limpa do R:

```bash
Rscript --vanilla scripts_analise.R
```

4. Para recompilar o relatório descritivo em HTML:

```bash
quarto render index.qmd
```

O comando gerará o arquivo `index.html` reproduzindo integralmente todas as tabelas, medidas estatísticas e figuras apresentadas.

## Publicação via GitHub Pages

O arquivo `index.html` na raiz do repositório está configurado com `embed-resources: true`, permitindo publicação direta pelo GitHub Pages:

1. Acesse **Settings → Pages** no repositório público do GitHub.
2. Em **Build and deployment**, selecione **Source: Deploy from a branch**.
3. Escolha a branch `main` e a pasta `/ (root)`, e salve.
4. Após alguns instantes, o relatório estará acessível publicamente em `https://<seu-usuario>.github.io/<nome-do-repositorio>/`.

## Fonte dos Dados

Cortez, P., & Silva, A. (2008). *Student Performance* [Dataset]. UCI Machine Learning Repository. Disponível em: <https://archive.ics.uci.edu/dataset/320/student+performance>.
