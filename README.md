# Modelagem preditiva do sucesso eleitoral: regressão linear e logística nas eleições municipais de MG (2024)

Que perfil de candidatura vence a eleição municipal em Minas Gerais? Análise das eleições municipais de 2024 em Minas Gerais (prefeitos e vereadores) com dados públicos do TSE, escrita como um relatório de consultoria para um partido que planeja a eleição de 2028.

Trabalho final da disciplina **Introdução à Ciência de Dados**, do curso de Ciência de Dados e Estatística do IME/UFU (2026/2), orientado pelo Prof. Dr. Matheus Bartolo Guerrero.

📄 **[Relatório completo (PDF)](relatorio.pdf)**

## Pergunta

Que características de uma candidatura estão associadas à vitória, e é possível usar um modelo para fazer uma triagem inicial das pré-candidaturas?

## Dados

- Candidatos, bens declarados e votação por município das eleições de 2024 em MG ([Portal de Dados Abertos do TSE](https://dadosabertos.tse.jus.br/))
- 2.135 candidatos a prefeito e 51.988 candidatos a vereador, depois da limpeza

## Método

- Preparação e limpeza dos dados em R (tidyverse)
- Regressão linear para a votação e regressão logística para a chance de vitória
- Divisão em treino e teste e validação cruzada para escolher os modelos (rsample, yardstick)
- Escolha do limiar de classificação pelo custo dos erros
- Relatório reproduzível em Quarto

## Principais resultados

- **A reeleição é o fator mais forte nos dois cargos.** Para o candidato a prefeito de referência, a chance de vitória sobe de 36% para 83% quando ele busca a reeleição. Para vereador, sobe de 21% para 71%.
- **Para prefeito, a coligação pesa muito.** Coligações elegeram 46% dos candidatos, e partidos sozinhos, 7%.
- **Candidatas venceram menos, sobretudo para vereador.** Com o mesmo perfil, a chance de vitória cai de 21% para 10%.
- **O patrimônio ajuda pouco.** Um patrimônio 10 vezes maior acrescenta só alguns pontos percentuais à chance de vitória.
- **Como triagem, o modelo funciona para prefeito, mas não para vereador.** No teste, ele apontou 78% das candidaturas vencedoras a prefeito e 41% das de vereador.

São associações observadas em 2024, não efeitos causais. O relatório discute as limitações.

## Como reproduzir

Requisitos: R, RStudio e Quarto (já vem com o RStudio), além de LaTeX para gerar o PDF.

```r
install.packages(c("tidyverse", "broom", "rsample", "yardstick", "performance",
                   "patchwork", "ragg", "knitr", "kableExtra", "tinytex"))
tinytex::install_tinytex()
tinytex::tlmgr_install(c("babel-portuges", "hyphen-portuguese"))
```

1. Abra `checkin4-grupo-03.Rproj` no RStudio.
2. Abra `relatorio.qmd` e clique em **Render**.

A base processada (`dados/processados/bases_modelagem.rds`) já está no repositório, então o relatório roda sem os dados brutos. Para refazer tudo do zero:

```r
source("R/00-baixar-dados.R")     # baixa os arquivos do TSE (~200 MB)
source("R/01-preparar-dados.R")   # gera a base processada
```

Os dados brutos não estão no repositório porque são grandes e contêm dados pessoais dos candidatos.

No primeiro Render, o Quarto baixa alguns pacotes de LaTeX, então é preciso ter internet. Fora do Windows, a fonte Calibri é substituída e o PDF pode ter uma página a mais, mas os resultados são os mesmos.

## Estrutura

```
R/00-baixar-dados.R       download dos dados do TSE
R/01-preparar-dados.R     limpeza e montagem das bases de prefeitos e vereadores
R/02-modelagem.R          treino/teste, validação cruzada, limiar e avaliação
relatorio.qmd             relatório em Quarto
relatorio.pdf             relatório final
dados/processados/        base usada na modelagem
fontes/, marca/           fonte e logotipos da capa
```

## Equipe

- Alexandre Costa Silva
- Aroldo Carrara Barbosa
- Pedro Henrique Silva Xavier
- Sâmara Roberta Lacerda Pacheco
