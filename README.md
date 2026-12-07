# Onde o salário de dados rende mais?

Trabalho final de **Otimização Aplicada à Ciência de Dados** (CEUB, 2026.2, Prof. Weslley Rodrigues).

**Pergunta de decisão:** como distribuir **20 contratações** de profissionais de dados entre as UFs para
**maximizar o total de cestas básicas** que os salários da equipe compram, respeitando um **orçamento mensal**,
um **piso salarial de R$ 6.763,92**, no máximo **10% dos profissionais de cada UF** e **pelo menos 3 UFs**?

| Base | Papel no modelo | Como é coletada |
|---|---|---|
| State of Data Brazil 2021–2025 (Data Hackers + Bain) | salário típico por UF (custo) e nº de respondentes (capacidade) | `01_coleta_state_of_data.R` (arquivos oficiais + manifesto MD5; API do Kaggle opcional) e `02_consolida_state_of_data_parquet.R` → `state_of_data_2021_2025.parquet` |
| DIEESE – Pesquisa Nacional da Cesta Básica 2021–2024 | preço da cesta na capital (converte salário em poder de compra) | `03_coleta_dieese.R`: *web scraping* da consulta pública `dieese.org.br/cesta/produto` |

## Como executar

1. Abra a pasta do projeto no RStudio (R ≥ 4.1).
2. Abra `scripts/run_all.R` e clique em **Source**.
   - Na 1ª execução os pacotes são instalados automaticamente (internet necessária):
     `ggplot2`, `lpSolve`, `arrow`, `httr2`, `xml2`, `readxl`.
   - A coleta do DIEESE acessa o site; se ele estiver fora do ar, o snapshot salvo em `dados/raw` é usado.
3. Para gerar o PDF do relatório: tenha o Quarto (vem com o RStudio) e um LaTeX
   (`quarto install tinytex`, uma vez). O `run_all.R` renderiza `docs/relatorio.qmd`
   automaticamente se encontrar o Quarto; senão, abra o `.qmd` e clique em **Render**.

Cada script também pode ser executado sozinho, na ordem, pelo botão Source.

## Estrutura

```
├── README.md
├── dados/
│   ├── raw/                      # entradas: State_of_data_2021..2025.csv, coleta DIEESE (HTML + CSV),
│   │                             # manifesto MD5, metadados da coleta, .xls da aula (só para conferência)
│   └── processed/                # todas as saídas: parquet, CSVs e gráficos PNG
├── scripts/
│   ├── 00_setup.R                # localização do projeto, pacotes, funções e modelo (exato e heurístico)
│   ├── 01_coleta_state_of_data.R
│   ├── 02_consolida_state_of_data_parquet.R
│   ├── 03_coleta_dieese.R
│   ├── 04_etl_integracao_analises.R
│   ├── 05_otimizacao_exata.R
│   ├── 06_heuristica_comparacao_sensibilidade.R
│   └── run_all.R                 # executa 01 → 06 e renderiza o relatório
└── docs/
    ├── relatorio.qmd             # fonte do relatório
    └── relatorio.pdf
```

## Modelo

- Variáveis: `x_i` inteiro ≥ 0 (contratados na UF *i*), `y_i` binário (UF participa).
- Objetivo: `max Σ b_i x_i`, com `b_i = max(salário típico_i, piso) / cesta_i`.
- Restrições: `Σ x_i = 20`; `Σ c_i x_i ≤ B`; `x_i ≤ floor(0,10·respondentes_i)·y_i`; `y_i ≤ x_i`; `Σ y_i ≥ 3`.
- Orçamento-base (hipótese): `B = 20 × média dos c_i ponderada pelos respondentes`.
- Métodos: **exato** (MILP, `lpSolve`, branch-and-bound) e **heurístico** (guloso por cestas/profissional
  com teste de completabilidade + busca local por transferências de 1 vaga).
- Sensibilidade: orçamento (−10%/base/+10% e varredura 70%–120%), mínimo de UFs (3–8), limite por UF (5%–20%).

## Principais saídas (`dados/processed`)

| Arquivo | Conteúdo |
|---|---|
| `state_of_data_2021_2025.parquet` | 5 edições harmonizadas, 1 linha por respondente |
| `base_integrada_sod_dieese.csv`, `validacao_join.csv` | integração UF + ano e sua validação |
| `validacao_dieese_web_vs_xls_aula.csv` | diferenças entre a coleta on-line e a planilha da aula |
| `resultado_otimizacao_contratacoes.csv`, `resumo_otimizacao.csv` | solução ótima do cenário-base |
| `comparacao_metodos_cenarios.csv` | exato × heurístico em 12 cenários (objetivo, gap, tempo, garantia) |
| `sensibilidade_orcamento_otimizacao.csv`, `sensibilidade_orcamento_varredura.csv` | sensibilidade ao orçamento |
| `grafico_*.png` | 10 gráficos usados no relatório e nos slides |

## Integrantes

João Vicente Burin Souza · Marlos Fagundes · Jonatha Fernandes · Isac Freitas · Cauã Vinícius
