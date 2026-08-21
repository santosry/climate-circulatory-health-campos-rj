# Clima, Poluição do Ar e Internações por Doenças Circulatórias em Campos dos Goytacazes, RJ

> **Climate, Air Pollution and Circulatory Hospitalizations in Campos dos Goytacazes, RJ (2017–2024)**

Pipeline epidemiológico reprodutível para a análise das associações entre indicadores climáticos, poluição do ar por MP2,5 e internações/óbitos por doenças do aparelho circulatório em Campos dos Goytacazes, Rio de Janeiro, Brasil, no período de 2017 a 2024.

---

## Sumário

- [Contexto e Justificativa](#contexto-e-justificativa)
- [Desenho do Estudo](#desenho-do-estudo)
- [Fontes de Dados](#fontes-de-dados)
- [População e Período do Estudo](#população-e-período-do-estudo)
- [Variáveis](#variáveis)
- [Análise Estatística](#análise-estatística)
- [Estrutura do Repositório](#estrutura-do-repositório)
- [Instalação e Dependências](#instalação-e-dependências)
- [Fluxo do Pipeline](#fluxo-do-pipeline)
- [Saídas Geradas](#saídas-geradas)
- [Reproducibilidade e Auditoria](#reprodutibilidade-e-auditoria)
- [Autores](#autores)
- [Citação](#citação)
- [Declaração de Uso de Inteligência Artificial Generativa (IAG)](#declaração-de-uso-de-inteligência-artificial-generativa-iag)
- [Licença](#licença)

---

## Contexto e Justificativa

As doenças do aparelho circulatório continuam sendo a principal causa de internação e óbito no Brasil. Fatores ambientais — particularmente extremos de temperatura, umidade, poluição do ar (MP2,5) e ondas de calor — são cada vez mais reconhecidos como importantes moduladores da morbimortalidade cardiovascular. Entretanto, evidências em nível local conectando essas exposições aos desfechos de saúde ainda são escassas para municípios brasileiros de médio porte.

Este estudo concentra-se em **Campos dos Goytacazes**, o maior município do interior do estado do Rio de Janeiro (população ≈ 483.540; Censo IBGE 2022), localizado em uma região de clima tropical com marcada variação sazonal de temperatura e umidade, episódios periódicos de seca e exposição a MP2,5 proveniente de queimadas agrícolas, emissões veiculares e atividade industrial.

Investigamos se variáveis climáticas mensais (temperaturas máxima e mínima, amplitude térmica, umidade) e as concentrações de MP2,5 estão associadas às taxas de internação por doenças circulatórias e à mortalidade intra-hospitalar ao longo de 8 anos (2017–2024), controlando para sazonalidade, tendência temporal de longo prazo e o período da pandemia de COVID-19.

---

## Desenho do Estudo

- **Tipo**: Estudo ecológico de série temporal com resolução mensal.
- **Unidade de análise**: Mês (96 meses, de janeiro de 2017 a dezembro de 2024).
- **Desfechos**:
  1. Taxa mensal de internação por doenças circulatórias por 10.000 habitantes.
  2. Taxa mensal de mortalidade intra-hospitalar por doenças circulatórias por 10.000 habitantes.
  3. Taxa de letalidade hospitalar (%).
- **Exposições**: Temperatura (máx./mín./amplitude), umidade (máx./mín./média), concentração de MP2,5 e indicadores de clima extremo (ondas de calor, noites tropicais, dias de estresse combinado calor-umidade).
- **Covariáveis**: Variáveis indicadoras sazonais (mês), tendência temporal de longo prazo, indicador do período da pandemia de COVID-19 (março de 2020–dezembro de 2021).
- **Estrutura de defasagem**: Exposições modeladas nos lags 0–6 meses (temperatura, MP2,5) e 0–3 meses (umidade), com os lags ótimos selecionados por triagem de correlação de Kendall.

---

## Fontes de Dados

| Fonte | Descrição | Método de acesso | Resolução |
|---|---|---|---|
| **DATASUS — SIH-RD** | Autorizações de Internação Hospitalar por doenças circulatórias (CID-10, capítulo I) em Campos dos Goytacazes (código do município 330100), Rio de Janeiro. | Pacote R `microdatasus` (FTP remoto) | Registros individuais, agregados mensalmente |
| **INMET — Estação A607** | Medições meteorológicas diárias da estação automática A607 (Campos dos Goytacazes): temperaturas máxima/mínima (°C) e umidade relativa máxima/mínima (%). | Pacote R `BrazilMet` (API INMET) | Diário, agregado mensalmente |
| **MP2,5 / VIGIAR** | Estimativas mensais da concentração média de MP2,5 (μg/m³) embutidas no pipeline, provenientes de estimativas derivadas de satélite (programa VIGIAR / modelagem atmosférica). | Codificadas em `04_data_cleaning.R` | Mensal |
| **Denominadores populacionais** | Totais populacionais fixos por sexo, raça/cor e faixa etária do Censo IBGE 2022 para Campos dos Goytacazes. | Definidos em `scripts/_population.R` | Transversal (fixo) |

---

## População e Período do Estudo

- **Período do estudo**: 1º de janeiro de 2017 — 31 de dezembro de 2024 (96 meses).
- **Município**: Campos dos Goytacazes, RJ, Brasil (código IBGE: 3301009).
- **População total**: 483.540 habitantes.
- **População por sexo**: Masculino = 230.456 (47,7%); Feminino = 253.084 (52,3%).
- **População por raça/cor**: Branca = 203.487; Parda = 193.892; Preta = 85.408; Amarela = 360; Indígena = 363.
- **População por faixa etária**: 0–14 anos = 95.107; 15–59 anos = 305.867; 60+ anos = 82.566.

---

## Variáveis

### Variáveis de desfecho

| Variável | Descrição | Unidade |
|---|---|---|
| `admissions` | Contagem mensal de internações por doenças circulatórias | Contagem |
| `deaths` | Contagem mensal de óbitos intra-hospitalares entre as internações | Contagem |
| `rate_admission_10000` | Taxa de internação hospitalar | Por 10.000 habitantes |
| `rate_mortality_hosp_10000` | Taxa de mortalidade intra-hospitalar | Por 10.000 habitantes |
| `case_fatality_hospitalar_percentual` | Taxa de letalidade hospitalar | % |

### Variáveis de exposição climática (agregados mensais)

| Variável | Descrição | Unidade | Lags |
|---|---|---|---|
| `temp_max_mean` | Média mensal das temperaturas máximas diárias | °C | 0–6 |
| `temp_min_mean` | Média mensal das temperaturas mínimas diárias | °C | 0–6 |
| `temp_amplitude_mean` | Média mensal da amplitude térmica diária (Tmáx − Tmín) | °C | 0–6 |
| `humidity_mean` | Média mensal da umidade média diária | % | 0–3 |
| `umid_max_mean` | Média mensal da umidade relativa máxima diária | % | — |
| `umid_min_mean` | Média mensal da umidade relativa mínima diária | % | 0–3 |

### Variável de poluição do ar

| Variável | Descrição | Unidade | Lags |
|---|---|---|---|
| `mp25` | Concentração média mensal de MP2,5 | μg/m³ | 0–6 |

### Indicadores de clima extremo

| Variável | Descrição | Definição |
|---|---|---|
| `heatwave_days` | Dias em onda de calor por mês | ≥3 dias consecutivos com Tmáx ≥ percentil 90 da linha de base 2017–2019 |
| `heatwave_eventos` | Número de eventos de onda de calor distintos por mês | Contagem de inícios de onda de calor |
| `tropical_nights` | Noites tropicais por mês | Dias com Tmín ≥ 25°C |
| `days_estresse_withbinado` | Dias de estresse combinado por mês | Dias com calor extremo E baixa umidade |
| `days_humidity_baixa` | Dias de baixa umidade por mês | Dias com URmín ≤ percentil 10 da linha de base 2017–2019 |

### Covariáveis

| Variável | Descrição |
|---|---|
| `mes_fator` | Fator mês do ano (controle sazonal, 12 níveis) |
| `ano` | Ano civil (contínuo) |
| `tendencia` | Tendência temporal (meses desde janeiro de 2017 / 30) |
| `periodo_covid` | Indicador do período da pandemia de COVID-19 (1 = março 2020–dezembro 2021, 0 = caso contrário) |

---

## Análise Estatística

### 1. Controle de qualidade dos dados

- **DATASUS**: Downloads mensais com lógica de 5 tentativas de nova execução; reutilização de cache em execuções repetidas; filtragem para o município 330100 e CID-10 capítulo I (circulatório). O tempo de permanência é calculado a partir das datas de internação e alta.
- **INMET**: Dados diários validados contra limites físicos (Tmáx: 5–45°C; Tmín: 0–40°C; UR: 0–100%). Inversões físicas sinalizadas (Tmín > Tmáx, URmín > URmáx). Valores ausentes imputados por interpolação linear para lacunas ≤3 dias. Médias mensais calculadas somente quando há ≥15 dias válidos disponíveis.
- **MP2,5**: Validado contra a faixa física (0–500 μg/m³); classificado pelas categorias de qualidade do ar da OMS (Boa ≤15; Moderada ≤25; Ruim ≤50; Muito Ruim >50).
- **Dados de idade**: Convertidos a partir da codificação DATASUS `COD_IDADE`/`IDADE`; valores <0 ou >110 anos excluídos como epidemiologicamente implausíveis.

### 2. Análise exploratória

- **Resumos estratificados**: Taxas de internação e óbito estratificadas por sexo, raça/cor, faixa etária e ano.
- **Testes qui-quadrado**: Associação entre mortalidade intra-hospitalar e sexo, raça/cor e faixa etária (com simulação de Monte Carlo quando contagens esperadas <5).
- **Resíduos padronizados**: Para a identificação de categorias com desvios significativos da mortalidade esperada.
- **Distribuição do tempo de permanência**: Histograma com sobreposição de média/mediana, truncado no percentil 99 para visualização.

### 3. Análise de séries temporais

- **Correlação de Kendall (τ)**: Correlação não paramétrica entre cada desfecho (taxa de internação, taxa de mortalidade) e cada variável climática/MP2,5 em cada lag (0–6 ou 0–3 meses).
- **Correção para comparações múltiplas**: Valores-p ajustados por Bonferroni e Benjamini-Hochberg (FDR) em todas as combinações testadas de clima-desfecho-lag.
- **Teste de tendência de Mann-Kendall**: Para a detecção de tendências monotônicas nas taxas de letalidade.
- **Teste de Kruskal-Wallis**: Comparação das taxas de letalidade entre os períodos com e sem COVID-19.

### 4. Modelagem multivariada

- **Modelos lineares (LM)**:
  - `rate_admission_10000 ~ temp_max_mean + umid_min_mean + mp25 + tendencia + periodo_covid + ano + mes_fator`
  - `rate_mortality_hosp_10000 ~ temp_max_mean + umid_min_mean + mp25 + tendencia + periodo_covid + ano + mes_fator`
- **Modelos aditivos generalizados (GAM)**: As mesmas especificações com termos suavizados (`s()`) para temperatura, umidade, MP2,5 e tendência, permitindo relações exposição-resposta não lineares. Ajustados por máxima verossimilhança restrita (REML).
- **Diagnóstico dos modelos**:
  - Teste de Durbin-Watson para autocorrelação dos resíduos
  - Gráficos de resíduos de Pearson vs. valores ajustados
  - Gráficos Q-Q dos resíduos
  - Gráficos de séries observadas vs. ajustadas
  - Avaliação de superdispersão

---

## Estrutura do Repositório

```text
.
├── README.md                  ← Este arquivo
├── LICENSE                    ← MIT
├── CITATION.cff               ← Metadados de citação (CFF 1.2.0)
├── .gitignore
├── run_pipeline.R             ← Orquestrador principal: executa todos os scripts em ordem
├── circulatory.R              ← Ponto de entrada legado (delega para run_pipeline.R)
├── scripts/
│   ├── _helpers.R             ← Utilitários compartilhados: logging, I/O, checkpoint, cache, retry, cálculo de taxas
│   ├── _population.R          ← Denominadores populacionais fixos para o cálculo de taxas
│   ├── 01_setup.R             ← Carregamento de pacotes, criação de diretórios, logging de auditoria, configuração
│   ├── 02_download_datasus.R  ← Download SIH-RD, filtragem, tempo de permanência, agregação mensal
│   ├── 03_download_inmet.R    ← Download INMET A607, limites físicos, detecção de inversões, imputação de lacunas
│   ├── 04_data_cleaning.R     ← Agregação mensal do clima, integração de MP2,5, métricas extremas, criação de lags
│   ├── 05_exploratory_analysis.R ← Resumos estratificados, testes qui-quadrado, AED em nível individual
│   ├── 06_time_series_analysis.R ← Correlações de Kendall, triagem de lags, tendências de Mann-Kendall
│   ├── 07_modeling.R          ← Ajuste de LM e GAM, diagnóstico, Durbin-Watson, análise de resíduos
│   ├── 08_visualization.R     ← Figuras com qualidade de publicação
│   ├── 09_reporting.R         ← Validação de saídas, checagem de integridade de CSV, relatório de reprodutibilidade
│   └── 10_supplementary_figures.R ← Figuras de suporte alinhadas ao resumo
├── data_raw/                  ← Dados brutos do INMET (inmet_a607_2017_2024_raw.rds)
├── data_interim/              ← Artefatos intermediários: clima limpo, internações, MP2,5, correlações
├── data_processed/            ← Conjunto final integrado com lags (CSV + RDS)
├── docs/                      ← Documentação: inventário de saídas, instruções de release no GitHub
├── audit/                     ← Logs, checkpoints e cache — gerados pela execução do pipeline
└── results/                   ← Figuras, tabelas, modelos e relatórios — gerados pela execução do pipeline
```

Os diretórios `audit/` e `results/` contêm os artefatos gerados por uma execução completa do pipeline e estão incluídos neste repositório. Para recriá-los localmente, execute o pipeline completo:

```r
source("run_pipeline.R")
```

Após a execução, `results/` conterá as figuras, tabelas, saídas dos modelos e relatórios, e `audit/` conterá os logs, checkpoints, caches e arquivos de validação.

---

## Instalação e Dependências

### Requisitos do sistema

- **R** ≥ 4.3
- **Sistema operacional**: Windows, macOS ou Linux
- **Conexão com a internet**: Necessária para baixar os dados do DATASUS e do INMET (armazenados em cache após a primeira execução)

### Dependências de pacotes R

| Pacote | Versão (mín.) | Finalidade | Repositório |
|---|---|---|---|
| `microdatasus` | — | Download dos registros de internação SIH-RD do DATASUS | GitHub: rfsaldanha/microdatasus |
| `BrazilMet` | — | Download dos dados da estação automática do INMET | CRAN |
| `dplyr` | ≥ 1.1.0 | Manipulação e transformação de dados | CRAN |
| `lubridate` | ≥ 1.9.0 | Análise e aritmética de datas | CRAN |
| `tidyr` | ≥ 1.3.0 | Reorganização de dados (pivot) | CRAN |
| `ggplot2` | ≥ 3.5.0 | Visualização e gráficos | CRAN |
| `MASS` | ≥ 7.3 | Funções estatísticas (binomial negativa etc.) | CRAN (base) |
| `mgcv` | ≥ 1.9 | Modelos aditivos generalizados (GAM) com suavização | CRAN (base) |
| `readr` | ≥ 2.1.0 | Leitura e escrita rápida de CSV | CRAN |
| `viridis` | ≥ 0.6.0 | Escalas de cores acessíveis a daltônicos | CRAN |
| `zoo` | ≥ 1.8 | Infraestrutura de séries temporais, interpolação de NA (`na.approx`) | CRAN |
| `Kendall` | ≥ 2.2 | Teste de tendência de Mann-Kendall e correlação de Kendall | CRAN |
| `lmtest` | ≥ 0.9 | Teste de Durbin-Watson para autocorrelação de resíduos | CRAN |
| `ggrepel` | ≥ 0.9.0 | Rótulos de texto sem sobreposição no ggplot2 | CRAN |

### Instalação rápida

```r
install.packages(c(
  "microdatasus", "BrazilMet", "dplyr", "lubridate", "tidyr", "ggplot2",
  "MASS", "mgcv", "readr", "viridis", "zoo", "Kendall", "lmtest", "ggrepel"
))
```

> **Observação**: o pacote `microdatasus` pode exigir instalação a partir do GitHub via `remotes::install_github("rfsaldanha/microdatasus")`.

### Executar o pipeline

```bash
git clone https://github.com/santosry/climate-cardiovascular-gam-campos-rj.git
cd climate-cardiovascular-gam-campos-rj
Rscript -e 'source("run_pipeline.R")'
```

Ou, a partir de uma sessão R interativa:

```r
setwd("climate-cardiovascular-gam-campos-rj")
source("run_pipeline.R")
```

---

## Fluxo do Pipeline

O `run_pipeline.R` executa o fluxo de trabalho completo em uma ordem fixa. Cada script também pode ser executado de forma independente depois que seus artefatos de entrada (arquivos `.rds` em `data_interim/` e `data_processed/`) tiverem sido gerados.

| Etapa | Script | Descrição | Principais saídas |
|---|---|---|---|
| **1** | `01_setup.R` | Carrega pacotes, cria diretórios, configura o logging de auditoria, a semente aleatória (42), o tempo limite (7200s) e os parâmetros de retry (5 tentativas, 15s de espera). Carrega `_helpers.R` e `_population.R`. | Estrutura de diretórios, `audit/logs/log_execucao.txt` |
| **2** | `02_download_datasus.R` | Baixa os dados do SIH-RD mês a mês para o município 330100 e filtra para o CID-10 capítulo I (circulatório). Valida o tempo de permanência a partir de DT_INTER/DT_SAIDA. Agrega em contagens mensais de internação/óbito. | `data_interim/sih_raw.rds`, `data_interim/admissions_monthly.rds` |
| **3** | `03_download_inmet.R` | Baixa os dados diários da estação A607 do INMET mês a mês. Aplica filtros de limites físicos, detecta inversões (Tmín > Tmáx, URmín > URmáx) e imputa lacunas ≤3 dias por interpolação linear. | `data_raw/inmet_a607_2017_2024_raw.rds`, `data_interim/weather_data_daily_limpo.rds` |
| **4** | `04_data_cleaning.R` | Agrega o clima diário em médias mensais (mínimo de 15 dias válidos). Calcula métricas extremas (ondas de calor, noites tropicais, estresse combinado). Integra MP2,5 com a classificação de qualidade da OMS. Cria variáveis defasadas (0–6 para temperatura/MP2,5; 0–3 para umidade). Funde tudo no conjunto analítico final. | `data_processed/base_integrada_with_lags.csv`, `data_processed/base_integrada_with_lags.rds` |
| **5** | `05_exploratory_analysis.R` | Sanitização de idade (<0 e >110 excluídos). Resumos estratificados por sexo, raça/cor, faixa etária e ano. Testes qui-quadrado para associação com mortalidade. Análise da distribuição do tempo de permanência. | `results/tables/summary_por_*.csv`, `results/figures/exploratorio/` |
| **6** | `06_time_series_analysis.R` | Correlações de Kendall entre desfechos e clima/MP2,5 em todos os lags. Triagem e seleção de lags. Teste de Mann-Kendall sobre a letalidade. Teste de Kruskal-Wallis para comparação entre períodos COVID. Correção para comparações múltiplas (Bonferroni + FDR). | `data_interim/correlations_kendall_lags.rds`, `data_interim/correlations_extremos.rds` |
| **7** | `07_modeling.R` | Ajusta modelos lineares (LM) e aditivos generalizados (GAM) para ambos os desfechos. Gera diagnósticos: Durbin-Watson, gráficos de resíduos, Q-Q, observado-vs-ajustado e avaliação de superdispersão. Extrai tabelas de coeficientes com IRR. | `results/models/` |
| **8** | `08_visualization.R` | Cria figuras em qualidade de publicação: séries temporais, correlações, ajustes de modelos, diagnósticos de resíduos e visualizações estratificadas. | `results/figures/` |
| **9** | `09_reporting.R` | Valida todas as saídas geradas: verifica a existência de arquivos, a integridade de CSV, a presença de NA e os tamanhos de arquivo. Gera o relatório-resumo de reprodutibilidade. | `results/reports/`, `audit/logs/` |
| **10** | `10_supplementary_figures.R` | Gera figuras de suporte alinhadas ao resumo: dispersão de seca (umidade mínima P10 × mortalidade), forest plot dos IRR (COVID-19) e letalidade por faixa etária. | `results/figures/` |

---

## Saídas Geradas

Quando o pipeline é concluído com sucesso, as seguintes saídas são geradas:

| Diretório | Conteúdo | Contagem |
|---|---|---|
| `data_processed/` | Conjunto analítico final integrado (CSV + RDS) com todas as variáveis e lags | 2 arquivos |
| `results/figures/` | Figuras em qualidade de publicação: séries temporais, correlações, ajustes de modelos, diagnósticos e análises estratificadas | 56 PNGs + 1 CSV |
| `results/tables/` | Tabelas analíticas: resumos, correlações, completude e validação | 60 arquivos |
| `results/models/` | Objetos de modelo, tabelas de coeficientes, diagnósticos e resultados de Durbin-Watson | 26 PNGs + 10 CSVs + 8 TXTs + 1 RDS |
| `audit/logs/` | Logs de execução com carimbo de data/hora, avisos e erros | `log_execucao.txt` |
| `audit/checkpoints/` | Checkpoints de download para execução retomável | 2 CSVs |
| `audit/cache/` | Downloads do DATASUS e do INMET em cache (lotes mensais + combinados) | ~194 arquivos RDS |

---

## Reproducibilidade e Auditoria

### Recursos de reprodutibilidade

- **Semente aleatória fixa**: `set.seed(42)` no início do pipeline.
- **Trilha de auditoria completa**: toda transformação de dados, tentativa de download, imputação e agregação é registrada com data/hora em `audit/logs/log_execucao.txt`.
- **Retomada por checkpoint**: downloads do DATASUS ou do INMET com falha são rastreados em arquivos CSV de checkpoint. A reexecução do pipeline reutiliza os lotes bem-sucedidos em cache e tenta novamente apenas os que falharam.
- **Escrita atômica**: os arquivos RDS intermediários são gravados em arquivos temporários e renomeados atomicamente para evitar corrupção por escritas interrompidas.
- **Integridade do cache**: arquivos de cache corrompidos são detectados e removidos automaticamente, disparando um novo download.

### Lógica de retry

- **Máximo de tentativas por download**: 5
- **Estratégia de espera**: espera incremental (15s × número da tentativa)
- **Tempo limite por download**: 7200 segundos (2 horas)
- **Tratamento de lotes com falha**: lotes com falha são registrados com as mensagens de erro; o pipeline é interrompido após esgotadas todas as tentativas, com uma mensagem listando os lotes pendentes.

---

## Autores

- **Ryan de Paulo Santos** — Instituto Federal Fluminense Campus Campos Guarus (IFF Guarus)
- **Camila Henriques Nunes** — Instituto Federal Fluminense Campus Campos Guarus (IFF Guarus)
- **Enrique Medina-Acosta** — Laboratório de Biotecnologia, Universidade Estadual do Norte Fluminense Darcy Ribeiro (UENF)

---

## Citação

Por favor, cite este repositório usando os metadados em `CITATION.cff`. No GitHub, use o botão **Cite this repository** para exportar o formato de citação preferido (APA, BibTeX etc.).

---

## Declaração de Uso de Inteligência Artificial Generativa (IAG)

> Em conformidade com o **Art. 9º, inciso I, alíneas "c" e "d" da Portaria CNPq nº 2.664, de 6 de março de 2026** — que institui a Política de Integridade na Atividade Científica do CNPq e determina a obrigatoriedade de declarar o uso de ferramentas de Inteligência Artificial Generativa (IAG) em qualquer fase do desenvolvimento da pesquisa, especificando a ferramenta utilizada e a finalidade — os autores declaram:
>
> **Ferramentas de IAG utilizadas:**
>
> 1. **OpenAI Codex**
>    - **Fase da pesquisa:** Desenvolvimento de software (pipeline de análise de dados)
>    - **Finalidade:** Agente de código para estruturação inicial (*scaffolding*), refatoração, depuração (*debugging*) e otimização dos scripts em R que compõem o pipeline reprodutível de análise epidemiológica.
>
> 2. **DeepSeek-v4-pro**
>    - **Fase da pesquisa:** Desenho da análise estatística; desenvolvimento de software; geração de visualizações
>    - **Finalidade:** Agente de código e raciocínio para definição da estratégia de modelagem estatística, revisão de código, ajuste fino das especificações dos modelos (LM e GAM), e geração de figuras com qualidade de publicação.
>
> **Declaração de responsabilidade:** Em atendimento ao disposto no Art. 9º, I, "d" e "f" da referida Portaria, os autores declaram que:
> - Nenhum conteúdo gerado por IAG foi submetido como se fosse de autoria humana;
> - Todo código, análise e visualização gerados com auxílio de IAG foram integralmente revisados, validados e adaptados pelos autores humanos;
> - Os autores assumem total responsabilidade pelo conteúdo final do estudo, incluindo a correção, reprodutibilidade e integridade científica de todas as análises e produtos apresentados neste repositório, bem como por eventuais imprecisões geradas pelas ferramentas de IAG;
> - Nenhuma ferramenta de IAG foi utilizada para gerar, fabricar ou manipular os dados epidemiológicos originais, interpretações clínicas ou conclusões de saúde pública.

---

## Licença

Este projeto é licenciado sob a **Licença MIT**. Consulte o arquivo [LICENSE](LICENSE) para o texto completo.
