# Climate, Air Pollution and Circulatory Hospitalizations in Campos dos Goytacazes

> **Clima, Poluição do Ar e Internações por Doenças Circulatórias em Campos dos Goytacazes, RJ (2017–2024)**

Reproducible epidemiological pipeline for analyzing associations between climate indicators, PM2.5 air pollution and hospital admissions/deaths due to circulatory system diseases in Campos dos Goytacazes, Rio de Janeiro, Brazil, from 2017 to 2024.

---

## Table of Contents

- [Background & Rationale](#background--rationale)
- [Study Design](#study-design)
- [Data Sources](#data-sources)
- [Population & Study Period](#population--study-period)
- [Variables](#variables)
- [Statistical Analysis](#statistical-analysis)
- [Repository Structure](#repository-structure)
- [Installation & Dependencies](#installation--dependencies)
- [Pipeline Workflow](#pipeline-workflow)
- [Outputs Generated](#outputs-generated)
- [Reproducibility & Audit](#reproducibility--audit)
- [Authors](#authors)
- [Citation](#citation)
- [AI Usage Declaration](#ai-usage-declaration)
- [License](#license)

---

## Background & Rationale

Circulatory system diseases remain the leading cause of hospitalization and death in Brazil. Environmental factors — particularly temperature extremes, humidity, air pollution (PM2.5) and heat waves — are increasingly recognized as significant modulators of cardiovascular morbidity and mortality. However, local-level evidence connecting these exposures to health outcomes remains scarce for medium-sized Brazilian municipalities.

This study focuses on **Campos dos Goytacazes**, the largest municipality in the interior of Rio de Janeiro state (population ≈ 483,540; IBGE 2022 census), located in a region characterized by a tropical climate with marked seasonal temperature and humidity variation, periodic drought episodes, and exposure to PM2.5 from agricultural burning, vehicular emissions, and industrial activity.

We investigate whether monthly climatic variables (maximum and minimum temperature, thermal amplitude, humidity) and PM2.5 concentrations are associated with circulatory disease hospitalization rates and in-hospital mortality over an 8-year period (2017–2024), controlling for seasonality, long-term temporal trends, and the COVID-19 pandemic period.

---

## Study Design

- **Type**: Ecological time-series study with monthly resolution.
- **Unit of analysis**: Month (96 months from January 2017 to December 2024).
- **Outcomes**:
  1. Monthly circulatory disease hospital admission rate per 10,000 inhabitants.
  2. Monthly in-hospital circulatory disease mortality rate per 10,000 inhabitants.
  3. Hospital case-fatality rate (%).
- **Exposures**: Temperature (max/min/amplitude), humidity (max/min/mean), PM2.5 concentration, and extreme weather indicators (heatwaves, tropical nights, combined heat-humidity stress days).
- **Covariates**: Seasonal dummy variables (month), long-term temporal trend, COVID-19 pandemic indicator (March 2020–December 2021).
- **Lag structure**: Exposures modeled at lags 0–6 months (temperature, PM2.5) and lags 0–3 months (humidity), with optimal lags selected via Kendall correlation screening.

---

## Data Sources

| Source | Description | Access Method | Resolution |
|---|---|---|---|
| **DATASUS — SIH-RD** | Hospital Admission Authorizations (Autorizações de Internação Hospitalar) for circulatory diseases (ICD-10 chapter I) in Campos dos Goytacazes (municipality code 330100), Rio de Janeiro state. | `microdatasus` R package (remote FTP) | Individual records, aggregated to monthly |
| **INMET — Station A607** | Daily meteorological measurements from the automatic weather station A607 (Campos dos Goytacazes): maximum/minimum temperature (°C) and maximum/minimum relative humidity (%). | `BrazilMet` R package (INMET API) | Daily, aggregated to monthly |
| **PM2.5 / VIGIAR** | Monthly mean PM2.5 concentration estimates (μg/m³) embedded in the pipeline, sourced from satellite-derived estimates (VIGIAR program / atmospheric modeling). | Hard-coded in `04_data_cleaning.R` | Monthly |
| **Population Denominators** | Fixed population totals by sex, race/color, and age group from the 2022 IBGE Census for Campos dos Goytacazes. | Defined in `scripts/_population.R` | Cross-sectional (fixed) |

---

## Population & Study Period

- **Study period**: January 1, 2017 — December 31, 2024 (96 months).
- **Municipality**: Campos dos Goytacazes, RJ, Brazil (IBGE code: 3301009).
- **Total population**: 483,540 inhabitants.
- **Population by sex**: Male = 230,456 (47.7%); Female = 253,084 (52.3%).
- **Population by race/color**: White = 203,487; Mixed race = 193,892; Black = 85,408; Asian = 360; Indigenous = 363.
- **Population by age group**: 0–14 years = 95,107; 15–59 years = 305,867; 60+ years = 82,566.

---

## Variables

### Outcome Variables

| Variable | Description | Unit |
|---|---|---|
| `admissions` | Monthly count of circulatory disease hospital admissions | Count |
| `deaths` | Monthly count of in-hospital deaths among admissions | Count |
| `rate_admission_10000` | Hospital admission rate | Per 10,000 inhabitants |
| `rate_mortality_hosp_10000` | In-hospital mortality rate | Per 10,000 inhabitants |
| `case_fatality_hospitalar_percentual` | Hospital case-fatality rate | % |

### Climate Exposure Variables (Monthly Aggregates)

| Variable | Description | Unit | Lags |
|---|---|---|---|
| `temp_max_mean` | Monthly mean of daily maximum temperature | °C | 0–6 |
| `temp_min_mean` | Monthly mean of daily minimum temperature | °C | 0–6 |
| `temp_amplitude_mean` | Monthly mean of daily thermal amplitude (Tmax − Tmin) | °C | 0–6 |
| `humidity_mean` | Monthly mean of daily mean humidity | % | 0–3 |
| `umid_max_mean` | Monthly mean of daily maximum relative humidity | % | — |
| `umid_min_mean` | Monthly mean of daily minimum relative humidity | % | 0–3 |

### Air Pollution Variable

| Variable | Description | Unit | Lags |
|---|---|---|---|
| `mp25` | Monthly mean PM2.5 concentration | μg/m³ | 0–6 |

### Extreme Weather Indicators

| Variable | Description | Definition |
|---|---|---|
| `heatwave_days` | Days in heatwave per month | ≥3 consecutive days with Tmax ≥ 90th percentile of 2017–2019 baseline |
| `heatwave_eventos` | Number of distinct heatwave events per month | Count of heatwave onsets |
| `tropical_nights` | Tropical nights per month | Days with Tmin ≥ 25°C |
| `days_estresse_withbinado` | Combined stress days per month | Days with both extreme heat AND low humidity |
| `days_humidity_baixa` | Low humidity days per month | Days with RHmin ≤ 10th percentile of 2017–2019 baseline |

### Covariates

| Variable | Description |
|---|---|
| `mes_fator` | Month-of-year factor (seasonal control, 12 levels) |
| `ano` | Calendar year (continuous) |
| `tendencia` | Temporal trend (months elapsed since January 2017 / 30) |
| `periodo_covid` | COVID-19 pandemic indicator (1 = March 2020–December 2021, 0 = otherwise) |

---

## Statistical Analysis

### 1. Data Quality Control

- **DATASUS**: Monthly downloads with 5-attempt retry logic; cache reuse for repeat runs; filtering to municipality 330100 and ICD-10 chapter I (circulatory). Length-of-stay calculated from admission/discharge dates.
- **INMET**: Daily data validated against physical limits (Tmax: 5–45°C; Tmin: 0–40°C; RH: 0–100%). Physical inversions flagged (Tmin > Tmax, RHmin > RHmax). Missing values imputed via linear interpolation for gaps ≤3 days. Monthly means computed only when ≥15 valid days available.
- **PM2.5**: Validated against physical range (0–500 μg/m³); classified by WHO air quality categories (Good ≤15; Moderate ≤25; Poor ≤50; Very Poor >50).
- **Age data**: Converted from DATASUS `COD_IDADE`/`IDADE` encoding; values <0 or >110 years excluded as epidemiologically implausible.

### 2. Exploratory Analysis

- **Stratified summaries**: Admission and death rates stratified by sex, race/color, age group, and year.
- **Chi-square tests**: Association between in-hospital mortality and sex, race/color, and age group (with Monte Carlo simulation when expected counts <5).
- **Standardized residuals**: For identifying categories with significant deviations from expected mortality.
- **Length-of-stay distribution**: Histogram with mean/median overlay, truncated at 99th percentile for visualization.

### 3. Time-Series Analysis

- **Kendall rank correlation (τ)**: Non-parametric correlation between each outcome (admission rate, mortality rate) and each climate/PM2.5 variable at each lag (0–6 or 0–3 months).
- **Multiple comparison correction**: Bonferroni and Benjamini-Hochberg (FDR) adjusted p-values across all tested climate-outcome-lag combinations.
- **Mann-Kendall trend test**: For detecting monotonic trends in case-fatality rates.
- **Kruskal-Wallis test**: Comparing case-fatality rates between COVID-19 and non-COVID-19 periods.

### 4. Multivariable Modeling

- **Linear Models (LM)**:
  - `rate_admission_10000 ~ temp_max_mean + umid_min_mean + mp25 + tendencia + periodo_covid + ano + mes_fator`
  - `rate_mortality_hosp_10000 ~ temp_max_mean + umid_min_mean + mp25 + tendencia + periodo_covid + ano + mes_fator`
- **Generalized Additive Models (GAM)**: Same specifications with smooth terms (`s()`) for temperature, humidity, PM2.5 and trend, allowing non-linear exposure-response relationships. Fitted via restricted maximum likelihood (REML).
- **Model diagnostics**:
  - Durbin-Watson test for residual autocorrelation
  - Pearson residuals vs. fitted values plots
  - Q-Q plots of residuals
  - Observed vs. fitted time-series plots
  - Overdispersion assessment

---

## Repository Structure

```text
.
├── README.md                  ← This file
├── LICENSE                    ← Apache 2.0
├── CITATION.cff               ← Citation metadata (CFF 1.2.0)
├── .gitignore
├── run_pipeline.R             ← Master orchestrator: runs all scripts in order
├── circulatory.R              ← Legacy entrypoint (delegates to run_pipeline.R)
├── scripts/
│   ├── _helpers.R             ← Shared utilities: logging, I/O, checkpoint, cache, retry, rate calculation
│   ├── _population.R          ← Fixed population denominators for rate calculations
│   ├── 01_setup.R             ← Package loading, directory creation, audit logging, configuration
│   ├── 02_download_datasus.R  ← SIH-RD download, filtering, length-of-stay, monthly aggregation
│   ├── 03_download_inmet.R    ← INMET A607 download, physical limits, inversion detection, gap imputation
│   ├── 04_data_cleaning.R     ← Monthly climate aggregation, PM2.5 integration, extreme metrics, lag creation
│   ├── 05_exploratory_analysis.R ← Stratified summaries, chi-square tests, individual-level EDA
│   ├── 06_time_series_analysis.R ← Kendall correlations, lag screening, Mann-Kendall trends
│   ├── 07_modeling.R          ← LM & GAM fitting, diagnostics, Durbin-Watson, residual analysis
│   ├── 08_visualization.R     ← Publication-quality figures (91 PNGs)
│   └── 09_reporting.R         ← Output validation, CSV integrity checks, reproducibility report
├── data_raw/                  ← Raw INMET data (inmet_a607_2017_2024_raw.rds)
├── data_interim/              ← Intermediate artifacts: cleaned weather, admissions, PM2.5, correlations
├── data_processed/            ← Final integrated dataset with lags (CSV + RDS)
├── docs/                      ← Documentation: output inventory, GitHub release instructions
├── audit/                     ← [not uploaded] Logs, checkpoints, cache — regenerated locally
└── results/                   ← [not uploaded] Figures, tables, models, reports — regenerated locally
```

The `audit/` and `results/` folders are intentionally not included in the GitHub upload because they contain generated files that may exceed GitHub upload limits. To recreate them locally, run the complete pipeline:

```r
source("run_pipeline.R")
```

After execution, `results/` will contain the figures, tables, model outputs and reports, and `audit/` will contain logs, checkpoints, caches and validation files.

---

## Installation & Dependencies

### System Requirements

- **R** ≥ 4.3
- **Operating System**: Windows, macOS, or Linux
- **Internet connection**: Required for downloading DATASUS and INMET data (cached after first run)

### R Package Dependencies

| Package | Version (min.) | Purpose | Repository |
|---|---|---|---|
| `microdatasus` | — | Download DATASUS SIH-RD hospitalization records | GitHub: rfsaldanha/microdatasus |
| `BrazilMet` | — | Download INMET automatic weather station data | CRAN |
| `dplyr` | ≥ 1.1.0 | Data manipulation and transformation | CRAN |
| `lubridate` | ≥ 1.9.0 | Date parsing and arithmetic | CRAN |
| `tidyr` | ≥ 1.3.0 | Data reshaping (pivot) | CRAN |
| `ggplot2` | ≥ 3.5.0 | Visualization and plotting | CRAN |
| `MASS` | ≥ 7.3 | Statistical functions (negative binomial, etc.) | CRAN (base) |
| `mgcv` | ≥ 1.9 | Generalized Additive Models (GAM) with smoothing | CRAN (base) |
| `readr` | ≥ 2.1.0 | Fast CSV reading and writing | CRAN |
| `viridis` | ≥ 0.6.0 | Colorblind-friendly color scales | CRAN |
| `zoo` | ≥ 1.8 | Time series infrastructure, NA interpolation (`na.approx`) | CRAN |
| `Kendall` | ≥ 2.2 | Mann-Kendall trend test and Kendall correlation | CRAN |
| `lmtest` | ≥ 0.9 | Durbin-Watson test for residual autocorrelation | CRAN |
| `ggrepel` | ≥ 0.9.0 | Non-overlapping text labels in ggplot2 | CRAN |

### Quick Install

```r
install.packages(c(
  "microdatasus", "BrazilMet", "dplyr", "lubridate", "tidyr", "ggplot2",
  "MASS", "mgcv", "readr", "viridis", "zoo", "Kendall", "lmtest", "ggrepel"
))
```

> **Note**: `microdatasus` may require installation from GitHub via `remotes::install_github("rfsaldanha/microdatasus")`.

### Run the Pipeline

```bash
git clone https://github.com/santosry/climate-circulatory-health-campos-rj.git
cd climate-circulatory-health-campos-rj
Rscript -e 'source("run_pipeline.R")'
```

Or from an interactive R session:

```r
setwd("climate-circulatory-health-campos-rj")
source("run_pipeline.R")
```

---

## Pipeline Workflow

`run_pipeline.R` executes the complete workflow in a fixed order. Each script can also be executed independently after its upstream artifacts have been generated. Intermediate handoff files are saved as `.rds` objects in `data_interim/` and `data_processed/`.

| Step | Script | Description | Key Outputs |
|---|---|---|---|
| **1** | `01_setup.R` | Loads packages, creates directories, configures audit logging, random seed (42), timeout settings (7200s), retry parameters (5 attempts, 15s wait). Sources `_helpers.R` and `_population.R`. | Directory structure, `audit/logs/log_execucao.txt` |
| **2** | `02_download_datasus.R` | Downloads SIH-RD data month-by-month for municipality 330100, filters to ICD-10 chapter I (circulatory). Validates length-of-stay from DT_INTER/DT_SAIDA. Aggregates to monthly admission/death counts. | `data_interim/sih_raw.rds`, `data_interim/admissions_monthly.rds` |
| **3** | `03_download_inmet.R` | Downloads INMET station A607 daily data month-by-month. Applies physical limit filtering, detects inversions (Tmin > Tmax, RHmin > RHmax), imputes gaps ≤3 days via linear interpolation. | `data_raw/inmet_a607_2017_2024_raw.rds`, `data_interim/weather_data_daily_limpo.rds` |
| **4** | `04_data_cleaning.R` | Aggregates daily climate to monthly means (min 15 valid days required). Computes extreme metrics (heatwaves, tropical nights, combined stress). Integrates PM2.5 data with WHO quality classification. Creates lagged variables (0–6 for temp/PM2.5, 0–3 for humidity). Merges all into final analytical dataset. | `data_processed/base_integrada_with_lags.csv`, `data_processed/base_integrada_with_lags.rds` |
| **5** | `05_exploratory_analysis.R` | Age data sanitization (<0 and >110 excluded). Stratified summaries by sex, race/color, age group, and year. Chi-square tests for mortality association. Length-of-stay distribution analysis. | `results/tables/summary_por_*.csv`, `results/figures/exploratorio/` |
| **6** | `06_time_series_analysis.R` | Kendall rank correlations between outcomes and climate/PM2.5 at all lags. Lag screening and selection. Mann-Kendall trend test on case-fatality. Kruskal-Wallis test for COVID period comparison. Multiple comparison correction (Bonferroni + FDR). | `data_interim/correlations_kendall_lags.rds`, `data_interim/correlations_extremos.rds` |
| **7** | `07_modeling.R` | Fits Linear Models (LM) and Generalized Additive Models (GAM) for both outcomes. Generates diagnostics: Durbin-Watson, residual plots, Q-Q plots, observed-vs-fitted plots, overdispersion assessment. Extracts coefficient tables with IRR. | `results/models/` |
| **8** | `08_visualization.R` | Creates 91 publication-quality PNG figures: time-series, correlations, model fits, residual diagnostics, and stratified visualizations. | `results/figures/` |
| **9** | `09_reporting.R` | Validates all generated outputs: checks file existence, CSV integrity, NA presence, file sizes. Generates reproducibility summary report. | `results/reports/`, `audit/logs/` |

---

## Outputs Generated

When the pipeline completes successfully, the following outputs are generated locally:

| Directory | Contents | Count |
|---|---|---|
| `data_processed/` | Final integrated analytical dataset (CSV + RDS) with all variables and lags | 2 files |
| `results/figures/` | Publication-quality figures: time series, correlations, model fits, diagnostics, stratified analyses | ~91 PNGs + 2 CSVs |
| `results/tables/` | Analytical tables: summaries, correlations, completeness, validation | ~121 files |
| `results/models/` | Model objects, coefficient tables, diagnostics, Durbin-Watson results | ~76 PNGs + 23 CSVs + 16 TXTs + 2 RDSs |
| `results/reports/` | Reproducibility reports and validation summaries | Multiple TXTs |
| `audit/logs/` | Execution logs with timestamps, warnings, and errors | `log_execucao.txt` |
| `audit/checkpoints/` | Download checkpoints for resumable execution | 2 CSVs |
| `audit/cache/` | Cached DATASUS and INMET downloads (monthly lots + combined) | ~200 RDS files |

---

## Reproducibility & Audit

### Reproducibility Features

- **Fixed random seed**: `set.seed(42)` at pipeline start.
- **Complete audit trail**: Every data transformation, download attempt, imputation, and aggregation is timestamped and logged to `audit/logs/log_execucao.txt`.
- **Checkpoint-based resumption**: Failed DATASUS or INMET downloads are tracked in checkpoint CSV files. Rerunning the pipeline reuses cached successful lots and retries only failed ones.
- **Atomic writes**: Intermediate RDS files are written to temporary files and atomically renamed to prevent corruption from interrupted writes.
- **Cache integrity**: Corrupted cache files are automatically detected and removed, triggering a fresh download.

### Retry Logic

- **Max attempts per download**: 5
- **Backoff strategy**: Incremental wait (15s × attempt number)
- **Timeout per download**: 7200 seconds (2 hours)
- **Failed lot handling**: Failed lots are logged with error messages; pipeline stops after all retries exhausted with a message listing pending lots.

---

## Authors

- **Ryan de Paulo Santos** — Instituto Federal Fluminense Campus Campos Guarus (IFF Guarus)
- **Camila Henriques Nunes** — Instituto Federal Fluminense Campus Campos Guarus (IFF Guarus)
- **Enrique Medina-Acosta** — Laboratório de Biotecnologia, Universidade Estadual do Norte Fluminense Darcy Ribeiro (UENF)

---

## Citation

Please cite this repository using the metadata in `CITATION.cff`. In GitHub, use the **Cite this repository** button to export the preferred citation format (APA, BibTeX, etc.).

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

## License

This project is licensed under the **Apache License 2.0**. See [LICENSE](LICENSE) for the full text.
