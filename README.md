# Biological Drug Prescriptions for IBD in the Brazilian Public Health System (SUS), 2008–2022

This repository contains the R analysis code for the study:

> **Temporal and spatial trends in biological drug prescriptions for Inflammatory Bowel Disease (IBD) in the Brazilian Unified Health System (SUS), 2008–2022**

The script performs descriptive, temporal (Prais-Winsten regression), and spatial (Empirical Bayes + LISA) analyses of biologics dispensed via the Specialized Component of Pharmaceutical Assistance (*Componente Especializado da Assistência Farmacêutica*, CEAF/SUS).

---

## Repository structure

```
├── analise_biologicos_dii.R   # Main analysis script
├── README.md
└── results/                   # Created automatically at runtime
    ├── Figure_1.jpeg           # Overall prescription rate + by drug
    ├── Figure_2.tiff           # Choropleth maps by period
    ├── Figure_3.tiff           # LISA cluster maps by period
    ├── Figure_S1–S8.jpeg       # Supplementary figures (age, sex, IBD type, race)
    └── *.xlsx                  # Data tables exported at each analysis step
```

---

## Data source

Data were obtained from the **DATASUS APAC** (*Autorização de Procedimento de Alta Complexidade*) system for IBD (ICD-10: K50 — Crohn's disease; K51 — Ulcerative colitis), accessed via the `datasus` R package or the DATASUS TabNet portal.

The script expects a pre-processed `.RData` file containing the object `dii_final`. Update the path in Section 2 before running:

```r
load("path/to/your/bancos.RData")
```

The `dii_final` data frame must include the following columns (produced during the data preparation step, not included here for data privacy reasons):

| Column | Description |
|---|---|
| `AP_CNSPCN` | Patient CNS identifier |
| `AP_MUNPCN` | Municipality code (6-digit IBGE) |
| `UF` | State abbreviation |
| `medicamento` | Drug name (uppercase) |
| `biologico` | `"Sim"` / `"Nao"` |
| `tipo_dii` | `"Doenca de Crohn"` / `"Retocolite ulcerativa"` |
| `idade_cat` | Age group (`"Criancas"`, `"Adultos"`, `"Idosos"`) |
| `sexo_cat` | Sex (`"Masculino"`, `"Feminino"`) |
| `raca_cat` | Race category (`"Nao negra"`, `"Negra"`) |
| `ano` | Year (numeric) |
| `mes` | Month (numeric) |
| `data` | Date |

---

## Drugs analysed

**Biologics (immunosuppressants – ATC L04)**

| Drug | ATC code |
|---|---|
| Adalimumab | L04AB04 |
| Certolizumab pegol | L04AB05 |
| Infliximab | L04AB02 |
| Vedolizumab | L04AA33 |

**Conventional drugs**

| Drug | ATC code |
|---|---|
| Azathioprine | L04AX01 |
| Ciclosporin | L04AD01 |
| Mesalazine | A07EC02 |
| Methotrexate | L04AX03 |
| Sulfasalazine | A07EC01 |

---

## Methods summary

| Step | Method |
|---|---|
| Prescription rate | Biologics / total IBD prescriptions × 100 (%) |
| Temporal trend | Prais-Winsten regression on log(rate) — Annual Percent Change (APC) with 95% CI |
| Spatial smoothing | Empirical Bayesian estimator (`ebbr`) |
| Spatial autocorrelation | Global Moran's I (`spdep`) |
| Local clusters | LISA — Local Moran's I (`rgeoda`) |
| Shapefiles | Brazilian municipalities and states via `geobr` |

Analyses are stratified by drug, age group, sex, IBD type, race, region, and state (UF), and across three time periods: 2008–2012, 2013–2017, and 2018–2022.

---

## Requirements

**R ≥ 4.2** is recommended. Install CRAN packages with:

```r
install.packages(c(
  "conflicted", "tidyverse", "openxlsx", "geobr", "tmap", "sf",
  "spdep", "rgeoda", "epiDisplay", "ggpubr", "lmtest", "prais"
))
```

The `ebbr` package is not on CRAN — install from GitHub:

```r
# install.packages("devtools")
devtools::install_github("dgrtwo/ebbr")
```

> **tmap version:** the script requires **tmap ≥ 4.0**. If you have tmap 3.x, upgrade with `install.packages("tmap")`.

### Full package list

| Package | Purpose |
|---|---|
| `conflicted` | Resolve namespace conflicts at load time |
| `tidyverse` | Data wrangling and ggplot2 visualisations |
| `openxlsx` | Export `.xlsx` tables |
| `ebbr` | Empirical Bayesian rate estimation |
| `geobr` | Brazilian municipality/state shapefiles |
| `tmap` | Thematic maps (v4 API) |
| `sf` | Simple features / spatial data |
| `spdep` | Spatial weights and Global Moran's I |
| `rgeoda` | LISA (Local Moran's I) |
| `epiDisplay` | Frequency tables (`tab1`, `tabpct`) |
| `ggpubr` | Multi-panel figure assembly |
| `lmtest` | Likelihood ratio test |
| `prais` | Prais-Winsten regression |

---

## How to run

1. Clone the repository and open `spatial-temporal-analysis-ibd-r.R` in RStudio (or any R IDE).
2. Set your working directory to the folder containing the data files (see Section 0 of the script).
3. Update `DATA_PATH` in Section 2 to point to your local `bancos.RData` file.
4. Run the script end-to-end. A `Results/` subfolder will be created automatically and all figures and tables will be saved there.

---

## Citation

If you use this code, please cite the associated article (de Castro, C.T., dos Santos Natividade, M., Pereira, M., Miranda, S.S., Aragão, E., de Souza Teles Santos, C.A. and dos Santos, D.B. (2025), Geographic and Temporal Patterns in Biologic Prescriptions for Inflammatory Bowel Diseases in the Public Healthcare System in Brazil: An Ecological Study. Pharmacoepidemiol Drug Saf, 34: e70114. https://doi.org/10.1002/pds.70114).