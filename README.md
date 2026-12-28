# Asset Pricing Bubbles and Market Connectedness in Rare Earth Markets

**Evidence from Rare Earth Equities, ETFs, and Commodity Markets**

Master’s thesis by Shravanee Deo, Double Degree Programme, LMU Munich and University of Bologna (2026)
Supervisors: Prof. Francesca Biagini and Prof. Silvia Romagnoli

## Overview

Rare earth elements are critical inputs for low-carbon technologies, yet their supply is heavily concentrated in China and increasingly exposed to geopolitical tensions, export controls and diversification policies. This thesis asks:

> Do periods of explosive price behaviour in rare earth markets coincide with heightened cross-market return connectedness?

## Key findings

- **China REPI** shows persistent, multi-episode explosive price behaviour that remains robust under wild-bootstrap inference.
- **Rare earth equities** show no robust evidence of bubbles. Only Lynas rejects under Monte Carlo critical values, and this rejection disappears under the wild bootstrap. S&P GSCI is the only benchmark with a robust rejection.
- **Total connectedness** is descriptively higher during China bubble months for Iluka, Lynas and REMX.

| System | Total spillover index |
|---|---|
| REMX | 29.06% |
| Lynas Rare Earths | 24.42% |
| Iluka Resources | 22.64% |
| MP Materials | 19.42% |

> **Interpretation:** The bubble–spillover overlap is a descriptive association, not an established causal link. Overlapping rolling windows induce strong serial dependence, and bubble activity is concentrated in a few early-sample clusters.

## Data

| Series | Role |
|---|---|
| China Rare Earth Price Index (China REPI) | Rare earth price index |
| MP Materials, Lynas Rare Earths, Iluka Resources | Rare earth equities |
| VanEck Rare Earth and Strategic Metals ETF (REMX) | Sector ETF |
| S&P 500, S&P GSCI | Benchmarks |
| IMF industrial metals index | Benchmark in the connectedness analysis |

Bubble detection uses weekly log prices. Connectedness is estimated on monthly returns.

## Methodology

```mermaid
flowchart TB
    subgraph A[Bubble detection]
        direction TB
        a1[SADF diagnostic] --> a2[GSADF detection] --> a3[BSADF dating] --> a4[Bubble classification]
    end
    subgraph B[Market connectedness]
        direction TB
        b1[Granger diagnostic] --> b2[Five-variable VAR] --> b3[Static Diebold–Yilmaz] --> b4[Dynamic Diebold–Yilmaz] --> b5[Impulse responses]
    end
    subgraph C[Bubble–spillover overlap]
        direction TB
        c1[Bubble and spillover alignment] --> c2[Overlap analysis] --> c3[Overlap regression]
    end
    A ~~~ B ~~~ C
```

- **Bubble detection:** GSADF test and BSADF date-stamping, evaluated against both Monte Carlo and wild-bootstrap critical values.
- **Connectedness:** Static and 48-month rolling Diebold–Yilmaz frameworks.
- **Overlap:** Monthly China bubble intensity compared with total connectedness.

## Repository structure

```text
.
├── R/                              # Thesis analysis
│   ├── 00_Date_Config.R            # Sample window and raw-data policy
│   ├── 01_Detect_Bubbles.R         # Bubble detection functions
│   ├── 02_Bubble_Detection_Pipeline.R   # Price download and RADF pipeline
│   ├── 03_China_RareEarth.R        # China REPI analysis
│   ├── 04_Causality_Pipeline.R     # Granger, VAR and Diebold–Yilmaz
│   ├── 05_Sanity_Check.R           # Checks on China REPI (optional)
│   ├── 06_IndustrialMetals_Index.R # Industrial metals summary (optional)
│   ├── 07_BubbleSpillover_Overlap.R
│   ├── 08_Robustness1_Leave_One_Cluster_Out.R
│   ├── 09_Robustness2_Wild_Bootstrap.R
│   ├── 10_Build_Aligned_Bubble_TCI.R
│   ├── ILU_R.R, LYC_R.R, MP_R.R, REMX_R.R   # Asset pipelines
│   ├── S&P500_R.R, S&PGSCI_R.R     # Benchmark bubble tests
│   ├── cache/                      # Cached critical values
│   └── Figures/
├── Python/                         # Data exploration scripts, data and figures
├── dataset/
│   ├── raw/                        # Downloaded price series
│   └── processed/                  # Derived datasets and results
└── Rare Earth Price Index.csv      # China REPI input
```

## Reproducing the results

The analysis is written in R. Some series are downloaded from Yahoo Finance and FRED, so an internet connection is needed.

```r
install.packages(c("exuber", "quantmod", "vars", "ConnectednessApproach",
                   "dplyr", "purrr", "tibble", "lubridate", "zoo", "ggplot2",
                   "readxl", "lmtest", "sandwich", "curl", "jsonlite"))
```

Run the scripts from the repository root, in one R session, in this order:

```r
scripts <- c("ILU_R.R", "LYC_R.R", "MP_R.R", "REMX_R.R",
             "S&P500_R.R", "S&PGSCI_R.R",
             "07_BubbleSpillover_Overlap.R",
             "10_Build_Aligned_Bubble_TCI.R",
             "08_Robustness1_Leave_One_Cluster_Out.R",
             "09_Robustness2_Wild_Bootstrap.R")
for (f in scripts) source(file.path("R", f), encoding = "UTF-8")
```

The asset pipelines load scripts `00` to `04` themselves.

## Citation

```bibtex
@mastersthesis{deo2026rareearth,
  author = {Deo, Shravanee},
  title  = {Asset Pricing Bubbles and Market Connectedness in Rare Earth Markets:
            Evidence from Rare Earth Equities, ETFs, and Commodity Markets},
  school = {LMU Munich and University of Bologna},
  year   = {2026}
}
```
