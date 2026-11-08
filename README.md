# Trajectory of antipsychotic prescribing in bipolar disorder (MAP-Study, Nigeria)

Analysis code for:

> **Trajectory of antipsychotic prescribing from acute admission to 6-month follow-up in patients with bipolar disorder: a Nigerian cohort study.**
> *Pharmacological Reports* (under review).

The code reproduces every table, figure and statistical test in the manuscript and
its supplementary material, using data from the Multicenter Analysis of
Pharmacological Treatment Patterns (MAP-Study): 418 patients with bipolar disorder
treated in ten public psychiatric facilities in Nigeria (2021–2024).

## Repository structure

```
.
├── analysis/
│   └── AP_analysis.R            Full analysis: data preparation, models, figures, tables
├── session/
│   └── sessionInfo.txt          R session (R version, platform, package versions) used for the published results
├── data/
│   └── README.md                Data are NOT included (see below)
├── output/                      Created when the script runs (figures, tables, sessionInfo)
├── BD_antipsychotic_trajectory.Rproj
├── LICENSE
└── README.md
```

## Data availability

The patient-level data are not publicly available because they contain
confidential clinical information. They are available from the corresponding
author on reasonable request, subject to ethics approval. See `data/README.md`.

## Requirements

- R 4.5.3 (results were produced on macOS, aarch64; see `session/sessionInfo.txt`)
- R packages (installed automatically by the script if missing), including:
  readxl, dplyr, tidyr, purrr, stringr, forcats, tibble, FNN, VIM, lme4, lmerTest,
  emmeans, MASS, performance, parameters, ResourceSelection, geepack, logistf,
  broom, gtsummary, gt, flextable, car, ggplot2, ggpubr, ggsci, patchwork, scales,
  RColorBrewer, knitr, kableExtra.
  Exact versions are listed in `session/sessionInfo.txt`.

## How to run

1. Clone or download this repository.
2. Place the data file at `data/BDPharm.xlsx`.
3. Open `BD_antipsychotic_trajectory.Rproj` in RStudio (this sets the working
   directory to the repository root).
4. Run:
   ```r
   source("analysis/AP_analysis.R")
   ```
5. Results are written to `output/`:
   - `output/figures/` – Figures 1–3 and Supplementary Figure S1 (PNG, 600 dpi, and vector PDF)
   - `output/tables/` – Tables 1–2, Supplementary Table S1 (full statistical report),
     Supplementary Table S2 (coding sensitivity analysis) and supporting tables (.docx and .csv)
   - `output/sessionInfo.txt` – session information for your run

## Main analytical choices

- Time points: admission (≤72 h), discharge (≤48 h) and 6-month follow-up.
- A time point with no recorded prescription means that no psychotropic was
  prescribed (coded as no antipsychotic). The alternative coding (missing record)
  is reported as a sensitivity analysis (`TREAT_EMPTY_AS_MISSING`).
- Antipsychotic use over time: Cochran's Q, McNemar tests (Benjamini–Hochberg
  adjusted) and generalized estimating equations (exchangeable correlation, robust SEs),
  with a random-intercept GLMM (adaptive quadrature) as sensitivity analysis.
- Antipsychotic use and high-intensity treatment (≥3 psychotropics) at 6 months:
  Firth penalized logistic regression; psychotropic count at 6 months: Poisson regression.
- Missing height/weight: k-nearest-neighbour imputation, with complete-case sensitivity analysis.

## Citation

If you use this code, please cite the article above (citation and DOI will be
added on publication).

## License

Code released under the MIT License (see `LICENSE`). The license covers the code
only, not the data.
