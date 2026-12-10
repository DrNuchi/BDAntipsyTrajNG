# Trajectory of antipsychotic prescribing in bipolar disorder (MAP-Study, Nigeria)

Analysis code for:

> **Trajectory of antipsychotic prescribing from acute admission to 6-month follow-up in patients with bipolar disorder: a Nigerian cohort study.**
> *Pharmacological Reports* (under review).

The code reproduces every table, figure and statistical test in the manuscript and
its supplementary material, using data from the Multicenter Analysis of
Pharmacological Treatment Patterns (MAP-Study): 418 patients with bipolar disorder
treated in ten public psychiatric facilities in Nigeria (2021-2024).

## Repository structure

```
.
├── analysis/
│   └── AP_analysis.R            Full analysis: data preparation, models, figures, tables
├── session/
│   └── sessionInfo.txt          R session (R version, platform, package versions) used for the published results
├── data/
│   └── README.md                Data are NOT included (see below)
├── output/                      Created when the script runs (figures, tables, sessionInfo); not tracked
├── TableS1_Statistical_report.csv   Supplementary Table S1 as published: every test,
│                                statistic, df, effect size and p-value in the manuscript
├── Guideline_statistics.txt     Residual diagnostics for the two models that assume
│                                normally distributed errors, group sizes and medians
│                                for every rank-based test, and exact p-values
├── BD_antipsychotic_trajectory.Rproj
├── CITATION.cff
├── LICENSE
├── .gitignore
└── README.md
```

`TableS1_Statistical_report.csv` and `Guideline_statistics.txt` are kept in the
repository because the patient-level data are not public, so readers cannot regenerate
them. The second is the record behind the assumption checks reported in the Methods.
Everything else in `output/` is rebuilt from the data in a single run and is therefore
not tracked.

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
5. Results are written to `output/`. The absolute path is printed when the script
   starts, and every file written is listed again when it finishes.

### If the script cannot find the data

The script looks for `BDPharm.xlsx` in a `data/` subfolder and then in the folder
itself, walking up from the working directory. If it still cannot find the file it
stops and prints every path it tried. Either set `DATA_FILE` at the top of the
script to the full path, or set the `BDPHARM_DATA` environment variable. Output is
always written beside the data file's folder, so the two stay together.

## What the script writes

```
output/
├── figures/
│   ├── Fig1.png                 Figures 1-3 and Supplementary Figure S1,
│   ├── Fig2.png                 each also as a vector .pdf of the same size
│   ├── Fig3_forest_AP_6months.png
│   ├── FigS1_forest_high_intensity.png
│   └── exploratory/             supporting figures not used in the manuscript,
│                                including the residual Q-Q plots for the two
│                                models that assume normally distributed errors
├── tables/
│   ├── Table1_characteristics.{docx,csv}
│   ├── Table2_GEE_AP_use.{docx,csv}
│   ├── TableS1_Statistical_report.{docx,csv}      every test, statistic, df and p
│   ├── TableS1_Statistical_report_exact_p.csv     the same with exact p-values
│   ├── TableS2_coding_sensitivity.{docx,csv}
│   ├── TableS_*.{docx,csv}                        supporting tables
│   └── Guideline_statistics.txt                   see below
├── sessionInfo.txt              session information for your run
└── FILES_WRITTEN.txt            manifest of everything the run produced
```

`Guideline_statistics.txt` (section 19) reports the quantities the journal's
statistical-reporting guideline asks for and that the models above compute but do
not otherwise print: residual normality (Shapiro-Wilk) and homogeneity of variance
(Levene) for the two models that assume normally distributed errors, group sample
sizes and medians with interquartile ranges for every rank-based test, and exact
p-values for results reported in the text as p < 0.001. It runs no new analysis.

## Main analytical choices

- Time points: admission (≤72 h), discharge (≤48 h) and 6-month follow-up.
- A time point with no recorded prescription means that no psychotropic was
  prescribed (coded as no antipsychotic). The alternative coding (missing record)
  is reported as a sensitivity analysis (`TREAT_EMPTY_AS_MISSING`).
- Antipsychotic use over time: Cochran's Q, McNemar tests (Benjamini-Hochberg
  adjusted) and generalized estimating equations (exchangeable correlation, robust SEs),
  with a random-intercept GLMM (adaptive quadrature) as sensitivity analysis.
- Antipsychotic use and high-intensity treatment (≥3 psychotropics) at 6 months:
  Firth penalized logistic regression; psychotropic count at 6 months: Poisson regression.
- Rank-based tests (Wilcoxon rank-sum, Kruskal-Wallis) were specified a priori for
  the psychotropic and episode counts and the anthropometric variables, which are
  discrete, bounded at zero and right-skewed or contain outliers. No data
  transformation was applied anywhere in the analysis.
- All multivariable models were fitted as main-effects models. The only interaction
  considered, time point x index episode, was not estimable because antipsychotic
  use reached 100% in the mixed-episode group at admission, and was dropped.
- Missing height/weight: k-nearest-neighbour imputation, with complete-case sensitivity analysis.

## Citation

If you use this code, please cite the article above (citation and DOI will be
added on publication).

## License

See `LICENSE`.
