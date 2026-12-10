# Trajectory of antipsychotic prescribing in bipolar disorder (MAP-Study, Nigeria)
#
# Analysis script for the manuscript. Run it from the repository root with
# data/BDPharm.xlsx in place; everything it produces goes into output/, whose
# absolute path is printed when the script starts and again, file by file, when
# it finishes. Nothing is written anywhere else.
#
#   output/figures/              Fig1.png, Fig2.png, Fig3_forest_AP_6months.png
#                                (+ a vector .pdf of each, both at 600 dpi)
#   output/figures/exploratory/  supporting figures, not in the manuscript
#   output/tables/               Table 1, Table 2 and the supplementary tables
#                                as .docx and .csv
#   output/tables/Guideline_statistics.txt
#                                assumption checks, group sizes, medians (IQR)
#                                and exact p-values for every statistical test
#   output/sessionInfo.txt       package versions this run used
#   output/FILES_WRITTEN.txt     the manifest printed at the end


# 0. Packages and settings ----

required_pkgs <- c(
  "readxl", "dplyr", "tidyr", "purrr", "stringr", "forcats", "tibble",
  "FNN",
  "VIM",
  "lme4", "lmerTest",
  "emmeans",
  "multcomp",
  "MASS",
  "performance",
  "parameters",
  "ResourceSelection",
  "ggplot2", "ggpubr", "ggsci", "patchwork", "scales",
  "RColorBrewer",
  "gtsummary", "gt",
  "car",
  "knitr", "kableExtra",
  "geepack",
  "logistf",
  "flextable",
  "broom"
)

new_pkgs <- required_pkgs[!sapply(required_pkgs, requireNamespace,
                                  quietly = TRUE)]
if (length(new_pkgs) > 0) install.packages(new_pkgs, dependencies = TRUE)
invisible(lapply(required_pkgs, library, character.only = TRUE))

select <- dplyr::select; filter <- dplyr::filter; recode <- dplyr::recode

options(scipen = 6, digits = 4)
set.seed(2024)

stat_report <- data.frame()
add_stat <- function(section, analysis, statistic_name, statistic, df = NA,
                     p = NA, effect = NA, n = NA, note = "") {
  stat_report <<- rbind(stat_report, data.frame(
    section = section, analysis = analysis, statistic_name = statistic_name,
    statistic = round(as.numeric(statistic), 3), df = as.character(df),
    p = signif(as.numeric(p), 3), effect = as.character(effect), n = n,
    note = note, stringsAsFactors = FALSE))
  invisible(NULL)
}

FIG_FONT <- "Arial"
FIG_BASE <- 11
theme_pub <- theme_bw(base_size = FIG_BASE, base_family = FIG_FONT) +
  theme(plot.title = element_blank(), plot.subtitle = element_blank(),
        strip.background = element_rect(fill = "grey92"),
        strip.text = element_text(face = "bold"),
        legend.position = "bottom", panel.grid.minor = element_blank(),
        plot.tag = element_text(face = "bold", size = FIG_BASE + 2))
# ---- Paths -----------------------------------------------------------------
# Expected layout:
#   <repo>/data/BDPharm.xlsx      the dataset (not distributed; see data/README.md)
#   <repo>/output/                created by this script
#
# The output folder is placed beside the data file, not relative to the working
# directory, and its absolute path is printed at the start of the run.
#
# The dataset can be located in three ways, in order of precedence: the
# DATA_FILE constant below, the BDPHARM_DATA environment variable, or a search
# upward from the working directory.

DATA_FILE <- ""

if (!nzchar(DATA_FILE)) DATA_FILE <- Sys.getenv("BDPHARM_DATA", "")

if (!nzchar(DATA_FILE)) {
  # Search upward from the working directory. At each level a data/ subfolder
  # is checked before the folder itself, nearer levels before more distant ones.
  dirs <- character(); d <- normalizePath(getwd(), mustWork = FALSE)
  for (i in 1:6) {
    dirs <- c(dirs, d)
    up <- dirname(d)
    if (identical(up, d)) break
    d <- up
  }
  candidates <- as.vector(rbind(file.path(dirs, "data", "BDPharm.xlsx"),
                                file.path(dirs, "BDPharm.xlsx")))
  found <- candidates[file.exists(candidates)]
  if (length(found) == 0)
    stop("BDPharm.xlsx not found. Searched these paths, nearest first:\n  ",
         paste(candidates, collapse = "\n  "),
         "\n\nWorking directory is: ", getwd(),
         "\n\nFix it in any one of these ways:",
         "\n  1. set DATA_FILE at the top of this script to the full path of ",
         "BDPharm.xlsx;",
         "\n  2. set the BDPHARM_DATA environment variable to that path; or",
         "\n  3. put the file in a data/ folder at the repository root.",
         call. = FALSE)
  DATA_FILE <- found[1]
}
DATA_FILE <- normalizePath(DATA_FILE, mustWork = TRUE)

# Output sits beside the data folder, so it lands in the repository root
# whether the data are in <repo>/data/ or in <repo>/ itself. An existing
# output/ folder is reused and its contents overwritten; nothing is deleted,
# so stale files from earlier runs are NOT cleared out - check the manifest
# printed at the end against what is actually in the folder.
OUT_ROOT <- if (basename(dirname(DATA_FILE)) == "data")
  dirname(dirname(DATA_FILE)) else dirname(DATA_FILE)
OUT_DIR  <- file.path(OUT_ROOT, "output")
dir.create(file.path(OUT_DIR, "figures", "exploratory"), recursive = TRUE,
           showWarnings = FALSE)
dir.create(file.path(OUT_DIR, "tables"), recursive = TRUE, showWarnings = FALSE)
OUT_DIR <- normalizePath(OUT_DIR, mustWork = TRUE)

message(strrep("=", 72))
message("Data file  : ", DATA_FILE)
message("Output dir : ", OUT_DIR)
message("             (figures/ and tables/ are created inside it)")
message(strrep("=", 72))

# Every file written is recorded here and listed again when the run finishes.
FILES_WRITTEN <- character()
record <- function(path) {
  FILES_WRITTEN <<- c(FILES_WRITTEN, normalizePath(path, mustWork = FALSE))
  invisible(path)
}

# ---- Figure export ---------------------------------------------------------
# All manuscript figures use theme_pub (Arial, 11 pt), so a given label renders
# at the same physical size in each. Every figure is written twice: a 600 dpi
# PNG and a vector PDF of the same dimensions.

save_fig <- function(plot, file, width = 17, height = 12,
                     dir = file.path(OUT_DIR, "figures")) {
  file <- file.path(dir, file)
  ggsave(file, plot, width = width, height = height, units = "cm", dpi = 600)
  record(file)
  pdf_file <- sub("\\.png$", ".pdf", file)
  pdf_dev  <- if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
  ggsave(pdf_file, plot, width = width, height = height, units = "cm",
         device = pdf_dev)
  record(pdf_file)
}

fmt_p <- function(p) {
  dplyr::case_when(
    p < 0.001 ~ "p < 0.001",
    p < 0.01  ~ paste0("p = ", round(p, 3)),
    p < 0.05  ~ paste0("p = ", round(p, 3)),
    TRUE       ~ paste0("p = ", sprintf("%.2f", p))
  )
}

sig_stars <- function(p) {
  dplyr::case_when(
    p < 0.001 ~ "***",
    p < 0.01  ~ "**",
    p < 0.05  ~ "*",
    TRUE       ~ "ns"
  )
}

# One theme for the exploratory figures; the manuscript
# figures use theme_pub, defined above.
theme_bd <- theme_bw(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 13),
    plot.subtitle    = element_text(size = 11, colour = "grey4"),
    strip.background = element_rect(fill = "#E8F0FE"),
    strip.text       = element_text(face = "bold", size = 12),
    legend.position  = "bottom",
    legend.text      = element_text(size = 14),
    legend.title     = element_text(size = 14, face = "bold"),
    axis.text.x      = element_text(size = 14),
    axis.text.y      = element_text(size = 14),
    axis.title.x     = element_text(size = 14, face = "bold"),
    axis.title.y     = element_text(size = 14, face = "bold"),
    panel.grid.minor = element_blank()
  )

pal_phase <- c("Admission\n(≤72 h)"    = "#2166AC",
               "Discharge\n(≤48 h)" = "#4DAC26",
               "6-month\nfollow-up"      = "#D6604D")

# 1. Data import ----

BDPharm <- read_excel(DATA_FILE)
cat("Dimensions:", nrow(BDPharm), "rows ×", ncol(BDPharm), "columns\n")

cat("\nRaw EDUCATION codes:\n"); print(table(BDPharm$EDUCATION, useNA = "ifany"))
cat("Raw SITE codes:\n");        print(table(BDPharm$SITE,      useNA = "ifany"))
cat("Age range:", paste(range(BDPharm$AGE, na.rm = TRUE), collapse = "–"), "
")

# 2. Variable harmonisation and factor coding ----

BDPharm <- BDPharm |>
  rename_with(~ str_trim(str_to_upper(str_replace_all(., "[^A-Za-z0-9]", "_"))) |>
                str_replace_all("_+", "_") |>
                str_remove("_$")) |>
  rename(
    age           = AGE,
    sex           = SEX,
    height_cm     = HEIGHT,
    weight_kg     = WEIGHT,
    bmi           = BMI,
    education     = EDUCATION,
    work          = WORK,
    marital       = MARITAL_STATUS,
    site          = SITE,
    location      = LOCATION,
    setting       = SETTING,
    facility      = FACILITY,
    psyc_comorbid = PSYC_COMORBIDITY,
    med_comorbid  = MED_COMORBIDITY,
    n_ep_col_raw  = TOTAL_NUMBER_OF_ILLNESS_EPISODES_IWITHIN_ONE_YEAR_OF_STUDY,
    n_ep_mania      = MANIA,
    n_ep_depression = DEPRESSION,
    n_ep_mixed      = MIXED,
    n_ep_hypomania  = HYPOMANIA
  ) |>
  mutate(
    id = row_number(),
    
    sex = factor(sex, levels = 0:1, labels = c("Male", "Female")),
    
    education = factor(education, levels = 0:4,
                       labels = c("None", "Primary", "Secondary",
                                  "Tertiary", "Postgraduate")),
    
    work = factor(work, levels = 0:5,
                  labels = c("Unemployed", "Self-employed", "Full-time",
                             "Part-time", "Full-time study", "Other")),
    
    marital = factor(marital, levels = 1:5,
                     labels = c("Single", "Married", "Separated/Divorced",
                                "Widowed", "Cohabiting")),
    
    site = factor(site, levels = 1:10,
                  labels = c("UPTH", "FNHE", "EKSUTH", "UITH",
                             "FNPH Yaba", "FNPH Calabar", "FNPH Kaduna",
                             "NPH Aro", "UMTH", "FNPH Maiduguri")),
    
    setting  = factor(setting,  levels = 1:2, labels = c("Urban", "Rural")),
    
    facility = factor(facility, levels = 1:2,
                      labels = c("Psychiatric dept.",
                                 "Standalone facility")),
    
    psyc_comorbid = factor(psyc_comorbid, levels = 0:4,
                           labels = c("None", "Anxiety", "Alcohol/Drugs",
                                      "Personality disorder", "Other")),
    
    med_comorbid = factor(med_comorbid, levels = 0:8,
                          labels = c("None", "Hypertension", "Liver disease",
                                     "Obesity", "Diabetes", "Cardiac",
                                     "Infertility", "Sexual dysfunction",
                                     "Other")),
    
    
    total_episodes_3yr = n_ep_mania + n_ep_depression +
      n_ep_mixed + n_ep_hypomania,
    
    n_polarity_types = (as.integer(n_ep_mania      > 0) +
                          as.integer(n_ep_depression > 0) +
                          as.integer(n_ep_mixed      > 0) +
                          as.integer(n_ep_hypomania  > 0)),
    
    polarity_cycling = as.integer(n_polarity_types >= 2),
    
    mixed_history = as.integer(n_ep_mixed > 0),
    
    predominant_polarity = case_when(
      n_ep_mania      >= n_ep_depression &
        n_ep_mania    >= n_ep_mixed      &
        n_ep_mania    >= n_ep_hypomania  &
        n_ep_mania    >  0               ~ "Mania",
      n_ep_mixed      >= n_ep_depression &
        n_ep_mixed    >= n_ep_hypomania  &
        n_ep_mixed    >  0               ~ "Mixed",
      n_ep_depression >= n_ep_hypomania  &
        n_ep_depression > 0              ~ "Depression",
      n_ep_hypomania  > 0                ~ "Hypomania",
      TRUE                               ~ NA_character_
    ) |> factor(levels = c("Mania", "Mixed", "Depression", "Hypomania")),
    
    mania_predominant = as.integer(
      n_ep_mania > 0 &
        n_ep_mania >= n_ep_depression &
        n_ep_mania >= n_ep_mixed &
        n_ep_mania >= n_ep_hypomania
    ),
    
    any_psyc_comorbid = as.integer(psyc_comorbid != "None")
  )

get_index_episode <- function(data, suffix) {
  ep_prefixes <- c(Mania             = "MANIA",
                   Depression        = "DEP",
                   Mixed             = "MIXED",
                   `Schizoaffective-Mania` = "SCHAFMANIA")
  
  slots <- c("A", "B", "C", "D", "E")
  suffix_up <- toupper(suffix)
  
  purrr::pmap_chr(data, function(...) {
    row <- list(...)
    counts <- sapply(ep_prefixes, function(pfx) {
      cols <- paste0(pfx, "_MEDICATION_CLASS_", slots, suffix_up)
      cols_present <- cols[cols %in% names(row)]
      sum(sapply(cols_present, function(c)
        !is.na(row[[c]]) && nchar(trimws(as.character(row[[c]]))) > 0
      ))
    })
    if (max(counts) == 0) return(NA_character_)
    names(which.max(counts))
  })
}

BDPharm$index_episode <- get_index_episode(BDPharm, "72")
BDPharm$index_episode <- factor(BDPharm$index_episode,
                                levels = c("Mania", "Depression",
                                           "Mixed", "Schizoaffective-Mania"))

cat("\nIndex Episode (acute phase):\n")
print(table(BDPharm$index_episode, useNA = "ifany"))

cat("\nPredominant Polarity (3-year history):\n")
print(table(BDPharm$predominant_polarity, useNA = "ifany"))

cat("\nPolarity Cycling (≥2 distinct polarity types, 3-year history):\n")
print(table(BDPharm$polarity_cycling, useNA = "ifany"))

# 3. KNN imputation of height, weight and BMI ----

impute_features <- BDPharm |>
  mutate(
    sex_num = as.integer(sex),
    ep_num  = as.integer(index_episode),
    burden  = total_episodes_3yr
  ) |>
  select(age, sex_num, ep_num, burden)

knn_impute <- function(target, features, k = 5) {
  obs_idx  <- which(!is.na(target))
  miss_idx <- which( is.na(target))
  if (length(miss_idx) == 0) return(target)
  
  feat_mat  <- as.matrix(features)
  col_min   <- apply(feat_mat[obs_idx, , drop = FALSE], 2, min,  na.rm = TRUE)
  col_max   <- apply(feat_mat[obs_idx, , drop = FALSE], 2, max,  na.rm = TRUE)
  col_rng   <- pmax(col_max - col_min, 1e-8)
  feat_norm <- sweep(sweep(feat_mat, 2, col_min, "-"), 2, col_rng, "/")
  
  for (j in seq_len(ncol(feat_norm))) {
    nj <- is.na(feat_norm[, j])
    feat_norm[nj, j] <- mean(feat_norm[obs_idx, j], na.rm = TRUE)
  }
  
  nn_idx   <- FNN::knnx.index(feat_norm[obs_idx, , drop = FALSE],
                              feat_norm[miss_idx, , drop = FALSE], k = k)
  nn_dist  <- FNN::knnx.dist( feat_norm[obs_idx, , drop = FALSE],
                              feat_norm[miss_idx, , drop = FALSE], k = k)
  
  imputed <- sapply(seq_len(nrow(nn_idx)), function(i) {
    vals <- target[obs_idx[nn_idx[i, ]]]
    wts  <- 1 / (nn_dist[i, ] + 1e-10)
    weighted.mean(vals, wts, na.rm = TRUE)
  })
  
  target[miss_idx] <- imputed
  target
}

BDPharm$height_cm_imp <- knn_impute(BDPharm$height_cm, impute_features)
BDPharm$weight_kg_imp <- knn_impute(BDPharm$weight_kg, impute_features)
BDPharm$bmi_imp <- ifelse(is.na(BDPharm$bmi),
                          BDPharm$weight_kg_imp / (BDPharm$height_cm_imp / 100)^2,
                          BDPharm$bmi)

cat("\nKNN Imputation — missingness before → after:\n")
cat(sprintf("  Height : %d → %d\n",
            sum(is.na(BDPharm$height_cm)), sum(is.na(BDPharm$height_cm_imp))))
cat(sprintf("  Weight : %d → %d\n",
            sum(is.na(BDPharm$weight_kg)), sum(is.na(BDPharm$weight_kg_imp))))
cat(sprintf("  BMI    : %d → %d\n",
            sum(is.na(BDPharm$bmi)),       sum(is.na(BDPharm$bmi_imp))))

# 4. Medication variables ----

is_ap <- function(x) grepl("antipsychotic",           x, ignore.case = TRUE)
is_ms <- function(x) grepl("mood.stabil",             x, ignore.case = TRUE)
is_ad <- function(x) grepl("antidepressant",          x, ignore.case = TRUE)
is_bz <- function(x) grepl("sedative|hypnotic|benzo", x, ignore.case = TRUE)

build_phase_vars <- function(data, suffix, phase_label) {
  cls_cols <- names(data)[grepl(
    paste0("MEDICATION_CLASS_.*", suffix, "$"),
    names(data), ignore.case = TRUE
  )]
  
  if (length(cls_cols) == 0) {
    warning("No class columns for phase: ", phase_label)
    return(data)
  }
  
  cls_mat <- as.data.frame(data[, cls_cols])
  
  filled <- function(r) r[!is.na(r) & nchar(trimws(as.character(r))) > 0]
  ap  <- apply(cls_mat, 1, function(r) as.integer(any(is_ap(filled(r)))))
  ms  <- apply(cls_mat, 1, function(r) as.integer(any(is_ms(filled(r)))))
  ad  <- apply(cls_mat, 1, function(r) as.integer(any(is_ad(filled(r)))))
  bz  <- apply(cls_mat, 1, function(r) as.integer(any(is_bz(filled(r)))))
  nd  <- apply(cls_mat, 1, function(r) length(filled(r)))
  nap <- apply(cls_mat, 1, function(r) sum(is_ap(filled(r))))

  recorded <- nd > 0
  if (TREAT_EMPTY_AS_MISSING) {
    for (v in c("ap", "ms", "ad", "bz", "nd", "nap")) {
      tmp <- get(v); tmp[!recorded] <- NA; assign(v, tmp)
    }
  }

  data[[paste0("recorded_",    phase_label)]] <- as.integer(recorded)
  data[[paste0("ap_",          phase_label)]] <- ap
  data[[paste0("ms_",          phase_label)]] <- ms
  data[[paste0("ad_",          phase_label)]] <- ad
  data[[paste0("bz_",          phase_label)]] <- bz
  data[[paste0("n_psych_",     phase_label)]] <- nd
  data[[paste0("poly_",        phase_label)]] <- as.integer(nd >= 3)
  data[[paste0("ap_ms_combo_", phase_label)]] <- as.integer(ap == 1 & ms == 1)
  data[[paste0("n_ap_",        phase_label)]] <- nap
  data[[paste0("ap_poly_",     phase_label)]] <- as.integer(nap >= 2)
  data
}

TREAT_EMPTY_AS_MISSING <- FALSE

BDPharm <- build_phase_vars(BDPharm, "72",      "acute")
BDPharm <- build_phase_vars(BDPharm, "48",      "remission")
BDPharm <- build_phase_vars(BDPharm, "6MONTHS", "recovery")

flow <- c(records_received = nrow(BDPharm))
BDPharm <- BDPharm |> filter(recorded_acute == 1)
flow <- c(flow, after_excl_no_acute_meds = nrow(BDPharm))
flow <- c(flow,
          discharge_any_prescription = sum(BDPharm$recorded_remission == 1),
          followup_any_prescription  = sum(BDPharm$recorded_recovery  == 1),
          prescription_at_all_three = sum(BDPharm$recorded_remission == 1 &
                                      BDPharm$recorded_recovery == 1))
cat("\n── Participant flow ─────────────────────────────────────────────\n")
print(flow)
cat("Patients per site:\n"); print(table(BDPharm$site))

BDPharm <- BDPharm |>
  mutate(
    persistent_ap = ap_recovery,
    high_dose_6m  = as.integer(n_psych_recovery >= 3),
    high_intensity_6m = high_dose_6m
  )

cat("\nAntipsychotic prevalence by clinical phase:\n")
cat(sprintf("  Acute phase     (≤72h admission) : %.1f%%\n",
            mean(BDPharm$ap_acute,     na.rm = TRUE) * 100))
cat(sprintf("  Remission phase (≤48h discharge) : %.1f%%\n",
            mean(BDPharm$ap_remission, na.rm = TRUE) * 100))
cat(sprintf("  Recovery phase  (6-month FU)     : %.1f%%\n",
            mean(BDPharm$ap_recovery,  na.rm = TRUE) * 100))

# 5. Descriptive statistics and anthropometrics ----

tbl1 <- BDPharm |>
  select(
    age, sex, height_cm_imp, weight_kg_imp, bmi_imp,
    education, work, marital,
    setting, facility, site,
    psyc_comorbid, med_comorbid,
    n_ep_mania, n_ep_depression, n_ep_mixed, n_ep_hypomania,
    total_episodes_3yr, n_polarity_types, polarity_cycling,
    predominant_polarity, index_episode,
    ap_acute, ap_remission, ap_recovery,
    ms_acute, ms_remission, ms_recovery,
    n_psych_acute, n_psych_remission, n_psych_recovery,
    poly_acute, poly_remission, poly_recovery,
    ap_ms_combo_acute, ap_ms_combo_remission, ap_ms_combo_recovery
  ) |>
  tbl_summary(
    statistic = list(
      all_continuous()  ~ "{mean} ({sd}) [{min}–{max}]",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = list(all_continuous() ~ 2),
    label = list(
      age                   ~ "Age (years)",
      sex                   ~ "Sex",
      height_cm_imp         ~ "Height (cm, KNN-imputed)",
      weight_kg_imp         ~ "Weight (kg, KNN-imputed)",
      bmi_imp               ~ "BMI (kg/m², KNN-imputed)",
      education             ~ "Education level",
      work                  ~ "Employment status",
      marital               ~ "Marital status",
      setting               ~ "Area of residence",
      facility              ~ "Facility type",
      site                  ~ "Study site",
      psyc_comorbid         ~ "Psychiatric comorbidity",
      med_comorbid          ~ "Medical comorbidity",
      n_ep_mania            ~ "Manic episodes — last 3 years (n)",
      n_ep_depression       ~ "Depressive episodes — last 3 years (n)",
      n_ep_mixed            ~ "Mixed episodes — last 3 years (n)",
      n_ep_hypomania        ~ "Hypomanic episodes — last 3 years (n)",
      total_episodes_3yr    ~ "Total episodes — last 3 years (n)",
      n_polarity_types      ~ "Distinct polarity types — last 3 years (n)",
      polarity_cycling      ~ "Polarity cycling (≥2 types in 3 years)",
      predominant_polarity  ~ "Predominant polarity (3-year history)",
      index_episode         ~ "Index episode (acute phase polarity)",
      ap_acute              ~ "AP — admission (≤72 h)",
      ap_remission          ~ "AP — discharge (≤48 h)",
      ap_recovery           ~ "AP — 6-month follow-up",
      ms_acute              ~ "MS — admission",
      ms_remission          ~ "MS — discharge",
      ms_recovery           ~ "MS — 6-month follow-up",
      n_psych_acute         ~ "Psychotropic count — admission",
      n_psych_remission     ~ "Psychotropic count — discharge",
      n_psych_recovery      ~ "Psychotropic count — 6-month follow-up",
      poly_acute            ~ "Polypharmacy (≥3) — admission",
      poly_remission        ~ "Polypharmacy (≥3) — discharge",
      poly_recovery         ~ "Polypharmacy (≥3) — 6-month follow-up",
      ap_ms_combo_acute     ~ "AP + MS — admission",
      ap_ms_combo_remission ~ "AP + MS — discharge",
      ap_ms_combo_recovery  ~ "AP + MS — 6-month follow-up"
    ),
    missing_text = "Missing"
  ) |>
  bold_labels() |>
  modify_caption(
    "**Table 1. Sociodemographic and Clinical Characteristics (N = {N})**"
  )

print(tbl1)

long_bmi <- BDPharm |>
  select(id, sex, age, weight_kg_imp, bmi_imp,
         total_episodes_3yr, any_psyc_comorbid,
         ap_acute, ap_remission, ap_recovery) |>
  pivot_longer(
    cols      = c(ap_acute, ap_remission, ap_recovery),
    names_to  = "phase", values_to = "ap_use"
  ) |>
  mutate(
    phase = factor(phase,
                   levels = c("ap_acute", "ap_remission", "ap_recovery"),
                   labels = c("Admission\n(≤72 h)",
                              "Discharge\n(≤48 h)",
                              "6-month\nfollow-up")),
    ap_label = factor(ap_use, labels = c("No AP", "AP"))
  )

cat("\n── Weight by AP use at each phase ──────────────────────────────────\n")
long_bmi |>
  group_by(phase, ap_label) |>
  summarise(
    n      = sum(!is.na(weight_kg_imp)),
    mean   = round(mean(weight_kg_imp, na.rm = TRUE), 1),
    sd     = round(sd(weight_kg_imp,   na.rm = TRUE), 1),
    median = round(median(weight_kg_imp, na.rm = TRUE), 1),
    .groups = "drop"
  ) |> print()

cat("\n── BMI by AP use at each phase ──────────────────────────────────────\n")
long_bmi |>
  group_by(phase, ap_label) |>
  summarise(
    n      = sum(!is.na(bmi_imp)),
    mean   = round(mean(bmi_imp, na.rm = TRUE), 1),
    sd     = round(sd(bmi_imp,   na.rm = TRUE), 1),
    median = round(median(bmi_imp, na.rm = TRUE), 1),
    .groups = "drop"
  ) |> print()

cat("\n── Wilcoxon tests: Weight by AP use per phase ───────────────────────\n")
weight_tests <- purrr::map_dfr(
  levels(long_bmi$phase), function(ph) {
    sub <- long_bmi |> filter(phase == ph, !is.na(weight_kg_imp), !is.na(ap_use))
    wt  <- wilcox.test(weight_kg_imp ~ ap_use, data = sub, exact = FALSE)
    r   <- abs(qnorm(wt$p.value / 2)) / sqrt(nrow(sub))
    data.frame(
      Phase     = ph,
      W         = round(wt$statistic, 1),
      p.value   = round(wt$p.value, 4),
      effect_r  = round(r, 3)
    )
  }
)
weight_tests$p.BH <- round(p.adjust(weight_tests$p.value, "BH"), 4)
print(weight_tests)

cat("\n── Wilcoxon tests: BMI by AP use per phase ──────────────────────────\n")
bmi_tests <- purrr::map_dfr(
  levels(long_bmi$phase), function(ph) {
    sub <- long_bmi |> filter(phase == ph, !is.na(bmi_imp), !is.na(ap_use))
    wt  <- wilcox.test(bmi_imp ~ ap_use, data = sub, exact = FALSE)
    r   <- abs(qnorm(wt$p.value / 2)) / sqrt(nrow(sub))
    data.frame(
      Phase     = ph,
      W         = round(wt$statistic, 1),
      p.value   = round(wt$p.value, 4),
      effect_r  = round(r, 3)
    )
  }
)
bmi_tests$p.BH <- round(p.adjust(bmi_tests$p.value, "BH"), 4)
print(bmi_tests)

for (i in seq_len(nrow(bmi_tests))) add_stat(
  "3.2", paste("Admission BMI by AP status —", gsub("\n", " ", bmi_tests$Phase[i])),
  "W", bmi_tests$W[i], NA, bmi_tests$p.BH[i], paste0("r = ", bmi_tests$effect_r[i]),
  note = "Wilcoxon rank-sum, BH-adjusted p")
for (i in seq_len(nrow(weight_tests))) add_stat(
  "3.2", paste("Admission weight by AP status —", gsub("\n", " ", weight_tests$Phase[i])),
  "W", weight_tests$W[i], NA, weight_tests$p.BH[i], paste0("r = ", weight_tests$effect_r[i]),
  note = "Wilcoxon rank-sum, BH-adjusted p")

cat("\n── Complete-case (non-imputed) BMI by AP status ────────────\n")
for (ph in c("acute", "remission", "recovery")) {
  sub <- BDPharm |> filter(!is.na(bmi), !is.na(.data[[paste0("ap_", ph)]]))
  if (length(unique(sub[[paste0("ap_", ph)]])) < 2) next
  wt  <- wilcox.test(sub$bmi ~ sub[[paste0("ap_", ph)]], exact = FALSE)
  cat(sprintf("  %-10s n = %d, W = %.1f, p = %.3f\n", ph, nrow(sub),
              wt$statistic, wt$p.value))
  add_stat("3.2", paste("Measured BMI by AP status (complete case) —", ph),
           "W", wt$statistic, NA, wt$p.value, n = nrow(sub),
           note = "sensitivity, no imputation")
}
lm_bmi_adm <- lm(bmi_imp ~ ap_acute + age + sex + total_episodes_3yr +
                   any_psyc_comorbid, data = BDPharm)
print(parameters(lm_bmi_adm))
b <- summary(lm_bmi_adm)$coefficients["ap_acute", ]
add_stat("3.2", "Admission BMI ~ AP at admission (adjusted linear model)",
         "t", b["t value"], df.residual(lm_bmi_adm), b["Pr(>|t|)"],
         paste0("B = ", round(b["Estimate"], 2)), n = nobs(lm_bmi_adm))

fig_bmi <- long_bmi |>
  filter(!is.na(bmi_imp), !is.na(ap_use)) |>
  ggplot(aes(x = phase, y = bmi_imp, fill = ap_label)) +
  geom_boxplot(alpha = 0.75, outlier.shape = 21, outlier.size = 1.5,
               position = position_dodge(0.7), width = 0.6) +
  geom_text(
    data = bmi_tests |>
      mutate(
        phase = factor(Phase,
                       levels = c("Admission\n(≤72 h)",
                                  "Discharge\n(≤48 h)",
                                  "6-month\nfollow-up")),
        label = paste0(fmt_p(p.BH),
                       ifelse(p.BH < 0.05, " *", " ns")),
        y     = max(long_bmi$bmi_imp, na.rm = TRUE) * 1.05
      ),
    aes(x = phase, y = y, label = label),
    inherit.aes = FALSE,
    size = 4, colour = "grey30", fontface = "italic"
  ) +
  scale_fill_manual(values = c("No AP" = "#AECDE8", "AP" = "#2166AC")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(
    title    = "BMI by Antipsychotic Use Across Clinical Phases",
    subtitle = "Wilcoxon rank-sum test (BH-corrected)  |  * = p < 0.05 after correction",
    x = "Clinical phase", y = "Admission BMI (kg/m²)", fill = NULL
  ) +
  theme_bd

print(fig_bmi)

fig_weight <- long_bmi |>
  filter(!is.na(weight_kg_imp), !is.na(ap_use)) |>
  ggplot(aes(x = phase, y = weight_kg_imp, fill = ap_label)) +
  geom_boxplot(alpha = 0.75, outlier.shape = 21, outlier.size = 1.5,
               position = position_dodge(0.7), width = 0.6) +
  geom_text(
    data = weight_tests |>
      mutate(
        phase = factor(Phase,
                       levels = c("Admission\n(≤72 h)",
                                  "Discharge\n(≤48 h)",
                                  "6-month\nfollow-up")),
        label = paste0(fmt_p(p.BH),
                       ifelse(p.BH < 0.05, " *", " ns")),
        y     = max(long_bmi$weight_kg_imp, na.rm = TRUE) * 1.05
      ),
    aes(x = phase, y = y, label = label),
    inherit.aes = FALSE,
    size = 4, colour = "grey30", fontface = "italic"
  ) +
  scale_fill_manual(values = c("No AP" = "#AECDE8", "AP" = "#2166AC")) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(
    title    = "Weight by Antipsychotic Use Across Clinical Phases",
    subtitle = "Wilcoxon rank-sum test (BH-corrected)  |  * = p < 0.05 after correction",
    x = "Clinical phase", y = "Admission weight (kg)", fill = NULL
  ) +
  theme_bd

print(fig_weight)

print(fig_bmi + fig_weight +
        plot_annotation(
          title = "Anthropometric Measures by Antipsychotic Use Across Clinical Phases",
          theme = theme(plot.title = element_text(face = "bold", size = 14))
        ))

tbl_bmi <- long_bmi |>
  filter(!is.na(bmi_imp), !is.na(weight_kg_imp)) |>
  mutate(ap_label = factor(ap_use, labels = c("No AP", "AP"))) |>
  select(phase, ap_label, weight_kg_imp, bmi_imp) |>
  tbl_strata(
    strata   = phase,
    .tbl_fun = ~ .x |>
      tbl_summary(
        by        = ap_label,
        statistic = all_continuous() ~ "{mean} ({sd})",
        label     = list(weight_kg_imp ~ "Weight (kg)",
                         bmi_imp    ~ "BMI (kg/m²)")
      ) |>
      add_p(test = all_continuous() ~ "wilcox.test") |>
      bold_p()
  ) |>
  modify_caption(
    "**Table. Weight and BMI by Antipsychotic Use Across Clinical Phases**"
  )

print(tbl_bmi)
tbl_bmi |> as_flex_table() |>
  invisible()

# 6. Antipsychotic use across time points ----

BDPharm <- BDPharm |>
  mutate(
    any_med_comorbid = as.integer(med_comorbid != "None"),
    
    education_grp = fct_collapse(education,
                                 "None/Primary"       = c("None", "Primary"),
                                 "Secondary/Tertiary" = c("Secondary", "Tertiary"),
                                 "Postgraduate"       = "Postgraduate"
    ),
    
    index_episode_grp = fct_collapse(index_episode,
                                     "Mania/Schizoaffective-Mania" = c("Mania", "Schizoaffective-Mania"),
                                     "Depression"                  = "Depression",
                                     "Mixed"                       = "Mixed"
    )
  )

phase_levels <- c("Admission\n(≤72 h)",
                  "Discharge\n(≤48 h)",
                  "6-month\nfollow-up")

long_full <- BDPharm |>
  select(
    id, index_episode, index_episode_grp, predominant_polarity,
    sex, age, bmi_imp, psyc_comorbid, any_psyc_comorbid, any_med_comorbid,
    mixed_history, polarity_cycling, mania_predominant,
    total_episodes_3yr, n_polarity_types,
    ap_acute, ap_remission, ap_recovery,
    n_psych_acute, n_psych_remission, n_psych_recovery,
    poly_acute, poly_remission, poly_recovery,
    ms_acute, ms_remission, ms_recovery
  ) |>
  pivot_longer(
    cols      = c(ap_acute, ap_remission, ap_recovery),
    names_to  = "phase", values_to = "ap_use"
  ) |>
  mutate(
    phase = factor(phase,
                   levels = c("ap_acute", "ap_remission", "ap_recovery"),
                   labels = phase_levels),
    phase_num = as.integer(phase)
  ) |>
  left_join(
    BDPharm |>
      select(id,
             n_psych_acute, n_psych_remission, n_psych_recovery,
             poly_acute,    poly_remission,    poly_recovery) |>
      pivot_longer(-id, names_to = "v", values_to = "val") |>
      mutate(
        metric = if_else(str_starts(v, "n_psych"), "n_psychotropic", "polypharmacy"),
        phase  = case_when(
          str_ends(v, "acute")     ~ phase_levels[1],
          str_ends(v, "remission") ~ phase_levels[2],
          str_ends(v, "recovery")  ~ phase_levels[3]
        )
      ) |>
      select(-v) |>
      pivot_wider(names_from = metric, values_from = val),
    by = c("id", "phase")
  )

cochran_q <- function(mat) {
  mat <- as.matrix(mat); n <- nrow(mat); k <- ncol(mat)
  L <- rowSums(mat); C <- colSums(mat)
  Q <- ((k - 1) * (k * sum(C^2) - sum(C)^2)) / (k * sum(L) - sum(L^2))
  list(Q = Q, df = k - 1,
       p.value = pchisq(Q, df = k - 1, lower.tail = FALSE))
}

ap_mat <- BDPharm |> select(ap_acute, ap_remission, ap_recovery) |>
  na.omit() |> as.matrix()
cq <- cochran_q(ap_mat)
cat(sprintf(
  "\nCochran's Q — AP use across three phases: Q(%d) = %.3f, p = %.4f\n",
  cq$df, cq$Q, cq$p.value
))

pairs_mc <- list(
  c("ap_acute",    "ap_remission"),
  c("ap_acute",    "ap_recovery"),
  c("ap_remission","ap_recovery")
)

mc_res <- lapply(pairs_mc, function(pr) {
  sub  <- na.omit(BDPharm[, pr])
  test <- mcnemar.test(table(sub[[1]], sub[[2]]), correct = TRUE)
  data.frame(
    Comparison = paste(gsub("ap_","",pr[1]), "vs", gsub("ap_","",pr[2])),
    chi2 = round(test$statistic, 3),
    p.raw = round(test$p.value, 4)
  )
}) |>
  bind_rows() |>
  mutate(p.BH = round(p.adjust(p.raw, "BH"), 4))

cat("\nPairwise McNemar Tests (BH-corrected):\n"); print(mc_res)

add_stat("3.2", "AP use across 3 phases (complete cases)", "Cochran Q",
         cq$Q, cq$df, cq$p.value, n = nrow(ap_mat))
for (i in seq_len(nrow(mc_res))) {
  pr  <- pairs_mc[[i]]; sub <- na.omit(BDPharm[, pr])
  b10 <- sum(sub[[1]] == 1 & sub[[2]] == 0); b01 <- sum(sub[[1]] == 0 & sub[[2]] == 1)
  add_stat("3.2", paste("AP use McNemar:", mc_res$Comparison[i]), "McNemar chi2",
           mc_res$chi2[i], 1, mc_res$p.BH[i],
           paste0("discordant stopped/started = ", b10, "/", b01), n = nrow(sub),
           note = "continuity-corrected; BH-adjusted p")
}

long_ap <- long_full |>
  filter(!is.na(ap_use)) |>
  mutate(phase_f = factor(phase_num, levels = 1:3,
                          labels = c("Admission", "Discharge", "FU6m")),
         age10   = (age - mean(age, na.rm = TRUE)) / 10,
         bmi5    = (bmi_imp - mean(bmi_imp, na.rm = TRUE)) / 5) |>
  filter(!is.na(age10), !is.na(bmi5), !is.na(index_episode_grp)) |>
  arrange(id, phase_num)

gee_ap <- geepack::geeglm(
  ap_use ~ phase_f + age10 + sex + bmi5 + index_episode_grp +
    polarity_cycling + any_psyc_comorbid,
  id = id, data = long_ap, family = binomial("logit"), corstr = "exchangeable")
cat("\n── GEE: AP use across phases (primary) ─────────────────────\n")
print(summary(gee_ap))
gee_tab <- broom::tidy(gee_ap, conf.int = TRUE, exponentiate = TRUE)
print(gee_tab)
for (i in seq_len(nrow(gee_tab))[-1]) add_stat(
  "3.2 / Table 2", paste("GEE AP use:", gee_tab$term[i]), "Wald chi2",
  gee_tab$statistic[i], 1, gee_tab$p.value[i],
  sprintf("OR = %.2f (95%% CI %.2f–%.2f)", gee_tab$estimate[i],
          gee_tab$conf.low[i], gee_tab$conf.high[i]),
  n = length(unique(long_ap$id)), note = "robust SE, exchangeable")
gee_nophase <- update(gee_ap, . ~ . - phase_f)
gee_phase_test <- anova(gee_ap, gee_nophase)
print(gee_phase_test)
add_stat("3.2 / Table 2", "GEE AP use: overall phase effect (adjusted)",
         "Wald chi2", gee_phase_test$X2[1], gee_phase_test$Df[1],
         gee_phase_test$`P(>|Chi|)`[1])
emm_ap <- emmeans(gee_ap, ~ phase_f, type = "response")
cat("\nModel-based AP probability by phase:\n"); print(emm_ap)
print(contrast(emm_ap, "pairwise", adjust = "BH"))

glmm_ap <- glmer(
  ap_use ~ phase_f + age10 + sex + bmi5 + index_episode_grp +
    polarity_cycling + any_psyc_comorbid + (1 | id),
  data = long_ap, family = binomial("logit"), nAGQ = 25,
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
cat("\n── GLMM (nAGQ = 25) sensitivity ────────────────────────────\n")
print(summary(glmm_ap))
print(parameters(glmm_ap, exponentiate = TRUE))
icc_ap <- performance::icc(glmm_ap)
cat("ICC (patient-level, latent scale):",
    if (is.list(icc_ap)) round(icc_ap$ICC_adjusted, 3) else NA, "\n")
se_chk <- sqrt(diag(vcov(glmm_ap)))
if (any(se_chk < 0.01) || any(abs(fixef(glmm_ap) / se_chk) > 50))
  warning("GLMM still degenerate — report the GEE only and say so in the text.")

lmm_np <- lmer(
  n_psychotropic ~ phase_num + age + sex + bmi_imp + index_episode_grp +
    polarity_cycling + any_psyc_comorbid + (1 | id),
  data = long_full |> filter(!is.na(n_psychotropic)),
  REML = FALSE
)
cat("\n── LMM: Psychotropic Count Across Phases ───────────────────────────\n")
summary(lmm_np); print(parameters(lmm_np))
emm_np <- emmeans(lmm_np, ~ phase_num, at = list(phase_num = 1:3))
cat("\nEMMs — psychotropic count by phase:\n"); print(emm_np)
ct_np <- as.data.frame(contrast(emm_np, "pairwise", adjust = "BH"))
print(ct_np)
cf <- summary(lmm_np)$coefficients["phase_num", ]
add_stat("3.3", "LMM psychotropic count: per-phase change", "t", cf["t value"],
         round(cf["df"], 1), cf["Pr(>|t|)"], paste0("B = ", round(cf["Estimate"], 2)))
for (i in seq_len(nrow(ct_np))) add_stat(
  "3.3", paste("Psychotropic count contrast", ct_np$contrast[i]), "t",
  ct_np$t.ratio[i], round(ct_np$df[i], 1), ct_np$p.value[i],
  paste0("diff = ", round(ct_np$estimate[i], 2)), note = "BH-adjusted")
r2_lmm <- performance::r2(lmm_np)
cat(sprintf("\nMarginal R² = %.3f  |  Conditional R² = %.3f\n",
            r2_lmm$R2_marginal, r2_lmm$R2_conditional))

glmm_poly <- glmer(
  polypharmacy ~ phase_num + age + sex + bmi_imp + index_episode_grp +
    polarity_cycling + any_psyc_comorbid + (1 | id),
  data    = long_full |> filter(!is.na(polypharmacy)),
  family  = binomial("logit"),
  control = glmerControl(optimizer = "bobyqa",
                         optCtrl  = list(maxfun = 2e5))
)
cat("\n── GLMM: Polypharmacy Across Phases ────────────────────────────────\n")
summary(glmm_poly); print(parameters(glmm_poly, exponentiate = TRUE))
emm_poly <- emmeans(glmm_poly, ~ phase_num, at = list(phase_num = 1:3),
                    type = "response")
cat("\nEMMs — polypharmacy by phase:\n"); print(emm_poly)
print(contrast(emm_poly, "pairwise", adjust = "BH"))

# 7. Antipsychotic use at 6-month follow-up ----

dat_persist <- BDPharm |> filter(!is.na(persistent_ap))
tab_persist <- table(admission = dat_persist$ap_acute,
                     six_months = dat_persist$persistent_ap)
cat("\nAdmission AP x AP at 6 months (complete cases):\n"); print(tab_persist)
fe_persist <- fisher.test(tab_persist)
print(fe_persist)
add_stat("3.5", "AP at admission vs AP at 6 months", "Fisher exact", NA, NA,
         fe_persist$p.value,
         sprintf("%d/%d on AP at admission still on AP; %d/%d not on AP at admission started",
                 tab_persist["1", "1"], sum(tab_persist["1", ]),
                 tab_persist["0", "1"], sum(tab_persist["0", ])),
         n = sum(tab_persist))

f_persist <- persistent_ap ~
  age + sex + bmi_imp + education_grp + marital + setting + facility +
  index_episode_grp +
  n_ep_mania + n_ep_depression + n_ep_mixed +
  polarity_cycling + any_psyc_comorbid + any_med_comorbid +
  ap_acute + ms_acute + n_psych_acute
dat_persist_m <- BDPharm |> filter(!is.na(persistent_ap)) |>
  select(all_of(all.vars(f_persist))) |> na.omit()
cat("Events (no AP at 6 months):", sum(dat_persist_m$persistent_ap == 0),
    "of", nrow(dat_persist_m), "\n")
logit_persist <- logistf::logistf(f_persist, data = dat_persist_m,
                                  control = logistf::logistf.control(maxit = 500),
                                  plcontrol = logistf::logistpl.control(maxit = 500))
cat("\n── Firth logistic regression: AP use at 6-month follow-up ──────────\n")
print(summary(logit_persist))
or_tab <- exp(cbind(OR = coef(logit_persist), `2.5 %` = logit_persist$ci.lower,
                    `97.5 %` = logit_persist$ci.upper))
print(round(or_tab, 3))
for (tm in names(coef(logit_persist))[-1]) add_stat(
  "3.5", paste("AP at 6 months (Firth):", tm), "penalised LR chi2",
  qchisq(1 - logit_persist$prob[tm], 1), 1, logit_persist$prob[tm],
  sprintf("OR = %.2f (95%% CI %.2f–%.2f)", or_tab[tm, 1], or_tab[tm, 2],
          or_tab[tm, 3]), n = nrow(dat_persist_m))

# 8. High-intensity treatment at 6-month follow-up ----

f_hd <- high_dose_6m ~
    age + sex + bmi_imp + education_grp + setting + facility +
    index_episode_grp +
    n_ep_mania + n_ep_depression + n_ep_mixed +
    polarity_cycling + any_psyc_comorbid + any_med_comorbid +
    ap_acute + ms_acute + n_psych_acute
dat_hd <- BDPharm |> filter(!is.na(high_dose_6m)) |>
  select(all_of(all.vars(f_hd))) |> na.omit()
logit_hd <- logistf::logistf(f_hd, data = dat_hd)
cat("\n── Firth logistic regression: high-intensity treatment at 6 months ─\n")
print(summary(logit_hd))
or_hd <- exp(cbind(OR = coef(logit_hd), `2.5 %` = logit_hd$ci.lower,
                   `97.5 %` = logit_hd$ci.upper))
print(round(or_hd, 3))
for (tm in names(coef(logit_hd))[-1]) add_stat(
  "3.5", paste("High-intensity (>=3 psychotropics, Firth):", tm),
  "penalised LR chi2", qchisq(1 - logit_hd$prob[tm], 1), 1, logit_hd$prob[tm],
  sprintf("OR = %.2f (95%% CI %.2f–%.2f)", or_hd[tm, 1], or_hd[tm, 2],
          or_hd[tm, 3]), n = nrow(dat_hd))

make_forest <- function(or_mat) {
x_hi <- max(30, 2 * max(or_mat[-1, 1], na.rm = TRUE))
or_df <- as.data.frame(or_mat) |>
  rownames_to_column("term") |>
  filter(
    term != "(Intercept)",
    !is.na(OR),
    !is.na(`2.5 %`),
    !is.na(`97.5 %`),
  ) |>
  rename(OR = OR, lower = `2.5 %`, upper = `97.5 %`) |>
  mutate(
    lower_plot = pmax(lower, 0.1),
    upper_plot = pmin(upper, x_hi / 1.3),
    arrow_right = upper > x_hi / 1.3,
    sig   = ifelse(lower > 1 | upper < 1, "p < 0.05", "p ≥ 0.05"),
    label = dplyr::recode(term,
                          "age"                         = "Age (per year)",
                          "sexFemale"                   = "Sex: Female",
                          "bmi_imp"                     = "BMI (per kg/m²)",
                          "education_grpSecondary/Tertiary" = "Education: secondary/tertiary",
                          "education_grpPostgraduate"   = "Education: postgraduate",
                          "maritalMarried"              = "Marital: Married",
                          "maritalSeparated/Divorced"   = "Marital: Separated/Divorced",
                          "maritalWidowed"              = "Marital: Widowed",
                          "maritalCohabiting"           = "Marital: Cohabiting",
                          "settingRural"                = "Setting: Rural",
                          "facilityStandalone facility" = "Facility: Standalone",
                          "index_episode_grpDepression" = "Index episode: depression",
                          "index_episode_grpMixed"      = "Index episode: mixed",
                          "n_ep_mania"                  = "Manic episodes (3 years)",
                          "n_ep_depression"             = "Depressive episodes (3 years)",
                          "n_ep_mixed"                  = "Mixed episodes (3 years)",
                          "polarity_cycling"            = "Polarity cycling (≥2 types, 3 years)",
                          "any_psyc_comorbid"           = "Any psychiatric comorbidity",
                          "any_med_comorbid"            = "Any medical comorbidity",
                          "ap_acute"                    = "AP at admission",
                          "ms_acute"                    = "Mood stabiliser at admission",
                          "n_psych_acute"               = "Psychotropic count at admission",
                          "poly_acute"                  = "Polypharmacy (≥3) at admission",
                          .default = term
    )
  )

fig_forest <- ggplot(or_df,
                     aes(x = OR, y = reorder(label, OR), colour = sig)) +
  geom_vline(xintercept = 1, linetype = "dashed",
             colour = "grey40", linewidth = 0.8) +
  geom_errorbar(aes(xmin = lower_plot, xmax = upper_plot),
                width = 0.35, linewidth = 0.85, orientation = "y") +
  geom_point(size = 3.5, shape = 18) +
  geom_segment(
    data = . %>% filter(arrow_right),
    aes(x = upper_plot, xend = upper_plot * 1.12,
        y = reorder(label, OR), yend = reorder(label, OR)),
    arrow = arrow(length = unit(0.18, "cm")),
    linewidth = 0.8
  ) +
  scale_x_log10(
    breaks = c(0.1, 0.25, 0.5, 1, 2, 5, 10, 20, 50, 100),
    labels = c("0.1", "0.25", "0.5", "1", "2", "5", "10", "20", "50", "100"),
    limits = c(0.1, x_hi)
  ) +
  scale_colour_manual(
    values = c("p < 0.05" = "#C0392B", "p ≥ 0.05" = "#2980B9")
  ) +
  labs(x = "Odds ratio (log scale)", y = NULL, colour = NULL) +
  theme_pub +
  theme(panel.grid.major.y = element_line(colour = "grey93"),
        plot.margin = margin(10, 25, 10, 10))
fig_forest
}
fig_forest    <- make_forest(or_tab)
fig_forest_hd <- make_forest(or_hd)
save_fig(fig_forest,    "Fig3_forest_AP_6months.png",        width = 17, height = 16)
save_fig(fig_forest_hd, "FigS1_forest_high_intensity.png",  width = 17, height = 14)
print(fig_forest); print(fig_forest_hd)

# 9. Psychotropic count at 6-month follow-up ----

nb_rec <- glm(
  n_psych_recovery ~
    age + sex + bmi_imp + index_episode_grp +
    n_ep_mania + n_ep_depression + n_ep_mixed +
    polarity_cycling + any_psyc_comorbid + any_med_comorbid +
    ap_acute + ms_acute + n_psych_acute,
  data = BDPharm |> filter(!is.na(n_psych_recovery)), family = poisson
)
cat("Dispersion (Pearson chi2 / df):",
    round(sum(residuals(nb_rec, "pearson")^2) / df.residual(nb_rec), 2), "\n")
cat("\n── Poisson regression: Psychotropic Count at 6 months ──────────────\n")
summary(nb_rec)
irr <- exp(cbind(IRR = coef(nb_rec), confint(nb_rec)))
cat("\nIRR (95% CI):\n"); print(round(irr, 3))
z_nb <- summary(nb_rec)$coefficients
for (tm in rownames(z_nb)[-1]) add_stat(
  "3.5", paste("Psychotropic count at 6 months (Poisson):", tm), "z",
  z_nb[tm, "z value"], NA, z_nb[tm, "Pr(>|z|)"],
  sprintf("IRR = %.2f (95%% CI %.2f–%.2f)", irr[tm, 1], irr[tm, 2], irr[tm, 3]),
  n = nobs(nb_rec))

# 10. Index episode and predominant polarity ----

desc_ie <- long_ap |>
  group_by(index_episode_grp, phase_f) |>
  summarise(n = n(), k = sum(ap_use), .groups = "drop") |>
  mutate(pct = 100 * k / n,
         lo = 100 * mapply(function(a, b) binom.test(a, b)$conf.int[1], k, n),
         hi = 100 * mapply(function(a, b) binom.test(a, b)$conf.int[2], k, n))
print(desc_ie)

fisher_ie <- purrr::map_dfr(c("acute", "remission", "recovery"), function(ph) {
  v  <- BDPharm[[paste0("ap_", ph)]]
  ft <- fisher.test(table(BDPharm$index_episode_grp, v))
  data.frame(Phase = ph, n = sum(!is.na(v)), p.value = ft$p.value)
})
print(fisher_ie)
for (i in seq_len(nrow(fisher_ie))) add_stat(
  "3.4", paste("AP use by index episode —", fisher_ie$Phase[i]), "Fisher exact",
  NA, NA, fisher_ie$p.value[i], n = fisher_ie$n[i])

ie_mc <- purrr::map_dfr(levels(BDPharm$index_episode_grp), function(g) {
  d <- BDPharm |> filter(index_episode_grp == g)
  purrr::map_dfr(c("remission", "recovery"), function(ph) {
    sub <- na.omit(d[, c("ap_acute", paste0("ap_", ph))])
    b <- sum(sub[[1]] == 1 & sub[[2]] == 0); c <- sum(sub[[1]] == 0 & sub[[2]] == 1)
    p <- if (b + c == 0) 1 else binom.test(b, b + c)$p.value
    data.frame(index_episode = g, comparison = paste("admission vs", ph),
               n = nrow(sub), stopped = b, started = c, p = p)
  })
}) |> mutate(p.BH = p.adjust(p, "BH"))
print(ie_mc)
for (i in seq_len(nrow(ie_mc))) add_stat(
  "3.4", paste("AP change within", ie_mc$index_episode[i], "-", ie_mc$comparison[i]),
  "exact McNemar (stopped/started)", NA, NA, ie_mc$p.BH[i],
  paste0(ie_mc$stopped[i], "/", ie_mc$started[i]), n = ie_mc$n[i], note = "BH-adjusted")

cat("\n── AP persistence at recovery by predominant polarity (3-yr history) ─\n")
print(table(BDPharm$predominant_polarity, BDPharm$persistent_ap, useNA = "ifany"))
chisq_pp <- chisq.test(table(BDPharm$predominant_polarity, BDPharm$persistent_ap))
cat(sprintf("Chi-square: χ²(%d) = %.3f, p = %.4f\n",
            chisq_pp$parameter, chisq_pp$statistic, chisq_pp$p.value))
add_stat("3.2", "Predominant polarity vs persistent AP", "chi2",
         chisq_pp$statistic, chisq_pp$parameter, chisq_pp$p.value)

chi_cyc <- chisq.test(table(BDPharm$polarity_cycling, BDPharm$persistent_ap))
crv <- sqrt(chi_cyc$statistic /
              (sum(!is.na(BDPharm$polarity_cycling) & !is.na(BDPharm$persistent_ap)) *
                 (min(dim(table(BDPharm$polarity_cycling, BDPharm$persistent_ap))) - 1)))
cat(sprintf(
  "\nPolarity cycling vs Persistent AP: χ²(%d) = %.3f, p = %.4f, V = %.3f\n",
  chi_cyc$parameter, chi_cyc$statistic, chi_cyc$p.value, crv
))
add_stat("3.2", "Polarity cycling vs persistent AP", "chi2", chi_cyc$statistic,
         chi_cyc$parameter, chi_cyc$p.value, paste0("Cramer V = ", round(crv, 3)))

for (v in c("n_ep_mania", "n_ep_depression", "n_ep_mixed", "n_ep_hypomania")) {
  d  <- BDPharm |> filter(!is.na(persistent_ap))
  wt <- wilcox.test(d[[v]] ~ d$persistent_ap, exact = FALSE)
  m  <- tapply(d[[v]], d$persistent_ap, mean)
  md <- tapply(d[[v]], d$persistent_ap, median)
  cat(sprintf("%-16s no-AP mean %.2f (median %g) | AP mean %.2f (median %g) | W = %.0f, p = %.4f\n",
              v, m["0"], md["0"], m["1"], md["1"], wt$statistic, wt$p.value))
  add_stat("3.2", paste("3-yr", v, "by persistent AP"), "W", wt$statistic, NA,
           wt$p.value, sprintf("mean no-AP %.2f vs AP %.2f", m["0"], m["1"]),
           n = nrow(d))
}

kw_res <- purrr::map_dfr(
  list(list(v="n_psych_acute","Acute"),
       list(v="n_psych_remission","Remission"),
       list(v="n_psych_recovery","Recovery")),
  function(tp) {
    sub <- BDPharm |> filter(!is.na(.data[[tp[[1]]]])) |>
      filter(!is.na(predominant_polarity))
    kt  <- kruskal.test(as.formula(paste(tp[[1]],"~ predominant_polarity")),
                        data = sub)
    data.frame(Phase = tp[[2]], chi2 = round(kt$statistic,3),
               df = kt$parameter, p.value = round(kt$p.value,4))
  }
)
cat("\nKruskal–Wallis — Psychotropic count by predominant polarity:\n")
print(kw_res)
for (i in seq_len(nrow(kw_res))) add_stat(
  "3.4", paste("Psychotropic count by predominant polarity —", kw_res$Phase[i]),
  "Kruskal–Wallis H", kw_res$chi2[i], kw_res$df[i], kw_res$p.value[i])

cat("\n── Mixed episode history: AP persistence & polypharmacy ────────────\n")
cat("AP at recovery by mixed history:\n")
print(tapply(BDPharm$persistent_ap, BDPharm$mixed_history, mean, na.rm = TRUE))
chi_mh <- chisq.test(table(BDPharm$mixed_history, BDPharm$persistent_ap))
cat(sprintf("χ²(%d) = %.3f, p = %.4f\n",
            chi_mh$parameter, chi_mh$statistic, chi_mh$p.value))

# 11. Mood stabiliser co-prescription ----

ms_mat <- BDPharm |> select(ms_acute, ms_remission, ms_recovery) |>
  na.omit() |> as.matrix()
cq_ms <- cochran_q(ms_mat)
cat(sprintf(
  "\nCochran's Q — MS use: Q(%d) = %.3f, p = %.4f\n",
  cq_ms$df, cq_ms$Q, cq_ms$p.value
))

mc_ms <- mcnemar.test(table(BDPharm$ms_acute, BDPharm$ms_recovery), correct = TRUE)
cat(sprintf("McNemar (MS: Acute vs Recovery): χ² = %.3f, p = %.4f\n",
            mc_ms$statistic, mc_ms$p.value))
add_stat("3.6", "Mood stabiliser use across 3 phases", "Cochran Q", cq_ms$Q,
         cq_ms$df, cq_ms$p.value, n = nrow(ms_mat))
add_stat("3.6", "Mood stabiliser use admission vs 6-month FU", "McNemar chi2",
         mc_ms$statistic, 1, mc_ms$p.value)

cat("\nAP + MS combination rates:\n")
print(BDPharm |> summarise(
  Acute     = mean(ap_ms_combo_acute,     na.rm = TRUE),
  Remission = mean(ap_ms_combo_remission, na.rm = TRUE),
  Recovery  = mean(ap_ms_combo_recovery,  na.rm = TRUE)
))

# 12. Sensitivity and supplementary analyses ----

cat("\n── Mixed history subgroup: AP prevalence at each phase ─────────────\n")
BDPharm |>
  group_by(mixed_history) |>
  summarise(
    n          = n(),
    AP_acute   = mean(ap_acute,     na.rm = TRUE),
    AP_remiss  = mean(ap_remission, na.rm = TRUE),
    AP_recov   = mean(ap_recovery,  na.rm = TRUE),
    .groups = "drop"
  ) |> print()

cat("\n── Polarity cycling subgroup: polypharmacy rates ───────────────────\n")
BDPharm |>
  group_by(polarity_cycling) |>
  summarise(
    n          = n(),
    Poly_acute = mean(poly_acute,     na.rm = TRUE),
    Poly_remiss= mean(poly_remission, na.rm = TRUE),
    Poly_recov = mean(poly_recovery,  na.rm = TRUE),
    .groups = "drop"
  ) |> print()

glmm_site <- glmer(
  high_dose_6m ~
    facility + n_psych_acute + ms_acute + ap_acute + any_psyc_comorbid +
    (1 | site),
  data    = BDPharm |> filter(!is.na(high_dose_6m), !is.na(site)),
  family  = binomial("logit"),
  control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)
cat("\n── Site-level ICC (clustering robustness check) ────────────────────\n")
icc_site <- performance::icc(glmm_site)
print(icc_site)
print(parameters(glmm_site, exponentiate = TRUE))
add_stat("3.6", "Site-level ICC for high-intensity treatment (adjusted, latent scale)",
         "ICC", if (is.list(icc_site)) icc_site$ICC_adjusted else NA, NA, NA,
         note = "10 sites")

sens <- BDPharm |>
  transmute(
    ac   = ap_acute,
    re_0 = ifelse(recorded_remission == 1, ap_remission, 0L),
    fu_0 = ifelse(recorded_recovery  == 1, ap_recovery,  0L),
    re_m = ifelse(recorded_remission == 1, ap_remission, NA),
    fu_m = ifelse(recorded_recovery  == 1, ap_recovery,  NA))
sens_tab <- tibble::tibble(
  scenario    = c("Blank = no prescription (primary)", "Blank = missing record (sensitivity)"),
  admission   = 100 * mean(sens$ac),
  discharge   = 100 * c(mean(sens$re_0), mean(sens$re_m, na.rm = TRUE)),
  fu6m        = 100 * c(mean(sens$fu_0), mean(sens$fu_m, na.rm = TRUE)),
  n_discharge = c(nrow(sens), sum(!is.na(sens$re_m))),
  n_fu6m      = c(nrow(sens), sum(!is.na(sens$fu_m))))
cat("\n── AP prevalence (%) under the two codings of blank time points ─\n")
print(sens_tab)
q_m <- cochran_q(na.omit(as.matrix(sens[, c("ac", "re_m", "fu_m")])))
add_stat("12D", "AP Cochran Q — sensitivity: blank = missing", "Cochran Q",
         q_m$Q, q_m$df, q_m$p.value, n = nrow(na.omit(sens[, c("ac", "re_m", "fu_m")])))

cat("\n── Antipsychotic polypharmacy (>=2 concurrent APs) ─────────────────\n")
appoly <- BDPharm |> summarise(
  across(c(n_ap_acute, n_ap_remission, n_ap_recovery),
         list(mean = ~ mean(.x, na.rm = TRUE))),
  across(c(ap_poly_acute, ap_poly_remission, ap_poly_recovery),
         list(n = ~ sum(.x, na.rm = TRUE), pct = ~ 100 * mean(.x, na.rm = TRUE))))
print(t(appoly))
for (ph in c("acute", "remission", "recovery")) {
  u <- BDPharm[[paste0("ap_", ph)]] == 1 & !is.na(BDPharm[[paste0("ap_", ph)]])
  cat(sprintf("  %-9s: %d/%d AP users on >=2 APs (%.1f%%)\n", ph,
              sum(BDPharm[[paste0("ap_poly_", ph)]][u]), sum(u),
              100 * mean(BDPharm[[paste0("ap_poly_", ph)]][u])))
}
apm <- BDPharm |> select(ap_poly_acute, ap_poly_remission, ap_poly_recovery) |>
  na.omit() |> as.matrix()
cq_appoly <- cochran_q(apm)
add_stat("3.3", "AP polypharmacy (>=2 APs) across 3 phases", "Cochran Q",
         cq_appoly$Q, cq_appoly$df, cq_appoly$p.value, n = nrow(apm))
for (pr in list(c("ap_poly_acute", "ap_poly_remission"),
                c("ap_poly_acute", "ap_poly_recovery"),
                c("ap_poly_remission", "ap_poly_recovery"))) {
  sub <- na.omit(BDPharm[, pr])
  t1 <- mcnemar.test(table(factor(sub[[1]], 0:1), factor(sub[[2]], 0:1)))
  add_stat("3.3", paste("AP polypharmacy McNemar:", pr[1], "vs", pr[2]),
           "McNemar chi2", t1$statistic, 1, t1$p.value, n = nrow(sub),
           note = "apply BH across the 3 comparisons")
}

# 13. Summary tables ----

tbl2 <- BDPharm |>
  filter(!is.na(index_episode)) |>
  select(index_episode,
         ap_acute, ap_remission, ap_recovery,
         poly_acute, poly_remission, poly_recovery) |>
  tbl_summary(
    by        = index_episode,
    statistic = all_categorical() ~ "{n} ({p}%)",
    label = list(
      ap_acute       ~ "AP — Acute phase",
      ap_remission   ~ "AP — Remission phase",
      ap_recovery    ~ "AP — Recovery phase",
      poly_acute     ~ "Polypharmacy ≥3 — Acute",
      poly_remission ~ "Polypharmacy ≥3 — Remission",
      poly_recovery  ~ "Polypharmacy ≥3 — Recovery"
    )
  ) |>
  add_p(test = all_categorical() ~ "chisq.test") |>
  add_overall() |> bold_p() |>
  modify_caption("**Table 2. AP Use & Polypharmacy by Index Episode Across Phases**")
print(tbl2)

tbl3 <- BDPharm |>
  filter(!is.na(predominant_polarity)) |>
  select(predominant_polarity,
         ms_acute, ms_remission, ms_recovery,
         ap_ms_combo_acute, ap_ms_combo_remission, ap_ms_combo_recovery) |>
  tbl_summary(
    by        = predominant_polarity,
    statistic = all_categorical() ~ "{n} ({p}%)",
    label = list(
      ms_acute               ~ "MS — Acute",
      ms_remission           ~ "MS — Remission",
      ms_recovery            ~ "MS — Recovery",
      ap_ms_combo_acute      ~ "AP + MS — Acute",
      ap_ms_combo_remission  ~ "AP + MS — Remission",
      ap_ms_combo_recovery   ~ "AP + MS — Recovery"
    )
  ) |>
  add_p(test = all_categorical() ~ "chisq.test") |>
  add_overall() |> bold_p() |>
  modify_caption(
    "**Table 3. MS Co-prescription by Predominant Polarity (3-Year History)**"
  )
print(tbl3)

tbl4 <- BDPharm |>
  filter(!is.na(persistent_ap)) |>
  mutate(
    persistent_ap = factor(persistent_ap,
                           labels = c("No persistent AP", "Persistent AP"))
  ) |>
  select(persistent_ap,
         n_ep_mania, n_ep_depression, n_ep_mixed, n_ep_hypomania,
         total_episodes_3yr, n_polarity_types, polarity_cycling,
         mixed_history, predominant_polarity) |>
  tbl_summary(
    by        = persistent_ap,
    statistic = list(
      all_continuous()  ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    label = list(
      n_ep_mania           ~ "Manic episodes — 3-year count",
      n_ep_depression      ~ "Depressive episodes — 3-year count",
      n_ep_mixed           ~ "Mixed episodes — 3-year count",
      n_ep_hypomania       ~ "Hypomanic episodes — 3-year count",
      total_episodes_3yr   ~ "Total episodes — 3 years",
      n_polarity_types     ~ "Distinct polarity types (n)",
      polarity_cycling     ~ "Polarity cycling (≥2 types)",
      mixed_history        ~ "Any mixed episode history",
      predominant_polarity ~ "Predominant polarity"
    )
  ) |>
  add_p(test = list(
    all_continuous()  ~ "wilcox.test",
    all_categorical() ~ "chisq.test"
  )) |>
  add_overall() |>
  bold_p() |>
  modify_caption(
    "**Table 4. Three-Year Polarity Episode Burden by Persistent AP Use at Recovery**"
  )

print(tbl4)

# 14. Annotated exploratory figures ----


ap_prev <- long_full |>
  group_by(phase) |>
  summarise(prev = mean(ap_use, na.rm = TRUE),
            se   = sd(ap_use, na.rm = TRUE) / sqrt(sum(!is.na(ap_use))),
            .groups = "drop") |>
  mutate(
    lower = prev - 1.96 * se,
    upper = pmin(prev + 1.96 * se, 1),
    phase = factor(phase, levels = c(
      "Admission\n(≤72 h)",
      "Discharge\n(≤48 h)",
      "6-month\nfollow-up"
    ))
  )

p_ac_re <- mc_res$p.BH[mc_res$Comparison == "acute vs remission"]
p_ac_rc <- mc_res$p.BH[mc_res$Comparison == "acute vs recovery"]
p_re_rc <- mc_res$p.BH[mc_res$Comparison == "remission vs recovery"]

fig1 <- ggplot(ap_prev, aes(x = phase, y = prev, fill = phase)) +
  geom_col(width = 0.55, alpha = 0.88) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.15) +
  geom_text(aes(label = paste0(round(prev * 100, 1), "%")),
            vjust = -1.9, size = 6, fontface = "bold") +
  annotate("text", x = 0.6, y = 1.15,
           label = paste0("Cochran's Q: ", fmt_p(cq$p.value)),
           size = 5, hjust = 0, colour = "grey30") +
  annotate("segment", x = 1, xend = 2, y = 1.02, yend = 1.02, linewidth = 0.5) +
  annotate("segment", x = 1, xend = 1, y = 1.00, yend = 1.02, linewidth = 0.5) +
  annotate("segment", x = 2, xend = 2, y = 1.00, yend = 1.02, linewidth = 0.5) +
  annotate("text", x = 1.5, y = 1.035,
           label = sig_stars(p_ac_re), size = 4.5, fontface = "bold") +
  annotate("segment", x = 2, xend = 3, y = 1.06, yend = 1.06, linewidth = 0.5) +
  annotate("segment", x = 2, xend = 2, y = 1.04, yend = 1.06, linewidth = 0.5) +
  annotate("segment", x = 3, xend = 3, y = 1.04, yend = 1.06, linewidth = 0.5) +
  annotate("text", x = 2.5, y = 1.075,
           label = sig_stars(p_re_rc), size = 4.5, fontface = "bold") +
  annotate("segment", x = 1, xend = 3, y = 1.10, yend = 1.10, linewidth = 0.5) +
  annotate("segment", x = 1, xend = 1, y = 1.08, yend = 1.10, linewidth = 0.5) +
  annotate("segment", x = 3, xend = 3, y = 1.08, yend = 1.10, linewidth = 0.5) +
  annotate("text", x = 2, y = 1.115,
           label = sig_stars(p_ac_rc), size = 4.5, fontface = "bold") +
  scale_fill_manual(values = pal_phase) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1.22)) +
  labs(title    = "Figure 1. Antipsychotic Use Across Clinical Phases",
       subtitle = "Proportion ± 95% CI  |  *p<0.05  **p<0.01  ***p<0.001  ns=not significant (BH-corrected)",
       x = NULL, y = "Proportion receiving APs", fill = "Phase") +
  theme_bd
print(fig1)

fig2_dat <- long_full |>
  filter(!is.na(index_episode)) |>
  group_by(phase, index_episode) |>
  summarise(prop = mean(ap_use, na.rm = TRUE), .groups = "drop") |>
  mutate(phase = factor(phase, levels = c(
    "Admission\n(≤72 h)",
    "Discharge\n(≤48 h)",
    "6-month\nfollow-up"
  )))

fig2 <- ggplot(fig2_dat,
               aes(x = phase, y = prop,
                   group = index_episode, colour = index_episode)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  annotate("text", x = 1:3, y = 0.05,
           label = paste0("Fisher: ", fmt_p(fisher_ie$p.value)),
           size = 4, colour = "grey30", fontface = "italic") +
  scale_colour_brewer(palette = "Dark2") +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1.05)) +
  labs(title    = "Figure 2. AP Use Trajectories by Index Episode Polarity",
       subtitle = "Proportion receiving APs: Acute → Remission → Recovery",
       x = "Clinical phase", y = "Proportion receiving APs",
       colour = "Index episode") +
  theme_bd
print(fig2)

fig3_dat <- BDPharm |>
  filter(!is.na(predominant_polarity)) |>
  select(predominant_polarity,
         n_psych_acute, n_psych_remission, n_psych_recovery) |>
  pivot_longer(-predominant_polarity, names_to = "phase", values_to = "n") |>
  mutate(phase = factor(phase,
                        levels = c("n_psych_acute", "n_psych_remission",
                                   "n_psych_recovery"),
                        labels = c("Admission\n(≤72 h)",
                                   "Discharge\n(≤48 h)",
                                   "6-month\nfollow-up"))) |>
  group_by(predominant_polarity, phase) |>
  summarise(mn = mean(n, na.rm = TRUE),
            se = sd(n, na.rm = TRUE) / sqrt(sum(!is.na(n))),
            .groups = "drop")

kw_annot <- kw_res |>
  mutate(
    phase = factor(Phase,
                   levels = c("Acute", "Remission", "Recovery"),
                   labels = c("Admission\n(≤72 h)",
                              "Discharge\n(≤48 h)",
                              "6-month\nfollow-up")),
    label = paste0("KW: ", fmt_p(p.value)),
    y_pos = max(fig3_dat$mn + 1.96 * fig3_dat$se, na.rm = TRUE) * 1.05
  )

fig3 <- ggplot(fig3_dat,
               aes(x = phase, y = mn,
                   group = predominant_polarity,
                   colour = predominant_polarity)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 3.5) +
  geom_errorbar(aes(ymin = mn - 1.96 * se, ymax = mn + 1.96 * se),
                width = 0.12) +
  geom_text(data = kw_annot,
            aes(x = phase, y = y_pos, label = label),
            inherit.aes = FALSE,
            size = 5, colour = "grey30", fontface = "italic") +
  scale_colour_brewer(palette = "Set1") +
  labs(title    = "Figure 3. Psychotropic Count by Predominant Polarity (3-Year History)",
       subtitle = "Mean ± 95% CI  |  KW = Kruskal-Wallis test across polarity groups",
       x = "Clinical phase", y = "Mean psychotropic drug count",
       colour = "Predominant polarity\n(3-year history)") +
  theme_bd
print(fig3)

poly_contrasts <- contrast(emm_poly, "pairwise", adjust = "BH") |>
  as.data.frame()

get_poly_p <- function(a, b) {
  row <- poly_contrasts |>
    filter(str_detect(contrast, as.character(a)) &
             str_detect(contrast, as.character(b)))
  if (nrow(row) == 0) return(1)
  row$p.value[1]
}

p_poly_12 <- poly_contrasts$p.value[1]
p_poly_13 <- poly_contrasts$p.value[2]
p_poly_23 <- poly_contrasts$p.value[3]

cq_poly_mat <- BDPharm |>
  select(poly_acute, poly_remission, poly_recovery) |>
  na.omit() |> as.matrix()
cq_poly <- cochran_q(cq_poly_mat)

poly_prev <- long_full |>
  group_by(phase) |>
  summarise(rate = mean(polypharmacy, na.rm = TRUE),
            se   = sd(polypharmacy, na.rm = TRUE) /
              sqrt(sum(!is.na(polypharmacy))),
            .groups = "drop") |>
  mutate(
    lower = rate - 1.96 * se,
    upper = pmin(rate + 1.96 * se, 1),
    phase = factor(phase, levels = c(
      "Admission\n(≤72 h)",
      "Discharge\n(≤48 h)",
      "6-month\nfollow-up"
    ))
  )

fig4 <- ggplot(poly_prev, aes(x = phase, y = rate, fill = phase)) +
  geom_col(width = 0.55, alpha = 0.88) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.15) +
  geom_text(aes(label = paste0(round(rate * 100, 1), "%")),
            vjust = -1.9, size = 6, fontface = "bold") +
  annotate("text", x = 0.6, y = 1.15,
           label = paste0("Cochran's Q: ", fmt_p(cq_poly$p.value)),
           size = 5, hjust = 0, colour = "grey30") +
  annotate("segment", x = 1, xend = 2, y = 1.02, yend = 1.02, linewidth = 0.5) +
  annotate("segment", x = 1, xend = 1, y = 1.00, yend = 1.02, linewidth = 0.5) +
  annotate("segment", x = 2, xend = 2, y = 1.00, yend = 1.02, linewidth = 0.5) +
  annotate("text", x = 1.5, y = 1.035,
           label = sig_stars(p_poly_12), size = 4.5, fontface = "bold") +
  annotate("segment", x = 2, xend = 3, y = 1.06, yend = 1.06, linewidth = 0.5) +
  annotate("segment", x = 2, xend = 2, y = 1.04, yend = 1.06, linewidth = 0.5) +
  annotate("segment", x = 3, xend = 3, y = 1.04, yend = 1.06, linewidth = 0.5) +
  annotate("text", x = 2.5, y = 1.075,
           label = sig_stars(p_poly_23), size = 4.5, fontface = "bold") +
  annotate("segment", x = 1, xend = 3, y = 1.10, yend = 1.10, linewidth = 0.5) +
  annotate("segment", x = 1, xend = 1, y = 1.08, yend = 1.10, linewidth = 0.5) +
  annotate("segment", x = 3, xend = 3, y = 1.08, yend = 1.10, linewidth = 0.5) +
  annotate("text", x = 2, y = 1.115,
           label = sig_stars(p_poly_13), size = 4.5, fontface = "bold") +
  scale_fill_manual(values = pal_phase) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1.22)) +
  labs(title    = "Figure 4. Polypharmacy (≥3 Agents) Across Clinical Phases",
       subtitle = "Proportion ± 95% CI  |  *p<0.05  **p<0.01  ***p<0.001  ns=not significant (BH-corrected)",
       x = NULL, y = "Polypharmacy rate", fill = "Phase") +
  theme_bd
print(fig4)

fig5_dat <- BDPharm |>
  filter(!is.na(persistent_ap)) |>
  select(persistent_ap, n_ep_mania, n_ep_depression,
         n_ep_mixed, n_ep_hypomania) |>
  pivot_longer(-persistent_ap,
               names_to  = "polarity",
               values_to = "n_episodes") |>
  mutate(polarity = dplyr::recode(polarity,
                                  "n_ep_mania"      = "Mania",
                                  "n_ep_depression" = "Depression",
                                  "n_ep_mixed"      = "Mixed",
                                  "n_ep_hypomania"  = "Hypomania"
  ))

wilcox_annot <- fig5_dat |>
  group_by(polarity) |>
  summarise(
    p.value = wilcox.test(n_episodes ~ persistent_ap,
                          exact = FALSE)$p.value,
    y_pos   = max(n_episodes, na.rm = TRUE) * 1.1,
    .groups = "drop"
  ) |>
  mutate(
    label     = fmt_p(p.value),
    stars     = sig_stars(p.value),
    x_pos     = 1.5,
    ap_group  = "No persistent AP"
  )

fig5 <- ggplot(fig5_dat,
               aes(x = factor(persistent_ap,
                              labels = c("No persistent AP", "Persistent AP")),
                   y = n_episodes, fill = polarity)) +
  geom_boxplot(alpha = 0.75, outlier.shape = 21, outlier.size = 1.5) +
  geom_segment(data = wilcox_annot,
               aes(x = 1, xend = 2,
                   y = y_pos, yend = y_pos),
               inherit.aes = FALSE,
               linewidth = 0.5, colour = "black") +
  geom_segment(data = wilcox_annot,
               aes(x = 1, xend = 1,
                   y = y_pos * 0.95, yend = y_pos),
               inherit.aes = FALSE,
               linewidth = 0.5, colour = "black") +
  geom_segment(data = wilcox_annot,
               aes(x = 2, xend = 2,
                   y = y_pos * 0.97, yend = y_pos),
               inherit.aes = FALSE,
               linewidth = 0.5, colour = "black") +
  geom_text(data = wilcox_annot,
            aes(x = x_pos, y = y_pos * 1.5, label = stars),
            inherit.aes = FALSE,
            size = 4, fontface = "bold", colour = "black") +
  geom_text(data = wilcox_annot,
            aes(x = x_pos, y = y_pos * 1.18, label = label),
            inherit.aes = FALSE,
            size = 4, colour = "black") +
  facet_wrap(~ polarity, nrow = 1) +
  scale_fill_brewer(palette = "Pastel1") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.29))) +
  labs(title    = "Figure 5. Episode Burden (3-Year Count) by Persistent AP Use",
       subtitle = "Distribution of polarity-specific episode counts  |  Wilcoxon rank-sum test",
       x = NULL, y = "Number of episodes (last 3 years)", fill = "Polarity") +
  theme_bd +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))
print(fig5)

# 15. Publication figures ----

ANN_SIZE <- 3.2
ph_lab <- c("Admission", "Discharge", "6-month\nfollow-up")

f1a_dat <- purrr::map_dfr(1:3, function(i) {
  v <- BDPharm[[c("ap_acute", "ap_remission", "ap_recovery")[i]]]
  k <- sum(v, na.rm = TRUE); n <- sum(!is.na(v)); ci <- binom.test(k, n)$conf.int
  data.frame(phase = factor(ph_lab[i], ph_lab), pct = 100 * k / n,
             lo = 100 * ci[1], hi = 100 * ci[2], n = n)
})
br <- data.frame(x = c(1, 2, 1), xend = c(2, 3, 3), y = c(103, 109, 115),
                 p = c(mc_res$p.BH[mc_res$Comparison == "acute vs remission"],
                       mc_res$p.BH[mc_res$Comparison == "remission vs recovery"],
                       mc_res$p.BH[mc_res$Comparison == "acute vs recovery"]))
f1a <- ggplot(f1a_dat, aes(phase, pct)) +
  geom_col(aes(fill = phase), width = 0.65, show.legend = FALSE) +
  scale_fill_manual(values = unname(pal_phase)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15) +
  geom_text(aes(y = 50, label = sprintf("%.1f%%\nn = %d", pct, n)),
            size = ANN_SIZE, colour = "white", lineheight = 0.9) +
  geom_segment(data = br, aes(x = x, xend = xend, y = y, yend = y),
               inherit.aes = FALSE, linewidth = 0.3) +
  geom_segment(data = br, aes(x = x, xend = x, y = y - 1.5, yend = y),
               inherit.aes = FALSE, linewidth = 0.3) +
  geom_segment(data = br, aes(x = xend, xend = xend, y = y - 1.5, yend = y),
               inherit.aes = FALSE, linewidth = 0.3) +
  geom_text(data = br, aes(x = (x + xend) / 2, y = y + 2.2, label = fmt_p(p)),
            inherit.aes = FALSE, size = ANN_SIZE - 0.4) +
  annotate("text", x = 0.55, y = 124, hjust = 0, size = ANN_SIZE - 0.4,
           label = sprintf("Cochran's Q(2) = %.2f, %s", cq$Q, fmt_p(cq$p.value))) +
  scale_y_continuous(limits = c(0, 126), breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0, .01))) +
  labs(x = NULL, y = "Patients receiving an antipsychotic (%)") + theme_pub

f1bc <- function(var, ylab, tests) {
  d <- long_bmi |> filter(!is.na(.data[[var]]), !is.na(ap_use)) |>
    mutate(phase = factor(as.integer(phase), 1:3, ph_lab))
  ann <- tests |> mutate(phase = factor(1:3, 1:3, ph_lab),
                         lab = paste0("p = ", sprintf("%.2f", p.BH)))
  ggplot(d, aes(phase, .data[[var]], fill = ap_label)) +
    geom_boxplot(width = 0.6, outlier.size = 0.8, position = position_dodge(0.7)) +
    geom_text(data = ann, aes(phase, Inf, label = lab), inherit.aes = FALSE,
              vjust = 1.4, size = ANN_SIZE) +
    scale_fill_manual(values = c("No AP" = "#AECDE8", "AP" = "#2166AC"),
                      name = "Antipsychotic") +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
    labs(x = NULL, y = ylab) + theme_pub
}
f1b <- f1bc("bmi_imp", "Admission BMI (kg/m²)", bmi_tests)
f1c <- f1bc("weight_kg_imp", "Admission weight (kg)", weight_tests)

f1d_dat <- fig5_dat |> group_by(polarity, persistent_ap) |>
  summarise(m = mean(n_episodes), se = sd(n_episodes) / sqrt(n()), .groups = "drop") |>
  mutate(grp = factor(persistent_ap, 0:1, c("No AP at 6 months", "AP at 6 months")))
f1d_ann <- wilcox_annot |> mutate(lab = fmt_p(p.value))
f1d <- ggplot(f1d_dat, aes(polarity, m, fill = grp)) +
  geom_col(position = position_dodge(0.7), width = 0.65) +
  geom_errorbar(aes(ymin = m - 1.96 * se, ymax = m + 1.96 * se),
                position = position_dodge(0.7), width = 0.15) +
  geom_text(data = f1d_ann, aes(polarity, Inf, label = lab), inherit.aes = FALSE,
            vjust = 1.4, size = ANN_SIZE) +
  scale_fill_manual(values = c("#AECDE8", "#2166AC"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(x = "Episode polarity (previous 3 years)", y = "Mean episodes (95% CI)") +
  theme_pub

fig1_pub <- (f1a | (f1b / f1c + plot_layout(guides = "collect"))) / f1d +
  plot_layout(heights = c(1.5, 1)) +
  plot_annotation(tag_levels = "A") & theme(legend.position = "bottom")
save_fig(fig1_pub, "Fig1.png", width = 17.4, height = 26)

f2a <- desc_ie |>
  mutate(phase = factor(as.integer(phase_f), 1:3, ph_lab),
         grp = paste0(sub("Mania/Schizoaffective-Mania", "Mania*", index_episode_grp),
                      " (n = ", n, ")")) |>
  group_by(index_episode_grp) |> mutate(grp = first(grp)) |> ungroup() |>
  ggplot(aes(phase, pct, colour = grp, group = grp)) +
  geom_line(position = position_dodge(0.2)) +
  geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.2),
                  size = 0.3) +
  annotate("text", x = 1:3, y = 108, size = ANN_SIZE - 0.4,
           label = fmt_p(fisher_ie$p.value)) +
  scale_colour_brewer(palette = "Dark2", name = "Index episode") +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25)) +
  labs(x = NULL, y = "Antipsychotic use (%)") + theme_pub +
  guides(colour = guide_legend(ncol = 1, title.position = "top"))
f2b <- fig3_dat |>
  mutate(phase = factor(as.integer(phase), 1:3, ph_lab)) |>
  ggplot(aes(phase, mn, colour = predominant_polarity, group = predominant_polarity)) +
  geom_line(position = position_dodge(0.2)) +
  geom_pointrange(aes(ymin = mn - 1.96 * se, ymax = mn + 1.96 * se),
                  position = position_dodge(0.2), size = 0.3) +
  annotate("text", x = 1:3, y = Inf, vjust = 1.4, size = ANN_SIZE - 0.4,
           label = fmt_p(kw_res$p.value)) +
  scale_colour_brewer(palette = "Set1", name = "Predominant polarity") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(x = NULL, y = "Psychotropic count (mean)") + theme_pub +
  guides(colour = guide_legend(ncol = 2, title.position = "top"))
fig2_pub <- (f2a | f2b) + plot_annotation(tag_levels = "A")
save_fig(fig2_pub, "Fig2.png", width = 17.4, height = 11)

save_fig(fig1, "Exploratory_AP_by_phase.png", dir = file.path(OUT_DIR, "figures", "exploratory"))
save_fig(fig2, "Exploratory_AP_by_index_episode.png", dir = file.path(OUT_DIR, "figures", "exploratory"))
save_fig(fig3, "Exploratory_psychotropic_count_by_polarity.png", dir = file.path(OUT_DIR, "figures", "exploratory"))
save_fig(fig4, "Exploratory_polypharmacy_by_phase.png", dir = file.path(OUT_DIR, "figures", "exploratory"))
save_fig(fig5, "Exploratory_episodes_by_AP_6m.png", width = 22, dir = file.path(OUT_DIR, "figures", "exploratory"))
save_fig(fig_bmi + fig_weight, "Exploratory_BMI_weight_by_AP.png", width = 26, dir = file.path(OUT_DIR, "figures", "exploratory"))

# 16. Save tables ----
TAB_DIR <- file.path(OUT_DIR, "tables")
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)

save_gt <- function(tbl, name) {
  if (!exists(deparse(substitute(tbl)))) return(invisible(NULL))
  tbl |> gtsummary::as_flex_table() |>
    flextable::save_as_docx(path = record(file.path(TAB_DIR, paste0(name, ".docx"))))
  write.csv(gtsummary::as_tibble(tbl, col_labels = TRUE),
            record(file.path(TAB_DIR, paste0(name, ".csv"))), row.names = FALSE)
}
save_df <- function(x, name, digits = 3) {
  df <- as.data.frame(x)
  if (!is.null(rownames(x)) && !identical(rownames(df), as.character(seq_len(nrow(df)))))
    df <- tibble::rownames_to_column(df, "term")
  df <- dplyr::mutate(df, dplyr::across(where(is.numeric), ~ round(.x, digits)))
  write.csv(df, record(file.path(TAB_DIR, paste0(name, ".csv"))), row.names = FALSE)
  flextable::save_as_docx(flextable::autofit(flextable::flextable(df)),
                          path = record(file.path(TAB_DIR, paste0(name, ".docx"))))
}

save_gt(tbl1, "Table1_characteristics")
save_df(gee_tab, "Table2_GEE_AP_use")
save_gt(tbl_bmi, "TableS_BMI_weight_by_AP")
save_gt(tbl2,    "TableS_AP_polypharmacy_by_index_episode")
save_gt(tbl3,    "TableS_MS_by_predominant_polarity")
save_gt(tbl4,    "TableS_episode_burden_by_AP_6months")
save_df(sens_tab, "TableS2_coding_sensitivity", digits = 1)
save_df(or_tab,  "TableS_Firth_AP_6months")
save_df(or_hd,   "TableS_Firth_high_intensity")
save_df(irr,     "TableS_Poisson_psychotropic_count_6months")
save_df(desc_ie, "TableS_AP_by_index_episode_exactCI", digits = 1)
save_df(data.frame(step = names(flow), n = as.integer(flow)), "TableS_participant_flow")
cat("Tables written to:", normalizePath(TAB_DIR), "\n")

# 17. Statistical report ----
write.csv(stat_report, record(file.path(OUT_DIR, "tables", "TableS1_Statistical_report.csv")), row.names = FALSE)
flextable::save_as_docx(flextable::autofit(flextable::flextable(stat_report)),
                        path = record(file.path(OUT_DIR, "tables", "TableS1_Statistical_report.docx")))
cat("\nStatistical_report.csv written:", nrow(stat_report), "rows.\n",
    "Use it to give test statistic, df, effect size and p for every\n",
    "significance statement in Results, Abstract and figure captions.\n")

# 18. Session information ----
writeLines(capture.output(sessionInfo()), record(file.path(OUT_DIR, "sessionInfo.txt")))
cat("\nAll outputs written to:", normalizePath(OUT_DIR), "\n")
print(sessionInfo())

# 19. Residual diagnostics, group sizes and exact p-values ----
#
# Reports quantities that the models above compute but do not otherwise print:
#   A  residual normality (Shapiro-Wilk) and homogeneity of variance (Levene)
#      for the two models that assume normally distributed errors
#   B  group sample sizes for every rank-based test
#   C  medians with interquartile ranges for those same comparisons
#   D  exact p-values, including those below 0.001
#
# No new model is fitted here. Written to output/tables/Guideline_statistics.txt.

gl_con <- file(file.path(OUT_DIR, "tables", "Guideline_statistics.txt"), open = "wt")
gl <- function(...) { cat(..., sep = ""); cat(..., file = gl_con, sep = "") }
gl_hdr <- function(s) gl("\n\n", strrep("=", 74), "\n", s, "\n", strrep("=", 74), "\n")
ex_p <- function(p) ifelse(is.na(p), "NA",
                    ifelse(p < 1e-4, format(p, scientific = TRUE, digits = 3),
                           formatC(p, format = "f", digits = 4)))
med_iqr <- function(v) {
  q <- quantile(v, c(.25, .5, .75), na.rm = TRUE)
  sprintf("%.2f (%.2f-%.2f)", q[2], q[1], q[3])
}

## A. Residual diagnostics for the two models that assume normal errors ------

gl_hdr("A1. LMM for psychotropic count (lmm_np): residual diagnostics")
r_lmm  <- residuals(lmm_np)
mf_lmm <- model.frame(lmm_np)
sw1 <- shapiro.test(if (length(r_lmm) > 5000) sample(r_lmm, 5000) else r_lmm)
gl(sprintf("Shapiro-Wilk  W = %.4f, p = %s  (n = %d)\n",
           sw1$statistic, ex_p(sw1$p.value), length(r_lmm)))
gl(sprintf("Skewness %.3f | Kurtosis %.3f\n",
           mean((r_lmm - mean(r_lmm))^3) / sd(r_lmm)^3,
           mean((r_lmm - mean(r_lmm))^4) / sd(r_lmm)^4))
lev1 <- car::leveneTest(r_lmm ~ factor(mf_lmm$phase_num))
gl(sprintf("Levene across time points  F(%d, %d) = %.3f, p = %s\n",
           lev1$Df[1], lev1$Df[2], lev1$`F value`[1], ex_p(lev1$`Pr(>F)`[1])))
png(file.path(OUT_DIR, "figures", "exploratory", "QQ_lmm_psychotropic_count.png"),
    width = 1400, height = 1400, res = 220)
qqnorm(r_lmm, main = "LMM psychotropic count: residuals"); qqline(r_lmm, col = "red")
dev.off()

gl_hdr("A2. Linear regression of admission BMI (lm_bmi_adm): residual diagnostics")
r_lm <- residuals(lm_bmi_adm)
sw2  <- shapiro.test(r_lm)
gl(sprintf("Shapiro-Wilk  W = %.4f, p = %s  (n = %d)\n",
           sw2$statistic, ex_p(sw2$p.value), length(r_lm)))
lev2 <- car::leveneTest(r_lm ~ factor(model.frame(lm_bmi_adm)$ap_acute))
gl(sprintf("Levene across antipsychotic-exposure groups  F(%d, %d) = %.3f, p = %s\n",
           lev2$Df[1], lev2$Df[2], lev2$`F value`[1], ex_p(lev2$`Pr(>F)`[1])))
png(file.path(OUT_DIR, "figures", "exploratory", "QQ_lm_admission_BMI.png"),
    width = 1400, height = 1400, res = 220)
qqnorm(r_lm, main = "Admission BMI regression: residuals"); qqline(r_lm, col = "red")
dev.off()

## B + C. Group sizes and medians (IQR) for every rank-based test ------------

gl_hdr("B/C1. Admission BMI and weight by antipsychotic status, by time point")
for (ph in levels(long_bmi$phase)) {
  for (v in c("bmi_imp", "weight_kg_imp")) {
    d <- long_bmi |> dplyr::filter(phase == ph, !is.na(.data[[v]]), !is.na(ap_use))
    s <- split(d[[v]], d$ap_use)
    gl(sprintf("%-22s %-14s N = %d (no AP) vs %d (AP) | median (IQR): %s vs %s\n",
               gsub("\n", " ", ph), v, length(s[["0"]]), length(s[["1"]]),
               med_iqr(s[["0"]]), med_iqr(s[["1"]])))
  }
}

gl_hdr("B/C2. Episode counts in previous 3 years by antipsychotic use at 6 months")
for (v in c("n_ep_mania", "n_ep_depression", "n_ep_mixed", "n_ep_hypomania")) {
  d  <- BDPharm |> dplyr::filter(!is.na(persistent_ap))
  s  <- split(d[[v]], d$persistent_ap)
  wt <- wilcox.test(d[[v]] ~ d$persistent_ap, exact = FALSE)
  gl(sprintf("%-16s N = %d vs %d | median (IQR): %s vs %s | W = %.1f, p = %s\n",
             v, length(s[["0"]]), length(s[["1"]]),
             med_iqr(s[["0"]]), med_iqr(s[["1"]]), wt$statistic, ex_p(wt$p.value)))
}

gl_hdr("B/C3. Kruskal-Wallis: psychotropic count by predominant polarity")
gl("Group sizes:\n")
gl(paste(capture.output(print(table(BDPharm$predominant_polarity,
                                    useNA = "ifany"))), collapse = "\n"), "\n")
for (tp in list(c("n_psych_acute", "Admission"),
                c("n_psych_remission", "Discharge"),
                c("n_psych_recovery", "6-month follow-up"))) {
  d  <- BDPharm |> dplyr::filter(!is.na(.data[[tp[1]]]), !is.na(predominant_polarity))
  g  <- droplevels(factor(d$predominant_polarity))
  kt <- kruskal.test(as.formula(paste(tp[1], "~ predominant_polarity")), data = d)
  ns <- table(g)
  gl(sprintf("\n%s: H(%d) = %.3f, p = %s\n", tp[2], kt$parameter,
             kt$statistic, ex_p(kt$p.value)))
  gl("  ", paste(sprintf("N(%s) = %d", names(ns), as.integer(ns)),
                 collapse = ", "), "\n")
  gl("  medians (IQR): ",
     paste(sprintf("%s %s", names(ns), tapply(d[[tp[1]]], g, med_iqr)),
           collapse = "; "), "\n")
}

## D. Exact p-values for everything reported in the text as p < 0.001 --------

gl_hdr("D. Exact p-values (results shown in the text as p < 0.001)")
if (exists("stat_report") && nrow(stat_report)) {
  sr <- stat_report
  sr$p_exact <- ex_p(suppressWarnings(as.numeric(sr$p)))
  small <- sr[!is.na(suppressWarnings(as.numeric(sr$p))) &
                suppressWarnings(as.numeric(sr$p)) < 0.001,
              c("section", "analysis", "statistic_name", "statistic", "df", "p_exact")]
  gl(paste(capture.output(print(small, row.names = FALSE)), collapse = "\n"), "\n")
  write.csv(sr, record(file.path(OUT_DIR, "tables",
                                 "TableS1_Statistical_report_exact_p.csv")),
            row.names = FALSE)
} else {
  gl("stat_report is empty - run the whole script in one session.\n")
}

close(gl_con)
record(file.path(OUT_DIR, "tables", "Guideline_statistics.txt"))
cat("\nGuideline statistics written to:",
    file.path(OUT_DIR, "tables", "Guideline_statistics.txt"), "\n")

# 20. Manifest of every file written ----
# Printed to the console and saved to output/FILES_WRITTEN.txt.

manifest <- data.frame(
  file   = ifelse(startsWith(FILES_WRITTEN, OUT_DIR),
                  substring(FILES_WRITTEN, nchar(OUT_DIR) + 2), FILES_WRITTEN),
  bytes  = file.size(FILES_WRITTEN),
  exists = file.exists(FILES_WRITTEN),
  stringsAsFactors = FALSE
)
manifest <- manifest[order(manifest$file), ]

writeLines(c(paste("Output folder:", OUT_DIR), "",
             sprintf("%-60s %10s", "file", "bytes"),
             sprintf("%-60s %10s", manifest$file,
                     formatC(manifest$bytes, big.mark = ",", format = "d"))),
           file.path(OUT_DIR, "FILES_WRITTEN.txt"))

message("")
message(strrep("=", 72))
message(nrow(manifest), " files written to:")
message("  ", OUT_DIR)
message(strrep("=", 72))
print(manifest, row.names = FALSE)
if (any(!manifest$exists))
  warning("Some files were recorded but are missing from disk - check the ",
          "warnings above.", call. = FALSE)
message("\nA copy of this list is in ", file.path(OUT_DIR, "FILES_WRITTEN.txt"))
if (interactive()) try(utils::browseURL(OUT_DIR), silent = TRUE)
