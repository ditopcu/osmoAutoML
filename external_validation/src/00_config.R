# Paths and constants shared by every pipeline step. Run scripts from the project root.

# ---------------------------------------------------------------------------
# Analysis variant (2026-09-24 study request): the full analysis (scripts
# 03-06: scoring, performance, additional analyses, sensitivity analyses,
# figures) is run in two variants:
#   "all_samples"     (default): current behaviour. All eligible samples,
#                      repeated samples from the same patient kept, cluster
#                      bootstrap by patient_key.
#   "one_per_patient": within the eligible samples, keep only the first
#                      sample (lowest sample_no) per patient_key, applied
#                      after the eligibility steps and before S_all/S_cc and
#                      any model-specific set are built. See
#                      fn_apply_variant_filter() in src/fn_data.R, called
#                      from src/03_score.R (the one place this filter is
#                      applied). Everything downstream is then unchanged
#                      code: the cluster bootstrap simply sees one row per
#                      cluster.
# Selected via the OSMO_VARIANT environment variable, set per child Rscript
# process by src/run_all.R. Both variants are always run and reported.
#
# 2026-11-30: ROWS_ARE_DISTINCT_PATIENTS (below) makes "one_per_patient"
# identical to "all_samples", so run_all.R runs only "all_samples" when it is
# TRUE. The variant machinery stays in code for the FALSE case.
ANALYSIS_VARIANT <- Sys.getenv("OSMO_VARIANT", "all_samples")
if (!ANALYSIS_VARIANT %in% c("all_samples", "one_per_patient")) {
  stop("Invalid OSMO_VARIANT: '", ANALYSIS_VARIANT,
       "'. Must be 'all_samples' or 'one_per_patient'.")
}

# The data owner confirmed on 2026-11-30 that every row in the source file comes
# from a different patient. TRUE: patient_key = one key per row ("ROW::<row_id>"),
# unless a non-empty LIS patient_id exists (that override is kept). FALSE:
# surrogate key from age + sex + comorbidity text (fn_build_patient_key).
# With TRUE the one_per_patient variant and sensitivity analysis 1 are
# redundant and are not run or written.
ROWS_ARE_DISTINCT_PATIENTS <- TRUE

PATHS <- list(
  # Single raw data source: v5 since 2026-12-05 (study decision), v4 since 2026-11-28
  # (analysis_plan.md, 2026-11-28 entry).
  raw          = "data/raw/osmolarite_v5_2026-12-05.xlsx",
  # Provenance only, no longer read by the pipeline (superseded by v5):
  v4_superseded       = "data/raw/osmolarite_v4_2026-11-28.xlsx",
  raw_2025_superseded = "data/raw/osmolarite_raw_2025-05-09.xlsx",
  v3_superseded       = "data/raw/osmolarite_v3_2026-02-26.xlsx",
  lis          = "data/lis/lis_supplement.xlsx",
  dev_train    = "data/dev/osmo_train_v04.RDS",
  dev_test     = "data/dev/osmo_test_v04.RDS",
  legacy_input = "data/legacy/osmo_test_set_filled.xlsx",
  legacy_pred  = "data/legacy/Makale_Formatli_Sonuclar.xlsx",
  legacy_cohort = "data/legacy/validation_cohort_n206.xlsx",
  mojo_dir     = "models/mojo",

  # Shared, variant-independent outputs. Written once by 01_prepare_data.R
  # (analysis_data.rds/.csv, flow.csv, category_mapping.csv,
  # prepare_data_log.md) and 02_integrity_checks.R (integrity_check.csv/.md,
  # model_domains.csv), plus run_all.R's own run_all_log.md/sessionInfo.txt.
  # Never written to by 03-06 (those use the per-variant paths below).
  processed_shared = "data/processed",
  tables_shared     = "output/tables",
  logs_shared       = "output/logs",

  # Per-variant outputs, written by 03-06 for the variant named in
  # ANALYSIS_VARIANT: the variant-filtered analysis_data.rds/.csv (+
  # flow_variant.csv), predictions.rds/.csv, every performance/additional/
  # sensitivity table, every figure, and that variant's own run logs
  # (oyaert_scale_check.csv, mechanism_censoring.csv).
  processed = file.path("data/processed", ANALYSIS_VARIANT),
  tables    = file.path("output", ANALYSIS_VARIANT, "tables"),
  figures   = file.path("output", ANALYSIS_VARIANT, "figures"),
  logs      = file.path("output", ANALYSIS_VARIANT, "logs")
)

MODELS <- tibble::tribble(
  ~model, ~label,                 ~mojo_file,                                        ~features,
  "A",    "Model A (Conductivity)", "GLM_1_AutoML_1_20211121_94836.zip",               c("sys_cond_quant"),
  "B",    "Model B (Conductivity + SG)", "GBM_grid_1_AutoML_2_20211121_95820_model_1.zip", c("sys_cond_quant", "sys_dansite_quant"),
  "C",    "Model C (Standard panel)", "GLM_1_AutoML_3_20211121_100820.zip",            c("sys_cond_quant", "sys_dansite_quant", "sys_protein_semi", "sys_glukoz_semi", "sys_ph_semi"),
  "D",    "Model D (Extended panel)", "GBM_5_AutoML_4_20211121_102012.zip",            c("sys_cond_quant", "sys_dansite_quant", "sys_protein_semi", "sys_glukoz_semi", "sys_ph_semi", "sys_albumin_semi", "sys_kreatinin_semi")
)

PRIMARY_MODEL <- "C"

MAB_PCT     <- 24.17   # Cheuvront et al., minimum allowable bias
# Stricter limits for the post hoc sensitivity analysis 5 (added 2026-12-17).
# MAB_PCT = 0.375 x sqrt(28.3^2 + 57.9^2) = 24.17. Desirable = 0.25 x sqrt(...) = 16.11,
# optimum = 0.125 x sqrt(...) = 8.06 (same formula, factors 0.25 and 0.125).
MAB_PCT_DESIRABLE <- 16.11
MAB_PCT_OPTIMUM   <- 8.06
MC_FACTOR   <- 34.294  # Sysmex: osmolality = 34.294 x conductivity
N_BOOT      <- 2000
SEED        <- 20260923
AGE_MIN     <- 18
STUDY_START <- as.Date("2024-01-01")
STUDY_END   <- as.Date("2025-01-31")
THRESH_DILUTE       <- 300
THRESH_CONCENTRATED <- 800
OSMO_BANDS  <- c(300, 700)

JAVA_OPTS <- "-Duser.language=en -Duser.country=US"

for (p in PATHS[c("processed_shared", "tables_shared", "logs_shared",
                   "processed", "tables", "figures", "logs")]) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

# ---------------------------------------------------------------------------
# Switches for study decisions (2026-09-23). Append-only:
# do not rename or remove the objects above.
# ---------------------------------------------------------------------------

# Raw creatinine strip category 300 (n = 24 in this cohort) is not a training level
# (see output/logs/category_mapping.csv).
# FALSE: raw 300 stays NA (not imputed).
# TRUE: fn_map_creatinine() in src/fn_data.R collapses raw 300 onto the
# top training category (200), logged when it fires.
CREAT_300_AS_200 <- TRUE

# "common"  (primary, analysis_plan.md section 4): every model and MC
#           evaluated on the same set, S_cc (all seven model inputs present).
# "model"   : each model (and MC) evaluated on its own complete-input set
#           within S_all (e.g. Model A needs only conductivity).
# Both are always computed; this only decides which table is labelled
# "primary" in output/tables/ and which is written as the sensitivity table.
# Study decision 2026-09-23: "model" (each model, incl. Model C, the primary
# model, on its own complete-input set within S_all). Model-vs-model and
# model-vs-MC comparisons (vs-MC differences, thresholds, subgroups) still use
# the common set S_cc, so every model in those tables shares the same
# denominator; see src/04_performance.R.
PRIMARY_SET <- "model"

# Published formula comparator (analysis_plan.md section 11.3): Oyaert,
# Speeckaert, Delanghe, Clin Chem Lab Med 2019;57(8):1169-76,
# DOI 10.1515/cclm-2018-1307. Final model, full text (Ghent repository AAM):
#   predicted osmolality (mOsm/kg) =
#     12.977 x conductivity (mS/cm)
#     + 7468.5 x (1 / creatinine reflectance %)
#     + 14.954 x relative density
#     - 15061
# Scale decision (pre-specified, not chosen by fit, 2026-09-23): the paper's
# text intercept is -15061, Table 2 prints -15.061 (European thousands
# separator). Text says relative density in kg/dm3 (i.e. SG on the 1.0xx
# scale), but with SG on that scale the density term would vary by well
# under 1 mOsm/kg across the physiological range, which cannot be right for
# an osmolality-scale intercept of -15061. We therefore use SG on the x1000
# scale (sys_dansite_quant, e.g. 1014) paired with intercept -15061. See
# output/logs/oyaert_scale_check.csv for both readings against the mean
# reference (sanity check only, does not change the choice), written by
# src/05_additional.R. Not the glucose-adjusted variant (its intercept was
# lost in text extraction).
#
# Written as a plug-in function of the analysis_data columns so a different
# formula can be substituted without touching src/05_additional.R. Returns
# NA where conductivity, SG or creatinine reflectance is missing, or
# reflectance <= 0 (not computable; counted and logged, never imputed).
OYAERT_FORMULA <- function(df) {
  cond           <- df$sys_cond_quant
  sg_x1000       <- df$sys_dansite_quant
  creat_refl_pct <- df$refl_creatinine_num

  computable <- is.finite(cond) & is.finite(sg_x1000) & is.finite(creat_refl_pct) & creat_refl_pct > 0
  pred <- rep(NA_real_, nrow(df))
  pred[computable] <- 12.977 * cond[computable] +
    7468.5 * (1 / creat_refl_pct[computable]) +
    14.954 * sg_x1000[computable] -
    15061
  pred
}

# ---------------------------------------------------------------------------
# Duplicate sample numbers (2026-11-28). Each discrepant duplicate (same
# sample_no, rows differ in at least one column) is resolved by a rule.
# Named list: sample_no (as character) -> one of
#   "exclude"                 all rows of this sample_no are excluded (default)
#   "keep_first"              first row kept, others excluded
#   "keep_second"             second row kept, others excluded
#   "keep_both_as_separate"   all rows kept as separate samples (each row has
#                             its own row_id; the surrogate patient key still
#                             works, rows with equal age + sex + comorbidity
#                             share a patient_key, others do not)
# Discrepant duplicates not listed default to "exclude". Identical duplicates
# (all columns equal) always keep one row. Applied in src/01_prepare_data.R,
# step 2 of the flow.
#
# Sample-specific rules are not part of the public code. They are read from the
# optional file config_local.R in the project root (not under version control,
# see config_local.example.R). Without that file the objects below stay empty.
# ---------------------------------------------------------------------------
DUPLICATE_RULES <- list()
DUPLICATE_RULE_CHOICES <- c("exclude", "keep_first", "keep_second", "keep_both_as_separate")

# A creatinine entry that is not a strip category is resolved by a local rule.
# Named list: raw value (as character) -> training category ("10", "50", "100"
# or "200"). Empty: such an entry stays NA. Raw 300 is set by CREAT_300_AS_200.
CREATININE_LOCAL_MAP <- list()

# Age and sex for samples whose source cells are empty. Raw sex codes as in the
# source (E = male, K = female). Applied in 01_prepare_data.R only where the
# source cell is empty. If the source carries a different value, the run stops.
DEMOGRAPHIC_FIXES <- data.frame(
  sample_no = numeric(0),
  age       = numeric(0),
  sex       = character(0),
  stringsAsFactors = FALSE
)

# Sample numbers removed from the first-submission input before the
# reproduction check in src/02_integrity_checks.R.
LEGACY_EXCLUDE_IDS <- numeric(0)

# Folder of the original model development project (read-only). Used by
# src/02_integrity_checks.R to compare against stored predictions, if present.
REF_DIR <- "data/dev_reference"

if (file.exists("config_local.R")) source("config_local.R", local = TRUE)

# ---------------------------------------------------------------------------
# Copy-error exclusion (study decision 2026-12-05, option "exclude both rows of
# each pair"). Among rows kept after the duplicate-sample-number step, rows with
# different sample numbers that share an identical central-laboratory creatinine,
# glucose, sodium and urea (all four plain numbers, exact match of the raw cell
# text after trimming) are treated as data-entry copies. All rows of such a group
# are excluded, because it cannot be known which row is the original. TRUE: the
# rows are excluded (flow step 3). FALSE: the check is still run and logged
# (output/logs/copy_block_check.csv) but nothing is excluded.
# ---------------------------------------------------------------------------
EXCLUDE_COPY_BLOCKS <- TRUE
