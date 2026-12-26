# Additional analyses, analysis_plan.md section 11:
#   1. Case-mix: development train set vs external S_cc, standardized differences.
#   2. Linear recalibration per model, 10-fold CV repeated 20 times, folds
#      grouped by patient_key.
#   3. Published formula comparator (Oyaert 2019), evaluated like MC.
#   4. Selection check: Model A and MC, S_all minus S_cc vs S_cc.
#   5. Mechanism: (reference - Sysmex osmolality) ~ central-lab urea + glucose
#      (mmol/L), repeated with Model C residuals.
#
# Run from the project root: Rscript src/05_additional.R

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(writexl)
  library(tibble)
})

source("src/00_config.R")
source("src/fn_metrics.R")

dat <- readRDS(file.path(PATHS$processed, "analysis_data.rds"))
predictions <- readRDS(file.path(PATHS$processed, "predictions.rds"))

primary_col <- if (PRIMARY_SET == "common") "in_s_cc" else "in_s_all" # 2026-09-23 decision: "model"

write_table <- function(df, name) {
  write_csv(df, file.path(PATHS$tables, paste0(name, ".csv")), na = "")
  write_xlsx(df, file.path(PATHS$tables, paste0(name, ".xlsx")))
}
write_workbook <- function(sheets, name) {
  write_xlsx(sheets, file.path(PATHS$tables, paste0(name, ".xlsx")))
  for (nm in names(sheets)) write_csv(sheets[[nm]], file.path(PATHS$tables, paste0(name, "__", nm, ".csv")), na = "")
}
fmt_med_iqr <- function(x, digits = 0) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_character_)
  fmt <- paste0("%.", digits, "f [%.", digits, "f-%.", digits, "f]")
  sprintf(fmt, stats::median(x), stats::quantile(x, 0.25), stats::quantile(x, 0.75))
}

# ---------------------------------------------------------------------------
# 1. Case-mix: development train set vs external S_cc, standardized differences.
# ---------------------------------------------------------------------------

dev_train <- readRDS(PATHS$dev_train)
ext <- dat %>% filter(in_s_cc)

continuous_smd <- function(x1, x2) {
  x1 <- x1[is.finite(x1)]; x2 <- x2[is.finite(x2)]
  m1 <- mean(x1); m2 <- mean(x2); s1 <- stats::sd(x1); s2 <- stats::sd(x2)
  (m1 - m2) / sqrt((s1^2 + s2^2) / 2)
}

#' Multinomial standardized mean difference (Austin 2009), k-1 levels to avoid
#' a singular covariance matrix. counts1/counts2: named integer tables.
categorical_smd <- function(counts1, counts2) {
  levels_all <- union(names(counts1), names(counts2))
  k <- length(levels_all)
  if (k < 2) return(NA_real_)
  c1 <- setNames(rep(0, k), levels_all); c1[names(counts1)] <- as.numeric(counts1)
  c2 <- setNames(rep(0, k), levels_all); c2[names(counts2)] <- as.numeric(counts2)
  p1 <- c1 / sum(c1); p2 <- c2 / sum(c2)
  idx <- seq_len(k - 1)
  d <- p1[idx] - p2[idx]
  S1 <- diag(p1[idx], nrow = length(idx)) - outer(p1[idx], p1[idx])
  S2 <- diag(p2[idx], nrow = length(idx)) - outer(p2[idx], p2[idx])
  S <- (S1 + S2) / 2
  Sinv <- tryCatch(solve(S), error = function(e) NULL)
  if (is.null(Sinv)) return(NA_real_)
  as.numeric(sqrt(t(d) %*% Sinv %*% d))
}

cont_vars <- c(target = "Reference (Knauer) osmolality, mOsm/kg",
               sys_cond_quant = "Conductivity, mS/cm",
               sys_dansite_quant = "Specific gravity (x1000 scale)")
cat_vars <- c(sys_protein_semi = "Protein (strip category)",
              sys_albumin_semi = "Albumin (strip category)",
              sys_kreatinin_semi = "Creatinine (strip category)",
              sys_glukoz_semi = "Glucose (strip category)",
              sys_ph_semi = "pH (strip category)")

casemix_cont <- map2_dfr(names(cont_vars), cont_vars, function(var, label) {
  x_dev <- dev_train[[var]]; x_ext <- ext[[var]]
  tibble(variable = label, level = NA_character_,
         dev_n = sum(is.finite(x_dev)), dev_summary = fmt_med_iqr(x_dev, 2),
         ext_n = sum(is.finite(x_ext)), ext_summary = fmt_med_iqr(x_ext, 2),
         smd = continuous_smd(x_dev, x_ext))
})

casemix_cat <- map2_dfr(names(cat_vars), cat_vars, function(var, label) {
  dev_tab <- table(as.character(dev_train[[var]]), useNA = "no")
  ext_tab <- table(as.character(ext[[var]]), useNA = "no")
  smd <- categorical_smd(dev_tab, ext_tab)
  levels_all <- union(names(dev_tab), names(ext_tab))
  map_dfr(levels_all, function(lv) {
    dc <- if (lv %in% names(dev_tab)) unname(dev_tab[[lv]]) else 0L
    ec <- if (lv %in% names(ext_tab)) unname(ext_tab[[lv]]) else 0L
    tibble(variable = label, level = lv,
           dev_n = sum(dev_tab), dev_summary = sprintf("%d (%.1f%%)", dc, 100 * dc / sum(dev_tab)),
           ext_n = sum(ext_tab), ext_summary = sprintf("%d (%.1f%%)", ec, 100 * ec / sum(ext_tab)),
           smd = smd)
  })
})

casemix <- bind_rows(casemix_cont, casemix_cat)
write_table(casemix, "casemix_dev_vs_external")
cat("\n[11.1] Case-mix (dev train vs external S_cc) written. Largest |SMD|:\n")
print(casemix %>% mutate(abs_smd = abs(smd)) %>% arrange(desc(abs_smd)) %>% select(variable, level, smd) %>% head(5))

# ---------------------------------------------------------------------------
# 2. Recalibration: linear intercept+slope update per model, 10-fold CV
#    repeated 20 times, folds grouped by patient_key. Evaluated on each
#    model's primary evaluation set (PRIMARY_SET, 2026-09-23 decision:
#    "model", i.e. each model's own complete-input set within S_all).
#    The unmodified model remains the primary result (analysis_plan.md);
#    this is reported as secondary only.
# ---------------------------------------------------------------------------

N_FOLDS <- 10
N_REPEATS <- 20

run_recalibration_cv <- function(preds_df, model_id, n_folds = N_FOLDS, n_repeats = N_REPEATS, seed = SEED) {
  d <- preds_df %>% filter(model == model_id, is.finite(reference), is.finite(prediction))
  keys <- unique(d$patient_key)
  if (length(keys) < n_folds) return(tibble(model = model_id, note = "fewer patient keys than folds, not run"))

  set.seed(seed)
  out <- vector("list", n_repeats)
  for (r in seq_len(n_repeats)) {
    fold_of_key <- setNames(sample(rep(seq_len(n_folds), length.out = length(keys))), keys)
    fold <- fold_of_key[d$patient_key]
    oof_pred <- rep(NA_real_, nrow(d))
    for (f in seq_len(n_folds)) {
      train_idx <- which(fold != f); test_idx <- which(fold == f)
      if (length(train_idx) < 5 || length(test_idx) == 0) next
      fit <- tryCatch(stats::lm(reference ~ prediction, data = d[train_idx, ]), error = function(e) NULL)
      if (is.null(fit)) next
      oof_pred[test_idx] <- stats::predict(fit, newdata = d[test_idx, ])
    }
    ok <- is.finite(oof_pred)
    if (sum(ok) < 5) next
    m <- metrics_point(d$reference[ok], oof_pred[ok])
    out[[r]] <- as_tibble(as.list(m)) %>% mutate(repeat_id = r, n = sum(ok), .before = 1)
  }
  bind_rows(out) %>% mutate(model = model_id, .before = 1)
}

recal_cv_detail <- map_dfr(c(MODELS$model, "MC"), ~ run_recalibration_cv(predictions %>% filter(.data[[primary_col]]), .x))

recal_cv_summary <- recal_cv_detail %>%
  filter(!is.na(repeat_id)) %>%
  group_by(model) %>%
  summarise(
    n_repeats_completed = n(),
    mean_n = mean(n),
    r2_mean = mean(r2), r2_sd = stats::sd(r2),
    mae_mean = mean(mae), mae_sd = stats::sd(mae),
    rmse_mean = mean(rmse), rmse_sd = stats::sd(rmse),
    within_mab_pct_mean = mean(within_mab_pct), within_mab_pct_sd = stats::sd(within_mab_pct),
    cal_slope_mean = mean(cal_slope), cal_slope_sd = stats::sd(cal_slope),
    .groups = "drop"
  ) %>%
  mutate(note = sprintf("%d-fold CV x %d repeats, folds grouped by patient_key; secondary, unmodified model is primary", N_FOLDS, N_REPEATS))

write_workbook(list(summary = recal_cv_summary, detail_by_repeat = recal_cv_detail), "recalibration_cv")
cat("\n[11.2] Recalibration CV summary:\n")
print(recal_cv_summary %>% select(model, mean_n, r2_mean, mae_mean, within_mab_pct_mean))

# ---------------------------------------------------------------------------
# 3. Published formula comparator: Oyaert 2019 (OYAERT_FORMULA, src/00_config.R).
# ---------------------------------------------------------------------------

if (is.null(OYAERT_FORMULA)) {
  cat("\n[11.3] Oyaert formula: not computed, formula pending.\n")
  oyaert_perf <- tibble(note = "not computed, formula pending")
  write_table(oyaert_perf, "oyaert_2019_performance")
} else {
  oyaert_pred_all <- OYAERT_FORMULA(dat)
  stopifnot(length(oyaert_pred_all) == nrow(dat))

  has_cond_sg <- is.finite(dat$sys_cond_quant) & is.finite(dat$sys_dansite_quant)
  has_refl <- is.finite(dat$refl_creatinine_num)
  refl_le0 <- has_refl & dat$refl_creatinine_num <= 0
  computable <- is.finite(oyaert_pred_all)

  n_missing_refl <- sum(has_cond_sg & !has_refl)
  n_refl_le0 <- sum(has_cond_sg & refl_le0)
  cat(sprintf("\n[11.3] Oyaert 2019: %d rows computable, %d not computable (missing creatinine reflectance: %d, reflectance <= 0: %d), out of %d rows with conductivity+SG present.\n",
              sum(computable), sum(has_cond_sg) - sum(computable & has_cond_sg), n_missing_refl, n_refl_le0, sum(has_cond_sg)))

  # Scale sanity check (log only, does not change the pre-specified choice).
  x1000_pred <- 12.977 * dat$sys_cond_quant + 7468.5 * (1 / dat$refl_creatinine_num) + 14.954 * dat$sys_dansite_quant - 15061
  onepointoxx_pred <- 12.977 * dat$sys_cond_quant + 7468.5 * (1 / dat$refl_creatinine_num) + 14.954 * (dat$sys_dansite_quant / 1000) - 15.061
  # Restricted to the primary set S_all (2026-12-17): excluded samples must not enter the check.
  ok_scale <- computable & dat$in_s_all %in% TRUE
  scale_check <- tibble(
    reading = c("x1000 SG, intercept -15061 (chosen)", "1.0xx SG, intercept -15.061 (paper Table 2, not chosen)"),
    n = sum(ok_scale),
    mean_prediction = c(mean(x1000_pred[ok_scale]), mean(onepointoxx_pred[ok_scale])),
    min_prediction = c(min(x1000_pred[ok_scale]), min(onepointoxx_pred[ok_scale])),
    max_prediction = c(max(x1000_pred[ok_scale]), max(onepointoxx_pred[ok_scale])),
    mean_reference = mean(dat$target[ok_scale], na.rm = TRUE)
  )
  write_csv(scale_check, file.path(PATHS$logs, "oyaert_scale_check.csv"))

  chosen_mean <- scale_check$mean_prediction[scale_check$reading == "x1000 SG, intercept -15061 (chosen)"]
  if (!is.finite(chosen_mean) || chosen_mean < 50 || chosen_mean > 1500) {
    stop(sprintf("Oyaert 2019 (chosen x1000/-15061 reading): mean prediction %.1f mOsm/kg is outside the plausible 50-1500 range. Stopping per instructions instead of switching scale silently.", chosen_mean))
  }
  cat("\n[11.3] Oyaert scale sanity check (output/logs/oyaert_scale_check.csv):\n")
  print(scale_check)

  oyaert_dat <- dat %>% mutate(oyaert_prediction = oyaert_pred_all) %>% filter(is.finite(oyaert_prediction), is.finite(target))

  oyaert_primary <- oyaert_dat %>% filter(in_s_all)
  oyaert_common  <- oyaert_dat %>% filter(in_s_cc)

  oyaert_perf <- bind_rows(
    compute_metrics(oyaert_primary$target, oyaert_primary$oyaert_prediction, oyaert_primary$patient_key) %>%
      mutate(set = "S_all (own complete-input rows)", .before = 1),
    compute_metrics(oyaert_common$target, oyaert_common$oyaert_prediction, oyaert_common$patient_key) %>%
      mutate(set = "S_cc (common set)", .before = 1)
  ) %>% mutate(model = "Oyaert 2019", .before = 1)

  write_table(oyaert_perf, "oyaert_2019_performance")

  # The other reading (SG as 1.0xx, intercept -15.061), full metrics on S_all.
  # Shown in Supplementary Table S8 as "not used". Separate file on purpose:
  # other scripts read oyaert_2019_performance.csv.
  oyaert_other_dat <- dat %>% mutate(oyaert_prediction = onepointoxx_pred) %>%
    filter(is.finite(oyaert_prediction), is.finite(target), in_s_all)
  oyaert_other <- compute_metrics(oyaert_other_dat$target, oyaert_other_dat$oyaert_prediction, oyaert_other_dat$patient_key) %>%
    mutate(model = "Oyaert 2019", set = "S_all (own complete-input rows)",
           reading = "SG as 1.0xx, intercept -15.061 (other reading, not used)", .before = 1)
  write_table(oyaert_other, "oyaert_2019_other_reading")
  cat("\n[11.3] Oyaert 2019, other reading (not used), S_all:\n")
  print(oyaert_other %>% select(set, n, within_mab_pct, ba_mean_pct_diff, r2, mae))

  cat("\n[11.3] Oyaert 2019 performance:\n")
  print(oyaert_perf %>% select(set, n, within_mab_pct, ba_mean_pct_diff, r2, mae))

  # Row-level Oyaert predictions, additive only: predictions.rds/.csv (built by
  # 03_score.R) has no Oyaert row since Oyaert is not an h2o model. The
  # manuscript figures (src/09_manuscript_figures.py) need per-sample Oyaert
  # predictions like every other comparator, so they are written here to a
  # separate file with the same row-level schema as predictions.csv. This does
  # not touch predictions.rds/.csv or any table above.
  oyaert_predictions <- dat %>%
    dplyr::mutate(prediction = oyaert_pred_all, model = "Oyaert 2019", reference = target) %>%
    dplyr::filter(is.finite(prediction), is.finite(reference)) %>%
    dplyr::select(row_id, sample_no, patient_key, model, prediction, reference,
                   in_s_all, in_s_cc, dup_status, pediatric, sex,
                   age_years, age_group, osmo_band, glucosuria, proteinuria)
  write_csv(oyaert_predictions, file.path(PATHS$processed, "predictions_oyaert.csv"))
  cat(sprintf("\n[11.3b] Oyaert 2019 row-level predictions written (n = %d) to data/processed/%s/predictions_oyaert.csv\n",
              nrow(oyaert_predictions), ANALYSIS_VARIANT))
}

# ---------------------------------------------------------------------------
# 4. Selection check: Model A and MC, S_all minus S_cc vs S_cc.
# ---------------------------------------------------------------------------

selection_check_one <- function(model_id) {
  d <- predictions %>% filter(model == model_id, in_s_all)
  d_excl <- d %>% filter(!in_s_cc) # excluded from S_cc for missing inputs
  d_incl <- d %>% filter(in_s_cc)
  bind_rows(
    compute_metrics(d_excl$reference, d_excl$prediction, d_excl$patient_key) %>% mutate(group = "S_all minus S_cc", .before = 1),
    compute_metrics(d_incl$reference, d_incl$prediction, d_incl$patient_key) %>% mutate(group = "S_cc", .before = 1)
  ) %>% mutate(model = model_id, .before = 1)
}

selection_check <- bind_rows(selection_check_one("A"), selection_check_one("MC"))
write_table(selection_check, "selection_check")
cat("\n[11.4] Selection check (Model A, MC: S_all minus S_cc vs S_cc):\n")
print(selection_check %>% select(model, group, n, within_mab_pct, ba_mean_pct_diff, mae))

# ---------------------------------------------------------------------------
# 5. Mechanism: (reference - Sysmex osmolality) ~ urea (mmol/L) + glucose
#    (mmol/L), central lab. Censored values excluded and counted. Repeated
#    with Model C residuals (reference - Model C prediction).
#    Unit conversion: urea mg/dl / 6.006, glucose mg/dl / 18.016.
#    Uses central_urea_mgdl (urea), NOT central_bun_mgdl (BUN) - see CLAUDE.md.
# ---------------------------------------------------------------------------

mech_base <- dat %>%
  filter(in_s_all) %>%
  mutate(
    urea_mmol_l    = central_urea_mgdl / 6.006,
    glucose_mmol_l = central_glucose_mgdl / 18.016,
    mc_residual    = target - sysmex_osmolality_mosm_kg
  )

n_urea_censored <- sum(mech_base$central_urea_censored %in% TRUE)
n_glucose_censored <- sum(mech_base$central_glucose_censored %in% TRUE)
n_urea_missing <- sum(is.na(mech_base$central_urea_mgdl) & !(mech_base$central_urea_censored %in% TRUE))
n_glucose_missing <- sum(is.na(mech_base$central_glucose_mgdl) & !(mech_base$central_glucose_censored %in% TRUE))

mech_mc <- mech_base %>%
  filter(!(central_urea_censored %in% TRUE), !(central_glucose_censored %in% TRUE),
         is.finite(urea_mmol_l), is.finite(glucose_mmol_l), is.finite(mc_residual))

fit_mechanism <- function(df, y_col, patient_key_col = "patient_key") {
  d <- df %>% rename(y = all_of(y_col))
  stat_fun <- function(dd) stats::coef(stats::lm(y ~ urea_mmol_l + glucose_mmol_l, data = dd))
  point <- stat_fun(d)
  bc <- cluster_bootstrap_ci(d, patient_key_col, stat_fun, n_boot = N_BOOT, seed = SEED)
  tibble(term = names(point), estimate = point, ci_lo = bc$ci_lo, ci_hi = bc$ci_hi, n = nrow(d))
}

GLUCOSE_CAP_MGDL <- 1000  # post hoc subset threshold (analysis_plan.md 2026-11-29)
SUBSET_ALL <- "all"
SUBSET_POSTHOC <- "central glucose <=1000 mg/dL (post hoc)"
LAB_MC <- "reference - Sysmex osmolality (MC residual)"
LAB_C  <- "reference - Model C prediction (Model C residual)"

run_mech <- function(df, y_col, label, subset_label) {
  if (nrow(df) >= 10) {
    fit_mechanism(df, y_col) %>%
      mutate(outcome = label, subset = subset_label, .before = 1)
  } else {
    tibble(outcome = label, subset = subset_label,
           note = sprintf("n = %d, too few for regression", nrow(df)))
  }
}

model_c_preds <- predictions %>% filter(model == "C") %>% select(row_id, prediction_c = prediction)
mech_c <- mech_base %>%
  filter(!(central_urea_censored %in% TRUE), !(central_glucose_censored %in% TRUE),
         is.finite(urea_mmol_l), is.finite(glucose_mmol_l)) %>%
  inner_join(model_c_preds, by = "row_id") %>%
  mutate(c_residual = target - prediction_c) %>%
  filter(is.finite(c_residual))

mech_mc_hi <- mech_mc %>% filter(central_glucose_mgdl <= GLUCOSE_CAP_MGDL)
mech_c_hi  <- mech_c  %>% filter(central_glucose_mgdl <= GLUCOSE_CAP_MGDL)
cat(sprintf("
[11.5] Post hoc glucose restriction (<= %d mg/dL) drops %d of %d rows (MC residual set) and %d of %d rows (Model C residual set).
",
            GLUCOSE_CAP_MGDL, nrow(mech_mc) - nrow(mech_mc_hi), nrow(mech_mc),
            nrow(mech_c) - nrow(mech_c_hi), nrow(mech_c)))

mechanism <- bind_rows(
  run_mech(mech_mc,    "mc_residual", LAB_MC, SUBSET_ALL),
  run_mech(mech_c,     "c_residual",  LAB_C,  SUBSET_ALL),
  run_mech(mech_mc_hi, "mc_residual", LAB_MC, SUBSET_POSTHOC),
  run_mech(mech_c_hi,  "c_residual",  LAB_C,  SUBSET_POSTHOC)
)
write_table(mechanism, "mechanism_urea_glucose")

censoring_log <- tibble(
  variable = c("central_urea_mgdl", "central_glucose_mgdl"),
  n_censored_excluded = c(n_urea_censored, n_glucose_censored),
  n_missing_uncensored = c(n_urea_missing, n_glucose_missing),
  n_used_mc_model = nrow(mech_mc)
)
write_csv(censoring_log, file.path(PATHS$logs, "mechanism_censoring.csv"))

cat("\n[11.5] Mechanism regression (S_all, censored urea/glucose excluded, see output/logs/mechanism_censoring.csv):\n")
print(mechanism)

cat("\n05_additional.R complete.\n")
