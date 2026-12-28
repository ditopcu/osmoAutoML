# Performance tables: analysis_plan.md sections 7-10, 12, and the cohort
# characteristics (Table 1) requested alongside them.
#
# PRIMARY_SET (src/00_config.R, study decision 2026-09-23) = "model": each
# model's (incl. Model C, the primary model) headline result is on its own
# complete-input set within S_all. The common set S_cc is written as the
# sensitivity table. Model-vs-model / model-vs-MC comparisons (vs-MC
# differences, thresholds, subgroups) always use S_cc so every model in those
# tables shares the same denominator, per the same decision.
#
# Run from the project root: Rscript src/04_performance.R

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

write_table <- function(df, name) {
  write_csv(df, file.path(PATHS$tables, paste0(name, ".csv")), na = "")
  write_xlsx(df, file.path(PATHS$tables, paste0(name, ".xlsx")))
}
write_workbook <- function(sheets, name) {
  write_xlsx(sheets, file.path(PATHS$tables, paste0(name, ".xlsx")))
  for (nm in names(sheets)) {
    write_csv(sheets[[nm]], file.path(PATHS$tables, paste0(name, "__", nm, ".csv")), na = "")
  }
}

compute_performance_table <- function(preds_df) {
  preds_df %>%
    group_by(model) %>%
    group_modify(~ compute_metrics(.x$reference, .x$prediction, .x$patient_key)) %>%
    ungroup()
}

# ---------------------------------------------------------------------------
# 7. Performance measures: primary set (PRIMARY_SET) and the other set
#    (written as a sensitivity table).
# ---------------------------------------------------------------------------

stopifnot(PRIMARY_SET %in% c("common", "model"))
primary_col  <- if (PRIMARY_SET == "common") "in_s_cc" else "in_s_all"
other_col    <- if (PRIMARY_SET == "common") "in_s_all" else "in_s_cc"
primary_desc <- if (PRIMARY_SET == "common") "S_cc (common set, all 7 inputs present)" else "each model's own complete-input set within S_all"
other_desc   <- if (PRIMARY_SET == "common") "each model's own complete-input set within S_all" else "S_cc (common set, all 7 inputs present)"

preds_primary <- predictions %>% filter(.data[[primary_col]])
preds_other   <- predictions %>% filter(.data[[other_col]])
preds_common  <- predictions %>% filter(in_s_cc) # always S_cc, used for cross-model comparisons below

performance_primary <- compute_performance_table(preds_primary) %>%
  mutate(set = "primary", set_definition = primary_desc, .before = 1)
performance_other <- compute_performance_table(preds_other) %>%
  mutate(set = "sensitivity_other_set", set_definition = other_desc, .before = 1)

write_table(performance_primary, "performance_primary_set")
write_table(performance_other, "performance_sensitivity_other_set")

cat(sprintf("\n[7] Performance: primary set = %s (PRIMARY_SET = '%s').\n", primary_desc, PRIMARY_SET))
print(performance_primary %>% select(model, n, within_mab_pct, ba_mean_pct_diff, pb_slope, pb_intercept, cal_slope, r2))

# ---------------------------------------------------------------------------
# 8. vs-MC differences (within-MAB, MAE). Always on the common set S_cc, per
#    the 2026-09-23 decision, so model and MC are compared on identical rows.
# ---------------------------------------------------------------------------

mc_common <- preds_common %>% filter(model == "MC") %>%
  select(row_id, patient_key, reference, prediction_mc = prediction)

vs_mc <- MODELS$model %>%
  map_dfr(function(m) {
    md <- preds_common %>% filter(model == m) %>% select(row_id, reference, prediction_model = prediction)
    joined <- inner_join(md, mc_common, by = c("row_id", "reference"))
    res <- compute_vs_mc(joined$reference, joined$prediction_model, joined$prediction_mc, joined$patient_key)
    mutate(res, model = m, .before = 1)
  }) %>%
  mutate(set_definition = "S_cc (common set)", .after = model)

write_table(vs_mc, "vs_mc_differences")
cat("\n[8] vs-MC differences (S_cc):\n")
print(vs_mc)

# ---------------------------------------------------------------------------
# 9. Clinical thresholds: <300 (dilute), >800 (concentrated). All models on
#    S_cc (common set); Model C and MC flagged as main (analysis_plan.md
#    section 9; other models kept for the supplement).
# ---------------------------------------------------------------------------

threshold_defs <- list(
  list(name = "dilute_lt_300", cutoff = THRESH_DILUTE, direction = "below"),
  list(name = "concentrated_gt_800", cutoff = THRESH_CONCENTRATED, direction = "above")
)

compute_thresholds_table <- function(preds_df) {
  models_all <- c(MODELS$model, "MC")
  map_dfr(threshold_defs, function(th) {
    map_dfr(models_all, function(mdl) {
      d <- preds_df %>% filter(model == mdl)
      res <- compute_threshold_metrics(d$reference, d$prediction, th$cutoff, th$direction)
      mutate(res, model = mdl, threshold = th$name, cutoff = th$cutoff, .before = 1)
    })
  })
}

thresholds <- compute_thresholds_table(preds_common) %>%
  mutate(is_main = model %in% c("C", "MC"), set_definition = "S_cc (common set)")

write_table(thresholds, "clinical_thresholds")
cat("\n[9] Clinical thresholds (S_cc), main rows (Model C, MC):\n")
print(thresholds %>% filter(is_main))

# ---------------------------------------------------------------------------
# 10. Subgroups: reference osmolality band, glucosuria, proteinuria, sex, age
#     group. All models on S_cc (common set); Model C is the primary read,
#     others are supplement. n < 10 -> counts only (compute_metrics_safe).
# ---------------------------------------------------------------------------

subgroup_vars <- c("osmo_band", "glucosuria", "proteinuria", "sex", "age_group")

subgroup_one <- function(preds_df, subgroup_var) {
  preds_df %>%
    filter(!is.na(.data[[subgroup_var]])) %>%
    rename(subgroup_value = all_of(subgroup_var)) %>%
    group_by(model, subgroup_value) %>%
    group_modify(~ compute_metrics_safe(.x$reference, .x$prediction, .x$patient_key, min_n = 10)) %>%
    ungroup() %>%
    mutate(subgroup_variable = subgroup_var, .before = subgroup_value)
}

subgroups <- map_dfr(subgroup_vars, ~ subgroup_one(preds_common, .x))

overall <- preds_common %>%
  group_by(model) %>%
  group_modify(~ compute_metrics_safe(.x$reference, .x$prediction, .x$patient_key, min_n = 10)) %>%
  ungroup() %>%
  mutate(subgroup_variable = "Overall", subgroup_value = "All", .before = model)

subgroups <- bind_rows(overall, subgroups) %>%
  mutate(is_main = model == PRIMARY_MODEL, set_definition = "S_cc (common set)") %>%
  arrange(model, subgroup_variable, subgroup_value)

write_table(subgroups, "subgroups")
cat(sprintf("\n[10] Subgroups (S_cc), Model %s (primary):\n", PRIMARY_MODEL))
print(subgroups %>% filter(model == PRIMARY_MODEL) %>% select(subgroup_variable, subgroup_value, n, within_mab_pct))

# ---------------------------------------------------------------------------
# 12. Sensitivity analyses 1, 5 and 6 (2 to 4 removed).
# ---------------------------------------------------------------------------

## 1) One sample per patient key, on the primary-set population.
#    ANALYSIS_VARIANT = "one_per_patient" (src/00_config.R): the pipeline's
#    primary-set population already has one row per patient_key (the filter
#    was applied upstream in src/03_score.R), so slice_min() here is a no-op
#    and this sensitivity analysis is identical to the main analysis in this
#    variant. Written anyway (not dropped), flagged in its `note` column.
if (!isTRUE(ROWS_ARE_DISTINCT_PATIENTS)) {
sens1_note <- if (ANALYSIS_VARIANT == "one_per_patient") {
  "ANALYSIS_VARIANT = 'one_per_patient': redundant in this variant, identical to the main analysis (the primary-set population already has one row per patient_key)."
} else {
  NA_character_
}

sens1 <- predictions %>%
  filter(.data[[primary_col]]) %>%
  group_by(model, patient_key) %>%
  slice_min(sample_no, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  group_by(model) %>%
  group_modify(~ compute_metrics(.x$reference, .x$prediction, .x$patient_key)) %>%
  ungroup() %>%
  mutate(set_definition = paste0(primary_desc, ", one row per patient_key (lowest sample_no)"),
         note = sens1_note)

if (ANALYSIS_VARIANT == "one_per_patient") {
  cat("\n[12] Sensitivity 1: redundant in variant 'one_per_patient' (identical to the main analysis), written anyway with a note.\n")
}
} else {
  cat("\n[12] Sensitivity 1 not produced: ROWS_ARE_DISTINCT_PATIENTS = TRUE (identical to the primary analysis).\n")
}

## 2) (removed 2026-11-29) "Discrepant duplicates kept": both duplicate sample
##    numbers now use keep_first in DUPLICATE_RULES, so it equals the primary
##    analysis. Numbering of sens1 is unchanged.

## 3) (removed 2026-11-28) "Late batch excluded": with the v4 raw file every
##    sample has pH and SG, so there is no late batch and this analysis would
##    equal the common set S_cc. Numbering of sens1 is unchanged.

## 4) (removed 2026-12-17) Pediatric descriptive table, dropped by study decision.
##    Numbering of sens1 is unchanged. Sens 5 and 6 below are new.

post_hoc_note <- "post hoc, added 2026-12-17 during manuscript revision after the external results were known"
all_models <- c(MODELS$model, "MC")
preds_prim_all <- predictions %>% filter(in_s_all)

## 5) Primary outcome at stricter allowable-bias limits (post hoc).
#    All models on the primary set (in_s_all), same seed and N_BOOT. Paired
#    difference Model C minus MC on the common set S_cc at each limit.
mab_limits <- tibble::tribble(
  ~limit_name,                     ~limit_pct,
  "primary (0.375 x sqrt)",         MAB_PCT,
  "desirable (0.25 x sqrt)",        MAB_PCT_DESIRABLE,
  "optimum (0.125 x sqrt)",         MAB_PCT_OPTIMUM
)

sens5 <- map_dfr(seq_len(nrow(mab_limits)), function(i) {
  lim <- mab_limits$limit_pct[i]
  map_dfr(all_models, function(m) {
    d <- preds_prim_all %>% filter(model == m)
    compute_metrics(d$reference, d$prediction, d$patient_key, mab_pct = lim) %>%
      mutate(model = m, limit_name = mab_limits$limit_name[i], limit_pct = lim, .before = 1)
  })
}) %>%
  mutate(set_definition = primary_desc, note = post_hoc_note)

mc_cc_s5 <- preds_common %>% filter(model == "MC") %>%
  select(row_id, patient_key, reference, prediction_mc = prediction)
md_cc_s5 <- preds_common %>% filter(model == PRIMARY_MODEL) %>%
  select(row_id, reference, prediction_model = prediction)
joined_s5 <- inner_join(md_cc_s5, mc_cc_s5, by = c("row_id", "reference"))

sens5_c_vs_mc <- map_dfr(seq_len(nrow(mab_limits)), function(i) {
  lim <- mab_limits$limit_pct[i]
  compute_vs_mc(joined_s5$reference, joined_s5$prediction_model, joined_s5$prediction_mc,
                joined_s5$patient_key, mab_pct = lim) %>%
    mutate(model = PRIMARY_MODEL, limit_name = mab_limits$limit_name[i], limit_pct = lim, .before = 1)
}) %>%
  mutate(set_definition = "S_cc (common set)", note = post_hoc_note)

## 6) Performance by strip pH category (post hoc). Primary set, all five
#    models. predictions.rds has no pH column: join sys_ph_semi from
#    analysis_data by row_id (row count must not change).
n_before_ph <- nrow(preds_prim_all)
preds_ph <- preds_prim_all %>%
  left_join(dat %>% select(row_id, sys_ph_semi), by = "row_id")
stopifnot(nrow(preds_ph) == n_before_ph)

sens6 <- preds_ph %>%
  filter(!is.na(sys_ph_semi)) %>%
  group_by(model, sys_ph_semi) %>%
  group_modify(~ compute_metrics_safe(.x$reference, .x$prediction, .x$patient_key, min_n = 10)) %>%
  ungroup() %>%
  mutate(ph_category = as.character(sys_ph_semi), .before = sys_ph_semi) %>%
  select(-sys_ph_semi) %>%
  arrange(model, suppressWarnings(as.numeric(ph_category))) %>%
  mutate(set_definition = primary_desc,
         note = paste0(post_hoc_note, ". pH category 7.5 means 7.5 and above. n < 10: counts only"))

sens_list <- list(sens5_mab_limits = sens5,
                  sens5_mab_limits_c_vs_mc = sens5_c_vs_mc,
                  sens6_by_ph = sens6)
if (!isTRUE(ROWS_ARE_DISTINCT_PATIENTS)) {
  sens_list <- c(list(sens1_one_sample_per_patient = sens1), sens_list)
}
write_workbook(sens_list, "sensitivity_analyses")

cat("\n[12] Sensitivity 5 (stricter limits, post hoc), within-limit %:\n")
print(sens5 %>% select(model, limit_pct, n, within_mab_pct, within_mab_pct_lo, within_mab_pct_hi))
print(sens5_c_vs_mc %>% select(limit_pct, n, diff_within_mab_pct, diff_within_mab_pct_lo, diff_within_mab_pct_hi))
cat("\n[12] Sensitivity 6 (by pH category, post hoc):\n")
print(sens6 %>% select(model, ph_category, n, within_mab_pct), n = Inf)

# ---------------------------------------------------------------------------
# Cohort characteristics (Table 1 style): age, sex, reference, model inputs,
# strip categories. Reported for both S_all and S_cc.
# ---------------------------------------------------------------------------

fmt_med_iqr <- function(x, digits = 0) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_character_)
  fmt <- paste0("%.", digits, "f [%.", digits, "f-%.", digits, "f]")
  sprintf(fmt, stats::median(x), stats::quantile(x, 0.25), stats::quantile(x, 0.75))
}

table1_continuous <- function(flag, var, label, transform = identity, digits = 0) {
  x <- transform(dat[[var]][flag])
  x <- x[is.finite(x)]
  tibble(variable = label, level = NA_character_, n = length(x), statistic = fmt_med_iqr(x, digits))
}

table1_categorical <- function(flag, var, label) {
  x <- dat[[var]][flag]
  tab <- table(x, useNA = "no")
  n_total <- sum(tab)
  if (n_total == 0) return(tibble(variable = label, level = NA_character_, n = 0L, statistic = NA_character_))
  tibble(variable = label, level = names(tab), n = as.integer(tab),
         statistic = sprintf("%d (%.1f%%)", as.integer(tab), 100 * as.integer(tab) / n_total))
}

build_table1 <- function(flag) {
  bind_rows(
    table1_continuous(flag, "age_years", "Age, years", digits = 0),
    table1_categorical(flag, "sex", "Sex"),
    table1_continuous(flag, "target", "Reference (Knauer) osmolality, mOsm/kg", digits = 0),
    table1_continuous(flag, "sys_cond_quant", "Conductivity, mS/cm", digits = 2),
    table1_continuous(flag, "sys_dansite_quant", "Specific gravity", transform = function(x) x / 1000, digits = 3),
    table1_categorical(flag, "sys_protein_semi", "Protein (strip category)"),
    table1_categorical(flag, "sys_albumin_semi", "Albumin (strip category)"),
    table1_categorical(flag, "sys_kreatinin_semi", "Creatinine (strip category)"),
    table1_categorical(flag, "sys_glukoz_semi", "Glucose (strip category)"),
    table1_categorical(flag, "sys_ph_semi", "pH (strip category)")
  )
}

table1 <- bind_rows(
  build_table1(dat$in_s_all) %>% mutate(population = sprintf("S_all (n = %d)", sum(dat$in_s_all)), .before = 1),
  build_table1(dat$in_s_cc)  %>% mutate(population = sprintf("S_cc (n = %d)",  sum(dat$in_s_cc)),  .before = 1)
)

write_table(table1, "cohort_characteristics")
cat("\nCohort characteristics table written (S_all and S_cc).\n")

cat("\n04_performance.R complete.\n")
