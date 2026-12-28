# Classification of dilute (<300) and concentrated (>800 mOsm/kg) urine after
# linear recalibration (analysis_plan.md, entry of 2026-12-28).
#
# Repeats the 10-fold cross-validation of src/05_additional.R (section 2) with
# the same folds and seed, and keeps the out-of-fold recalibrated estimates.
# Stops if the within-MAB share or the MAE differ from recalibration_cv.
# Thresholds are those of the main analysis and are not re-tuned.
#
# Run from the project root: Rscript src/05c_recalibrated_classification.R

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(readr)
  library(tibble)
})

source("src/00_config.R")
source("src/fn_metrics.R")

N_FOLDS <- 10
N_REPEATS <- 20

predictions <- readRDS(file.path(PATHS$processed, "predictions.rds"))
primary_col <- if (PRIMARY_SET == "common") "in_s_cc" else "in_s_all"
pred_prim <- predictions %>% filter(.data[[primary_col]])

oof_recalibrated <- function(model_id) {
  d <- pred_prim %>% filter(model == model_id, is.finite(reference), is.finite(prediction))
  keys <- unique(d$patient_key)
  set.seed(SEED)
  map_dfr(seq_len(N_REPEATS), function(r) {
    fold_of_key <- setNames(sample(rep(seq_len(N_FOLDS), length.out = length(keys))), keys)
    fold <- fold_of_key[d$patient_key]
    oof <- rep(NA_real_, nrow(d))
    for (f in seq_len(N_FOLDS)) {
      fit <- stats::lm(reference ~ prediction, data = d[fold != f, ])
      oof[fold == f] <- stats::predict(fit, newdata = d[fold == f, ])
    }
    stopifnot(all(is.finite(oof)))
    tibble(model = model_id, repeat_id = r, row_id = d$row_id, reference = d$reference,
           original = d$prediction, recalibrated = oof)
  })
}
oof <- map_dfr(c(MODELS$model, "MC"), oof_recalibrated)

# Same folds as section 2: the stored results must come back exactly.
stored <- read_csv(file.path(PATHS$tables, "recalibration_cv__summary.csv"), show_col_types = FALSE)
check <- oof %>%
  group_by(model, repeat_id) %>%
  summarise(mae = mean(abs(reference - recalibrated)),
            within = 100 * mean(abs(pct_diff(reference, recalibrated)) <= MAB_PCT), .groups = "drop") %>%
  group_by(model) %>%
  summarise(mae = mean(mae), within = mean(within), .groups = "drop") %>%
  left_join(stored, by = "model")
stopifnot(all(abs(check$mae - check$mae_mean) < 1e-6), all(abs(check$within - check$within_mab_pct_mean) < 1e-6))
cat("Check against recalibration_cv: identical.\n")

thr <- tribble(
  ~threshold, ~cutoff, ~direction,
  "dilute_lt_300", THRESH_DILUTE, "below",
  "concentrated_gt_800", THRESH_CONCENTRATED, "above"
)
by_repeat <- pmap_dfr(thr, function(threshold, cutoff, direction) {
  oof %>%
    group_by(model, repeat_id) %>%
    group_modify(~ compute_threshold_metrics(.x$reference, .x$recalibrated, cutoff, direction)) %>%
    ungroup() %>%
    mutate(threshold = threshold, .after = model)
})
recal <- by_repeat %>%
  group_by(model, threshold) %>%
  summarise(across(c(tp, fp, fn, tn, sensitivity_pct, specificity_pct, ppv_pct, npv_pct, kappa),
                   list(mean = mean, min = min, max = max)), .groups = "drop")
unmod <- pmap_dfr(thr, function(threshold, cutoff, direction) {
  oof %>%
    filter(repeat_id == 1) %>%
    group_by(model) %>%
    group_modify(~ compute_threshold_metrics(.x$reference, .x$original, cutoff, direction)) %>%
    ungroup() %>%
    mutate(threshold = threshold, .after = model)
}) %>%
  select(model, threshold, n, n_positive_ref, tp_unmodified = tp, fp_unmodified = fp,
         sensitivity_unmodified = sensitivity_pct, specificity_unmodified = specificity_pct,
         ppv_unmodified = ppv_pct, npv_unmodified = npv_pct)
result <- unmod %>% left_join(recal, by = c("model", "threshold"))
write_csv(result, file.path(PATHS$tables, "recalibrated_classification.csv"), na = "")

bands <- oof %>%
  mutate(band = case_when(reference < THRESH_DILUTE ~ "dilute_lt_300",
                          reference > THRESH_CONCENTRATED ~ "concentrated_gt_800", TRUE ~ "300_to_800")) %>%
  bind_rows(mutate(., band = "all")) %>%
  group_by(model, band, repeat_id) %>%
  summarise(n = n(), diff_unmodified = mean(pct_diff(reference, original)),
            diff_recalibrated = mean(pct_diff(reference, recalibrated)),
            within_unmodified = 100 * mean(abs(pct_diff(reference, original)) <= MAB_PCT),
            within_recalibrated = 100 * mean(abs(pct_diff(reference, recalibrated)) <= MAB_PCT), .groups = "drop") %>%
  group_by(model, band) %>%
  summarise(n = first(n), across(diff_unmodified:within_recalibrated, mean), .groups = "drop")
write_csv(bands, file.path(PATHS$tables, "recalibrated_bands.csv"), na = "")

print(as.data.frame(result %>% select(model, threshold, n_positive_ref, tp_unmodified, fp_unmodified, tp_mean, tp_min, tp_max,
                                      fp_mean, fp_min, fp_max, sensitivity_pct_mean, specificity_pct_mean, ppv_pct_mean)), digits = 4)
print(as.data.frame(bands), digits = 4)
