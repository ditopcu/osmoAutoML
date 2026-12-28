# Development test set performance (analysis_plan.md, 2026-12-05 second entry).
# Scores the four published MOJOs (A-D) and MC on the development test set
# (data/dev/osmo_test_v04.RDS, n = 100) and computes the same metrics as the
# external analysis (compute_metrics, compute_vs_mc in src/fn_metrics.R).
# Variant-independent. Run from the project root: Rscript src/02b_dev_performance.R
#
# MC on the development set = MC_FACTOR x measured conductivity (sys_cond_quant).
# On the external set MC is the analyzer-reported osmolality.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(writexl)
  library(tibble)
})

source("src/00_config.R")
source("src/fn_h2o.R")
source("src/fn_metrics.R")

dev_test <- readRDS(PATHS$dev_test)
stopifnot(nrow(dev_test) == 100, !anyDuplicated(dev_test$tup_kodu), !anyNA(dev_test$tup_kodu))

start_h2o(nthreads = 1)
models <- import_all_mojos()
dev_preds <- score_models(dev_test, models, id_col = "tup_kodu", strict = TRUE)
stop_h2o()

ref_tbl <- dev_test |> transmute(row_id = tup_kodu, reference = target,
                                 patient_key = as.character(tup_kodu))

mc_preds <- tibble(row_id = dev_test$tup_kodu,
                   prediction = MC_FACTOR * dev_test$sys_cond_quant,
                   model = "MC")

predictions <- bind_rows(dev_preds |> select(row_id, prediction, model), mc_preds) |>
  left_join(ref_tbl, by = "row_id") |>
  left_join(dev_test |> transmute(row_id = tup_kodu, patient_type = as.character(patient_type)),
            by = "row_id") |>
  mutate(model = factor(model, levels = c(MODELS$model, "MC")) |> as.character())
stopifnot(!anyNA(predictions$reference), !anyNA(predictions$prediction))

saveRDS(predictions, file.path(PATHS$processed_shared, "dev_test_predictions.rds"))
write_csv(predictions, file.path(PATHS$processed_shared, "dev_test_predictions.csv"), na = "")

write_table <- function(df, name) {
  write_csv(df, file.path(PATHS$tables_shared, paste0(name, ".csv")), na = "")
  write_xlsx(df, file.path(PATHS$tables_shared, paste0(name, ".xlsx")))
}

set_def <- "development test set (data/dev/osmo_test_v04.RDS)"

performance <- c(MODELS$model, "MC") |>
  map_dfr(function(m) {
    d <- predictions |> filter(model == m)
    compute_metrics(d$reference, d$prediction, d$patient_key) |> mutate(model = m, .before = 1)
  }) |>
  mutate(set = "development_test", set_definition = set_def, .before = 1)
write_table(performance, "dev_test_performance")

mc_d <- predictions |> filter(model == "MC") |> select(row_id, prediction_mc = prediction)
vs_mc <- MODELS$model |>
  map_dfr(function(m) {
    d <- predictions |> filter(model == m) |> select(row_id, reference, patient_key, prediction_model = prediction) |>
      inner_join(mc_d, by = "row_id")
    compute_vs_mc(d$reference, d$prediction_model, d$prediction_mc, d$patient_key) |>
      mutate(model = m, .before = 1)
  }) |>
  mutate(set_definition = set_def, .after = model)
write_table(vs_mc, "dev_test_vs_mc")

pt <- table(dev_test$patient_type)
log_lines <- c(
  "# Development test set performance log",
  paste0("Run: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "",
  sprintf("- n = %d (tup_kodu unique, each row its own bootstrap cluster)", nrow(dev_test)),
  "- patient_type counts: " |> paste0(paste(sprintf("%s %d of %d", names(pt), as.integer(pt), nrow(dev_test)), collapse = ", ")),
  sprintf("- MC on the development set = %s x measured conductivity (sys_cond_quant). On the external set MC is the analyzer-reported osmolality.", format(MC_FACTOR)),
  sprintf("- Bootstrap: %d resamples, percentile, seed %d (same as the external analysis).", N_BOOT, SEED),
  "- Models A-D scored with the same score_models() call as src/02_integrity_checks.R (strict = TRUE), which proves equality with the stored 2021 predictions.",
  "",
  "## Performance",
  capture.output(print(as.data.frame(performance |> select(model, n, within_mab_pct, within_mab_pct_lo, within_mab_pct_hi, mae, r2, cal_slope, pb_slope, ba_mean_pct_diff)), row.names = FALSE)),
  "",
  "## Difference versus MC",
  capture.output(print(as.data.frame(vs_mc), row.names = FALSE))
)
dir.create(PATHS$logs_shared, showWarnings = FALSE, recursive = TRUE)
writeLines(log_lines, file.path(PATHS$logs_shared, "dev_test_performance_log.md"))
cat(log_lines, sep = "\n")
cat("\n02b_dev_performance.R complete.\n")
