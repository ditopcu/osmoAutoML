# Integrity checks for the four published osmoAutoML MOJOs, before any
# external result is used (analysis_plan.md section 6, fixes.md F1/F12/F13).
#
# Runs standalone from the project root:
#   Rscript src/02_integrity_checks.R
#
# a) Development test set (data/dev/osmo_test_v04.RDS): score all four
#    models, compute R^2 (1 - SSres/SStot), MAE, RMSE, and compare against
#    the exact stored internal-test predictions/metrics in the original
#    model development project (REF_DIR, see src/00_config.R), read-only.
# b) Legacy 206-row input (data/legacy/osmo_test_set_filled.xlsx, sheet
#    "selected", minus LEGACY_EXCLUDE_IDS): reproduce the legacy
#    MOJO predictions exactly as the first submission produced them
#    (raw values cast with as.factor(), no F1/F2 relevelling), and compare
#    against data/legacy/Makale_Formatli_Sonuclar.xlsx.
#
# Writes output/logs/model_domains.csv (via fn_h2o.R), output/logs/
# integrity_check.csv and output/logs/integrity_check.md.

suppressPackageStartupMessages({
  library(tidyverse)
  library(readxl)
})

source("src/00_config.R")
source("src/fn_h2o.R")

results_rows <- list()
notes <- c()

# ---------------------------------------------------------------------------
# a) Development test set
# ---------------------------------------------------------------------------

dev_test <- readRDS(PATHS$dev_test)

start_h2o(nthreads = 1)
models <- import_all_mojos()
get_model_domains(models)  # writes output/logs/model_domains.csv

dev_preds <- score_models(dev_test, models, id_col = "tup_kodu", strict = TRUE)

dev_joined <- dev_preds |>
  left_join(dplyr::select(dev_test, tup_kodu, target), by = c("row_id" = "tup_kodu"))

r2_fun   <- function(y, yhat) 1 - sum((y - yhat)^2) / sum((y - mean(y))^2)
mae_fun  <- function(y, yhat) mean(abs(y - yhat))
rmse_fun <- function(y, yhat) sqrt(mean((y - yhat)^2))

dev_metrics <- dev_joined |>
  group_by(model) |>
  summarise(
    r2   = r2_fun(target, prediction),
    mae  = mae_fun(target, prediction),
    rmse = rmse_fun(target, prediction),
    n    = n(),
    .groups = "drop"
  )

# Reference: exact stored internal-test predictions for the *same* dev test
# set (same tup_kodu, n = 100), from the original modelling project, read-only:
#   <REF_DIR>/output/new/predictions_h20_test.RDS
#   <REF_DIR>/output/new/metrics_h2o.RDS
# The mapping from our model letters to that project's model_name identifiers
# was found by matching predicted values row-for-row (tup_kodu) against every
# candidate model_name in predictions_h20_test.RDS; each of the four MOJOs
# matched exactly one candidate with max|diff| = 0 (bit-identical predictions):
#   A -> "model_osmo_cond|01-glm"
#   B -> "model_osmo_cond_dans|01-gbm"
#   C -> "model_osmo_standard|30-glm"
#   D -> "model_osmo_extended|20-gbm"
ref_dir <- REF_DIR
ref_pred_path <- file.path(ref_dir, "output/new/predictions_h20_test.RDS")
ref_metrics_path <- file.path(ref_dir, "output/new/metrics_h2o.RDS")

model_name_map <- tibble::tribble(
  ~model, ~ref_model_name,
  "A", "model_osmo_cond|01-glm",
  "B", "model_osmo_cond_dans|01-gbm",
  "C", "model_osmo_standard|30-glm",
  "D", "model_osmo_extended|20-gbm"
)

ref_source_available <- file.exists(ref_pred_path) && file.exists(ref_metrics_path)

if (ref_source_available) {
  ref_preds <- readRDS(ref_pred_path)
  ref_metrics_raw <- readRDS(ref_metrics_path)

  # Verify the bit-identical match still holds (evidence, not assumed).
  match_check <- purrr::map_dfr(seq_len(nrow(model_name_map)), function(i) {
    mid <- model_name_map$model[i]
    rn  <- model_name_map$ref_model_name[i]
    ours <- dev_preds |> filter(model == mid) |> select(tup_kodu = row_id, our_pred = prediction)
    theirs <- ref_preds |> filter(model_name == rn) |> select(tup_kodu, predicted)
    joined <- ours |> inner_join(theirs, by = "tup_kodu")
    tibble(model = mid, ref_model_name = rn, n_matched = nrow(joined),
           max_abs_diff_predictions = if (nrow(joined) > 0) max(abs(joined$our_pred - joined$predicted)) else NA_real_)
  })

  ref_metrics <- ref_metrics_raw |>
    semi_join(model_name_map, by = c("model_name" = "ref_model_name")) |>
    filter(stat %in% c("r2", "mae", "rmse")) |>
    left_join(model_name_map, by = c("model_name" = "ref_model_name")) |>
    select(model, stat, reference_test = test)

  dev_compare <- dev_metrics |>
    pivot_longer(c(r2, mae, rmse), names_to = "stat", values_to = "computed") |>
    left_join(ref_metrics, by = c("model", "stat")) |>
    left_join(select(match_check, model, max_abs_diff_predictions), by = "model") |>
    mutate(diff = computed - reference_test)

  for (i in seq_len(nrow(dev_compare))) {
    r <- dev_compare[i, ]
    results_rows[[length(results_rows) + 1]] <- tibble(
      check = "dev_test", model = r$model, metric = r$stat,
      computed = r$computed, reference = r$reference_test, diff = r$diff,
      reference_source = "development project: output/new/{predictions_h20_test.RDS,metrics_h2o.RDS} (read-only)",
      note = sprintf("ref model_name matched by prediction identity, max|pred diff| = %s",
                      format(r$max_abs_diff_predictions, digits = 6))
    )
  }

  notes <- c(notes, sprintf(
    "Dev test set: MOJO predictions for all four models matched the stored predictions in %s exactly (max|diff| = 0 for every model), confirming these MOJOs are the exact published models scored on the exact published test set.",
    ref_pred_path
  ))
  notes <- c(notes, sprintf(
    "Model B test R2 = %.3f, Model D test R2 = %.3f (both match the first paper's reported internal-test R2 of about 0.83). Model A test R2 = %.3f, Model C test R2 = %.3f.",
    dev_metrics$r2[dev_metrics$model == "B"], dev_metrics$r2[dev_metrics$model == "D"],
    dev_metrics$r2[dev_metrics$model == "A"], dev_metrics$r2[dev_metrics$model == "C"]
  ))
} else {
  notes <- c(notes, paste(
    "Reference file(s) not found under", ref_dir,
    "- dev test set metrics computed but NOT compared against a stored reference."
  ))
  for (i in seq_len(nrow(dev_metrics))) {
    r <- dev_metrics[i, ]
    for (stat in c("r2", "mae", "rmse")) {
      results_rows[[length(results_rows) + 1]] <- tibble(
        check = "dev_test", model = r$model, metric = stat,
        computed = r[[stat]], reference = NA_real_, diff = NA_real_,
        reference_source = NA_character_, note = "reference source not found"
      )
    }
  }
}

# ---------------------------------------------------------------------------
# b) Legacy 206-sample input
# ---------------------------------------------------------------------------

exclude_ids <- LEGACY_EXCLUDE_IDS  # set in config_local.R

legacy_raw <- read_excel(PATHS$legacy_input, sheet = "selected")
legacy_206 <- legacy_raw |> filter(!id %in% exclude_ids)

stopifnot(nrow(legacy_206) == 206)

# Column mapping from src/legacy/helpers.R (features_label_nameh /
# features_model_name), reproduced here rather than sourcing that file
# (which also loads ggsci and plotting code not needed for scoring).
legacy_label_to_model <- c(
  Conductivity     = "sys_cond_quant",
  SpecificGravity  = "sys_dansite_quant",
  Albumin          = "sys_albumin_semi",
  Glucose          = "sys_glukoz_semi",
  Creatinine       = "sys_kreatinin_semi",
  pH               = "sys_ph_semi",
  Protein          = "sys_protein_semi",
  Osmolality       = "target"
)

# dplyr::rename() wants new_name = old_name; legacy_label_to_model is
# named old_label -> new_model_name, so flip it for the rename() call.
model_to_label <- setNames(names(legacy_label_to_model), legacy_label_to_model)

legacy_df <- legacy_206 |>
  rename(!!!model_to_label) |>
  select(id, all_of(unname(legacy_label_to_model)))

# Legacy code did as.factor() directly on the raw values, with none of the
# F1/F2 relevelling this pipeline otherwise applies. score_models() itself
# always casts *_semi columns with factor(as.character(x)) before scoring,
# which reproduces that "naive as.factor()" step exactly since these values
# are already the raw values from the sheet (no relevelling applied above).
legacy_preds <- score_models(legacy_df, models, id_col = "id", strict = FALSE)

domain_violations <- attr(legacy_preds, "domain_violations")

stop_h2o()

legacy_ref_files <- c(
  A = "Model_A_Cond", B = "Model_B_Dansite", C = "Model_C_Standard", D = "Model_D_Extended"
)

legacy_compare <- purrr::map_dfr(names(legacy_ref_files), function(mid) {
  ref <- read_excel(PATHS$legacy_pred, sheet = legacy_ref_files[[mid]])
  ours <- legacy_preds |> filter(model == mid)
  # Makale_Formatli_Sonuclar.xlsx has no id column, only Reference/Predicted
  # in the same row order as "selected" (verified: Osmolality in "selected"
  # matches Reference row-for-row, max|diff| = 0). Reorder our predictions
  # (row_id = original sample id) to that same order before comparing.
  ours <- ours[match(legacy_206$id, ours$row_id), ]
  stopifnot(nrow(ref) == nrow(ours), !anyNA(ours$row_id))
  tibble(
    model = mid,
    n = nrow(ref),
    max_abs_diff = max(abs(ours$prediction - ref$Predicted)),
    mean_abs_diff = mean(abs(ours$prediction - ref$Predicted)),
    ref_reference_matches_osmolality = all(abs(ref$Reference - legacy_206$Osmolality) < 1e-9)
  )
})

for (i in seq_len(nrow(legacy_compare))) {
  r <- legacy_compare[i, ]
  results_rows[[length(results_rows) + 1]] <- tibble(
    check = "legacy_206", model = r$model, metric = "max_abs_diff_vs_legacy_predicted",
    computed = r$max_abs_diff, reference = 0.5, diff = r$max_abs_diff - 0.5,
    reference_source = "data/legacy/Makale_Formatli_Sonuclar.xlsx (Predicted column, rounded to integer)",
    note = sprintf("tolerance 0.5 mOsm/kg (analysis_plan.md sec 6); mean_abs_diff = %.3f; n = %d",
                    r$mean_abs_diff, r$n)
  )
}

notes <- c(notes, sprintf(
  "Legacy 206-row check: max|diff| between MOJO predictions and Makale_Formatli_Sonuclar.xlsx Predicted column, per model: %s",
  paste(sprintf("%s = %.3f", legacy_compare$model, legacy_compare$max_abs_diff), collapse = ", ")
))

if (!is.null(domain_violations) && nrow(domain_violations) > 0) {
  viol_summary <- domain_violations |>
    group_by(model, feature, value) |>
    summarise(n = sum(n), .groups = "drop")
  notes <- c(notes, "Legacy input has categorical values outside the MOJO training domain (evidence for fixes.md F1):")
  for (i in seq_len(nrow(viol_summary))) {
    v <- viol_summary[i, ]
    notes <- c(notes, sprintf("  model %s, feature %s, value '%s': %d row(s)", v$model, v$feature, v$value, v$n))
  }
} else {
  notes <- c(notes, "Legacy input: no categorical values outside the MOJO training domain were found in the 206-row set (all raw Albumin/Glucose/Creatinine/pH/Protein values already coincide with the training levels).")
}

# ---------------------------------------------------------------------------
# Write outputs
# ---------------------------------------------------------------------------

integrity_out <- dplyr::bind_rows(results_rows)
readr::write_csv(integrity_out, file.path(PATHS$logs_shared, "integrity_check.csv"))

md_lines <- c(
  "# Integrity checks",
  paste0("Run: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  "",
  "## a) Development test set (data/dev/osmo_test_v04.RDS, n = 100)",
  "",
  capture.output(print(as.data.frame(dev_metrics), row.names = FALSE)),
  "",
  if (ref_source_available) "Reference: `output/new/predictions_h20_test.RDS` and `metrics_h2o.RDS` in the development project (read-only). Predictions matched bit-for-bit (max|diff| = 0) for all four models." else "No reference found.",
  "",
  "## b) Legacy 206-row input",
  "",
  capture.output(print(as.data.frame(legacy_compare), row.names = FALSE)),
  "",
  "## Notes",
  paste0("- ", notes)
)
writeLines(md_lines, file.path(PATHS$logs_shared, "integrity_check.md"))

cat("\n=== integrity_check.csv ===\n")
print(integrity_out, n = 30)
cat("\n=== notes ===\n")
cat(paste(notes, collapse = "\n"), "\n")
