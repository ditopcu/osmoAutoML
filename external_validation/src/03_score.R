# Score analysis_data.rds with the four published MOJOs plus the manufacturer
# calculation (MC). Writes data/processed/<variant>/predictions.rds (+.csv).
#
# This is also the one place ANALYSIS_VARIANT (src/00_config.R) is applied:
# fn_apply_variant_filter() (src/fn_data.R) is called right after reading the
# shared analysis_data.rds, before any model-specific complete-input set is
# built, and the variant-filtered data is re-saved under
# data/processed/<variant>/ so 04-06 read it (and predictions.rds) from
# there with no further changes. Writes
# output/<variant>/tables/flow_variant.csv (counts before/after the
# one-per-patient step for S_all, S_cc, Model C set).
#
# Every row that has the inputs a given model needs is scored, regardless of
# in_s_all/in_s_cc/pediatric - eligibility filtering happens downstream
# (04/05_*.R) so pediatric rows are available for sensitivity analysis 4 and
# both PRIMARY_SET schemes ("common"/S_cc and "model"/S_all-own-set, see
# src/00_config.R) can be built from the same predictions table.
#
# Run from the project root: Rscript src/03_score.R

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(readr)
})

source("src/00_config.R")
source("src/fn_data.R")
source("src/fn_h2o.R")

dat <- readRDS(file.path(PATHS$processed_shared, "analysis_data.rds"))
stopifnot("row_id" %in% names(dat))

model_c_features <- MODELS$features[[which(MODELS$model == "C")]]
variant_result <- fn_apply_variant_filter(
  dat, ANALYSIS_VARIANT, model_c_features,
  file.path(PATHS$tables, "flow_variant.csv")
)
dat <- variant_result$data

cat(sprintf("\nANALYSIS_VARIANT = '%s'. flow_variant.csv:\n", ANALYSIS_VARIANT))
print(variant_result$flow)

saveRDS(dat, file.path(PATHS$processed, "analysis_data.rds"))
write_csv(dat, file.path(PATHS$processed, "analysis_data.csv"), na = "")

start_h2o(nthreads = 1)
models <- import_all_mojos()

pred_list <- list()
for (i in seq_len(nrow(MODELS))) {
  mid   <- MODELS$model[i]
  feats <- MODELS$features[[i]]

  complete <- stats::complete.cases(dat[, feats, drop = FALSE])
  sub <- dat[complete, , drop = FALSE]
  cat(sprintf("Model %s: %d / %d rows have all inputs (%s).\n",
              mid, nrow(sub), nrow(dat), paste(feats, collapse = ", ")))
  if (nrow(sub) == 0) next

  scored <- score_models(sub, models, id_col = "row_id", strict = TRUE)
  scored_mid <- scored[scored$model == mid, ]
  pred_list[[mid]] <- tibble(row_id = scored_mid$row_id, prediction = scored_mid$prediction, model = mid)
}

stop_h2o()

# Manufacturer calculation (MC): 34.294 x conductivity. No h2o needed.
mc_ok <- !is.na(dat$sys_cond_quant)
pred_list[["MC"]] <- tibble(
  row_id     = dat$row_id[mc_ok],
  prediction = MC_FACTOR * dat$sys_cond_quant[mc_ok],
  model      = "MC"
)
cat(sprintf("Model MC: %d / %d rows have sys_cond_quant.\n", sum(mc_ok), nrow(dat)))

preds <- bind_rows(pred_list)

meta_cols <- c("row_id", "sample_no", "patient_key", "target", "in_s_all", "in_s_cc",
               "dup_status", "pediatric", "sex", "age_years", "age_group",
               "osmo_band", "glucosuria", "proteinuria")

predictions <- preds %>%
  left_join(dat[, meta_cols], by = "row_id") %>%
  rename(reference = target) %>%
  select(row_id, sample_no, patient_key, model, prediction, reference,
         in_s_all, in_s_cc, dup_status, pediatric,
         sex, age_years, age_group, osmo_band, glucosuria, proteinuria) %>%
  arrange(model, row_id)

saveRDS(predictions, file.path(PATHS$processed, "predictions.rds"))
write_csv(predictions, file.path(PATHS$processed, "predictions.csv"))

cat("\n03_score.R complete. Rows scored per model:\n")
print(count(predictions, model))
cat(sprintf("\nOf which in_s_all: %d, in_s_cc: %d, pediatric: %d (any model, deduplicated by row_id).\n",
            n_distinct(predictions$row_id[predictions$in_s_all]),
            n_distinct(predictions$row_id[predictions$in_s_cc]),
            n_distinct(predictions$row_id[predictions$pediatric %in% TRUE])))
