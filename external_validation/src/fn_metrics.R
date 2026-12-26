# One metrics function used everywhere (fixes.md F11: R2 computed identically
# in every table, no per-script re-implementation). Source 00_config.R before
# this file (needs MAB_PCT, N_BOOT, SEED).
#
# Fixes implemented here:
#   F8  - one constant N_BOOT (00_config.R), cluster bootstrap by patient_key,
#         percentile CI, fixed SEED.
#   F10 - proportion within the minimum allowable bias is named `within_mab_pct`
#         everywhere (not "within LoA").
#   F11 - a single point-estimate function (metrics_point) and a single
#         Passing-Bablok fit function (fit_pb) are reused by every table and
#         every plot; R2 is always 1 - SSres/SStot, never h2o.r2().
#   F16 - Spearman correlation (method = "spearman"), not Pearson.

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
})

# ---------------------------------------------------------------------------
# Cluster bootstrap (F8): resample patient keys with replacement, keep every
# row belonging to a sampled key. Fixed seed set at the start of every call so
# results are identical regardless of what else has touched the RNG earlier in
# the run (needed for the end-to-end determinism check).
# ---------------------------------------------------------------------------

#' List of N_BOOT row-index vectors, each a cluster bootstrap resample.
cluster_boot_indices <- function(patient_key, n_boot = N_BOOT, seed = SEED) {
  set.seed(seed)
  patient_key <- as.character(patient_key)
  keys <- unique(patient_key)
  n_keys <- length(keys)
  key_to_idx <- split(seq_along(patient_key), patient_key)
  lapply(seq_len(n_boot), function(i) {
    samp_keys <- sample(keys, n_keys, replace = TRUE)
    unlist(key_to_idx[samp_keys], use.names = FALSE)
  })
}

#' Generic cluster-bootstrap percentile CI.
#' `data`: a data.frame with a patient-key column (`patient_key_col`).
#' `stat_fun`: function(df) -> named numeric vector (same names every call).
#' Returns list(point, ci_lo, ci_hi, boot) with names matching stat_fun's output.
cluster_bootstrap_ci <- function(data, patient_key_col, stat_fun, n_boot = N_BOOT, seed = SEED) {
  point <- stat_fun(data)
  idx_list <- cluster_boot_indices(data[[patient_key_col]], n_boot = n_boot, seed = seed)
  boot_mat <- t(vapply(idx_list, function(idx) stat_fun(data[idx, , drop = FALSE]), point))
  ci <- apply(boot_mat, 2, stats::quantile, probs = c(0.025, 0.975), na.rm = TRUE)
  if (is.null(dim(ci))) ci <- matrix(ci, nrow = 2, dimnames = list(c("2.5%", "97.5%"), names(point)))
  list(point = point, ci_lo = ci[1, ], ci_hi = ci[2, ], boot = boot_mat)
}

# ---------------------------------------------------------------------------
# Point-estimate metrics (F11: the one place these formulas live).
# ---------------------------------------------------------------------------

#' Percent difference, per analysis_plan.md section 7:
#' (reference - prediction) / mean(reference, prediction) * 100.
pct_diff <- function(reference, prediction) {
  (reference - prediction) / ((reference + prediction) / 2) * 100
}

#' Named numeric vector of point-estimate metrics. No CI here; see
#' compute_metrics() / cluster_bootstrap_ci() for bootstrap CIs.
metrics_point <- function(reference, prediction, mab_pct = MAB_PCT) {
  d <- pct_diff(reference, prediction)
  within_mab_pct   <- mean(abs(d) <= mab_pct) * 100
  ba_mean_pct_diff <- mean(d)
  sd_d             <- stats::sd(d)
  ba_loa_lower     <- ba_mean_pct_diff - 1.96 * sd_d
  ba_loa_upper     <- ba_mean_pct_diff + 1.96 * sd_d

  ss_res <- sum((reference - prediction)^2)
  ss_tot <- sum((reference - mean(reference))^2)
  r2     <- 1 - ss_res / ss_tot
  mae    <- mean(abs(reference - prediction))
  rmse   <- sqrt(mean((reference - prediction)^2))

  spearman_r <- suppressWarnings(stats::cor(reference, prediction, method = "spearman"))

  cal_fit <- tryCatch(stats::lm(reference ~ prediction), error = function(e) NULL)
  cal_slope <- if (!is.null(cal_fit)) unname(stats::coef(cal_fit)[2]) else NA_real_
  cal_in_the_large <- mean(prediction) - mean(reference)

  c(within_mab_pct = within_mab_pct,
    ba_mean_pct_diff = ba_mean_pct_diff,
    ba_loa_lower = ba_loa_lower, ba_loa_upper = ba_loa_upper,
    r2 = r2, mae = mae, rmse = rmse, spearman_r = spearman_r,
    cal_slope = cal_slope, cal_in_the_large = cal_in_the_large)
}

#' Passing-Bablok slope/intercept with analytical 95% CI (mcr::mcreg, PaBa).
#' x = reference, y = prediction (matches src/legacy/helpers.R get_PB_plot()).
fit_pb <- function(reference, prediction) {
  out <- list(slope = NA_real_, slope_lo = NA_real_, slope_hi = NA_real_,
              intercept = NA_real_, intercept_lo = NA_real_, intercept_hi = NA_real_)
  fit <- tryCatch(
    mcr::mcreg(reference, prediction, method.reg = "PaBa", method.ci = "analytical"),
    error = function(e) NULL
  )
  if (is.null(fit)) return(out)
  para <- fit@para
  out$intercept    <- unname(para[1, "EST"]); out$intercept_lo <- unname(para[1, "LCI"]); out$intercept_hi <- unname(para[1, "UCI"])
  out$slope        <- unname(para[2, "EST"]); out$slope_lo     <- unname(para[2, "LCI"]); out$slope_hi     <- unname(para[2, "UCI"])
  out
}

# ---------------------------------------------------------------------------
# Full metrics table row: point estimate + cluster-bootstrap CI (F8) for every
# bootstrappable metric, plus the analytical PB CI. One function, used by
# 04_performance.R and 05_additional.R alike (F11).
# ---------------------------------------------------------------------------

compute_metrics <- function(reference, prediction, patient_key,
                             n_boot = N_BOOT, seed = SEED, mab_pct = MAB_PCT) {
  ok <- is.finite(reference) & is.finite(prediction) & !is.na(patient_key)
  reference <- reference[ok]; prediction <- prediction[ok]; patient_key <- patient_key[ok]
  n <- length(reference)
  if (n < 2) return(tibble(n = n))

  point <- metrics_point(reference, prediction, mab_pct)
  pb <- fit_pb(reference, prediction)

  if (n_boot > 0 && n >= 5) {
    df <- data.frame(reference = reference, prediction = prediction, patient_key = patient_key)
    stat_fun <- function(d) metrics_point(d$reference, d$prediction, mab_pct)
    bc <- cluster_bootstrap_ci(df, "patient_key", stat_fun, n_boot = n_boot, seed = seed)
    lo <- bc$ci_lo; hi <- bc$ci_hi
  } else {
    lo <- setNames(rep(NA_real_, length(point)), names(point)); hi <- lo
  }

  tibble(
    n = n,
    within_mab_pct = point[["within_mab_pct"]], within_mab_pct_lo = lo[["within_mab_pct"]], within_mab_pct_hi = hi[["within_mab_pct"]],
    ba_mean_pct_diff = point[["ba_mean_pct_diff"]], ba_mean_pct_diff_lo = lo[["ba_mean_pct_diff"]], ba_mean_pct_diff_hi = hi[["ba_mean_pct_diff"]],
    ba_loa_lower = point[["ba_loa_lower"]], ba_loa_lower_lo = lo[["ba_loa_lower"]], ba_loa_lower_hi = hi[["ba_loa_lower"]],
    ba_loa_upper = point[["ba_loa_upper"]], ba_loa_upper_lo = lo[["ba_loa_upper"]], ba_loa_upper_hi = hi[["ba_loa_upper"]],
    pb_slope = pb$slope, pb_slope_lo = pb$slope_lo, pb_slope_hi = pb$slope_hi,
    pb_intercept = pb$intercept, pb_intercept_lo = pb$intercept_lo, pb_intercept_hi = pb$intercept_hi,
    r2 = point[["r2"]], r2_lo = lo[["r2"]], r2_hi = hi[["r2"]],
    mae = point[["mae"]], mae_lo = lo[["mae"]], mae_hi = hi[["mae"]],
    rmse = point[["rmse"]], rmse_lo = lo[["rmse"]], rmse_hi = hi[["rmse"]],
    spearman_r = point[["spearman_r"]], spearman_r_lo = lo[["spearman_r"]], spearman_r_hi = hi[["spearman_r"]],
    cal_slope = point[["cal_slope"]], cal_slope_lo = lo[["cal_slope"]], cal_slope_hi = hi[["cal_slope"]],
    cal_in_the_large = point[["cal_in_the_large"]], cal_in_the_large_lo = lo[["cal_in_the_large"]], cal_in_the_large_hi = hi[["cal_in_the_large"]]
  )
}

#' Same as compute_metrics(), but returns n only (no metrics) when the
#' complete-case n is below min_n (analysis_plan.md section 10: subgroups
#' with n < 10 are counts only).
compute_metrics_safe <- function(reference, prediction, patient_key, min_n = 10, ...) {
  ok <- is.finite(reference) & is.finite(prediction)
  n <- sum(ok)
  if (n < min_n) return(tibble(n = n))
  compute_metrics(reference, prediction, patient_key, ...)
}

# ---------------------------------------------------------------------------
# Paired cluster-bootstrap differences vs MC (analysis_plan.md section 8).
# ---------------------------------------------------------------------------

compute_vs_mc <- function(reference, prediction_model, prediction_mc, patient_key,
                           n_boot = N_BOOT, seed = SEED, mab_pct = MAB_PCT) {
  ok <- is.finite(reference) & is.finite(prediction_model) & is.finite(prediction_mc) & !is.na(patient_key)
  reference <- reference[ok]; prediction_model <- prediction_model[ok]
  prediction_mc <- prediction_mc[ok]; patient_key <- patient_key[ok]
  n <- length(reference)
  if (n < 2) return(tibble(n = n))

  stat_fun <- function(d) {
    pm <- metrics_point(d$reference, d$prediction_model, mab_pct)
    pc <- metrics_point(d$reference, d$prediction_mc, mab_pct)
    c(diff_within_mab_pct = unname(pm["within_mab_pct"] - pc["within_mab_pct"]),
      diff_mae            = unname(pm["mae"] - pc["mae"]))
  }
  df <- data.frame(reference = reference, prediction_model = prediction_model,
                    prediction_mc = prediction_mc, patient_key = patient_key)
  point <- stat_fun(df)

  if (n_boot > 0 && n >= 5) {
    bc <- cluster_bootstrap_ci(df, "patient_key", stat_fun, n_boot = n_boot, seed = seed)
    lo <- bc$ci_lo; hi <- bc$ci_hi
  } else {
    lo <- setNames(rep(NA_real_, 2), names(point)); hi <- lo
  }

  tibble(
    n = n,
    diff_within_mab_pct = point[["diff_within_mab_pct"]], diff_within_mab_pct_lo = lo[["diff_within_mab_pct"]], diff_within_mab_pct_hi = hi[["diff_within_mab_pct"]],
    diff_mae = point[["diff_mae"]], diff_mae_lo = lo[["diff_mae"]], diff_mae_hi = hi[["diff_mae"]]
  )
}

# ---------------------------------------------------------------------------
# Clinical thresholds (analysis_plan.md section 9): sens/spec/PPV/NPV/kappa.
# ---------------------------------------------------------------------------

compute_threshold_metrics <- function(reference, prediction, cutoff, direction = c("below", "above")) {
  direction <- match.arg(direction)
  ok <- is.finite(reference) & is.finite(prediction)
  reference <- reference[ok]; prediction <- prediction[ok]

  if (direction == "below") {
    ref_class <- reference < cutoff; pred_class <- prediction < cutoff
  } else {
    ref_class <- reference > cutoff; pred_class <- prediction > cutoff
  }

  tp <- sum(pred_class & ref_class);  fp <- sum(pred_class & !ref_class)
  fn <- sum(!pred_class & ref_class); tn <- sum(!pred_class & !ref_class)
  n_total <- tp + fp + fn + tn

  sens <- if ((tp + fn) > 0) tp / (tp + fn) * 100 else NA_real_
  spec <- if ((tn + fp) > 0) tn / (tn + fp) * 100 else NA_real_
  ppv  <- if ((tp + fp) > 0) tp / (tp + fp) * 100 else NA_real_
  npv  <- if ((tn + fn) > 0) tn / (tn + fn) * 100 else NA_real_

  po <- (tp + tn) / n_total
  pe <- ((tp + fp) * (tp + fn) + (tn + fn) * (tn + fp)) / n_total^2
  kappa <- (po - pe) / (1 - pe)

  tibble(
    n = n_total, n_positive_ref = sum(ref_class), n_negative_ref = sum(!ref_class),
    tp = tp, fp = fp, fn = fn, tn = tn,
    sensitivity_pct = sens, specificity_pct = spec, ppv_pct = ppv, npv_pct = npv, kappa = kappa
  )
}
