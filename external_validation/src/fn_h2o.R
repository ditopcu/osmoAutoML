# H2O MOJO scoring utilities for the four published osmoAutoML models.
# Source src/00_config.R before this file (needs PATHS, MODELS, JAVA_OPTS).
#
# Implements fixes F1, F12, F13 (see fixes.md):
#   F1  - stop on any categorical input value outside a model's training domain.
#   F12 - start the JVM with an English/US locale to avoid the Turkish
#         dotted-I bug (Java on a tr_TR / tr-TR locale, e.g. Sys.setenv
#         "_JAVA_OPTIONS" = JAVA_OPTS from 00_config.R).
#   F13 - score with the MOJO (h2o.import_mojo), never h2o.loadModel() on the
#         binary models, which need the exact h2o version that saved them.
#
# Extra environment fact found while writing this file (2026-09-23, not yet
# in fixes.md - add if useful): a project path may contain non-ASCII
# characters. On the analysis
# machine the H2O Java backend mangles those bytes when a MOJO path is sent
# to the JVM (e.g. "ı" -> "1", "ş" -> "_"), and h2o.import_mojo() then
# fails with a Java FileNotFoundException even though the file exists R-side.
# This is independent of the JAVA_OPTS locale fix (F12) and happens even
# with English/US Java options set. The fix used here is to pass the MOJO
# its Windows 8.3 short path (utils::shortPathName()), which is guaranteed
# ASCII-only and resolves to the same file.

suppressPackageStartupMessages(library(h2o))

# --- locale / JVM lifecycle ------------------------------------------------

#' Start H2O with the locale fix (F12) applied before the JVM starts.
#' `...` is passed on to h2o::h2o.init() (e.g. nthreads).
#'
#' F12 fix, as actually implemented (deviates slightly from the literal
#' "Sys.setlocale('LC_ALL','English') inside the scoring code" wording in the
#' task, verified 2026-09-23 - flagging this explicitly):
#'   - The Turkish dotted-I bug lives in the JVM (Java's default Locale drives
#'     case-folding used by H2O/GenModel). Setting "_JAVA_OPTIONS" =
#'     "-Duser.language=en -Duser.country=US" before h2o.init() fixes it at
#'     the source, and is the fix documented by the H2O community for this
#'     exact bug. This is applied below.
#'   - Also calling Sys.setlocale("LC_ALL", "English") in R was tested and
#'     rejected: this machine's default R locale is a full UTF-8 code page
#'     ("Turkish_Türkiye.utf8", i.e. ACP 65001), which is what lets R read/write
#'     paths containing Turkish characters. Switching LC_ALL to "English"
#'     drops the process to a non-UTF-8 code page (1252); R then warns
#'     ("using locale code page other than 65001 may cause problems") and,
#'     confirmed by testing here, cannot switch back to the UTF-8 locale for
#'     the rest of the session. Any subsequent file path containing a Turkish
#'     character then gets
#'     mangled and file I/O fails with "Cannot open file for writing".
#'   - None of the R-side string handling in this file is locale-sensitive
#'     (categorical values are digit/decimal strings like "5.5", "100"; the
#'     domain check is plain string set membership), so there is nothing for
#'     an R-side locale change to fix here. The JVM-side fix above is
#'     sufficient and is what was verified against the MOJOs.
start_h2o <- function(...) {
  # F12: Turkish dotted-I bug. Force English/US for the JVM itself.
  Sys.setenv("_JAVA_OPTIONS" = JAVA_OPTS)
  h2o::h2o.init(...)
  invisible(TRUE)
}

#' Shut down the local H2O cluster.
stop_h2o <- function() {
  suppressWarnings(try(h2o::h2o.shutdown(prompt = FALSE), silent = TRUE))
  invisible(TRUE)
}

# --- path fix for non-ASCII (Turkish) characters ---------------------------

#' Windows 8.3 short path name: pure ASCII, resolves to the same file.
#' Needed to hand MOJO paths to the H2O JVM without hitting the mangled-path
#' bug described above.
.short_path <- function(path) {
  path <- normalizePath(path, mustWork = TRUE)
  utils::shortPathName(path)
}

# --- MOJO import -------------------------------------------------------

#' Import all four published MOJOs listed in MODELS (00_config.R).
#'
#' Returns a named list keyed by MODELS$model ("A".."D"), each element a
#' list(model, mojo_path, mojo_short_path, imported). If h2o.import_mojo()
#' fails for a model, `imported` is FALSE and `model` is NULL; score_models()
#' then falls back to h2o.mojo_predict_df() (the genmodel jar bundled in the
#' MOJO zip) for that model, which needs no running H2O cluster.
import_all_mojos <- function() {
  models <- list()
  for (i in seq_len(nrow(MODELS))) {
    model_id  <- MODELS$model[i]
    mojo_path <- file.path(PATHS$mojo_dir, MODELS$mojo_file[i])
    fp <- .short_path(mojo_path)

    m <- tryCatch(
      h2o::h2o.import_mojo(fp),
      error = function(e) {
        message(
          "h2o.import_mojo() failed for model ", model_id, " (", mojo_path, "): ",
          conditionMessage(e),
          "\nWill fall back to h2o.mojo_predict_df() (genmodel jar) for this model."
        )
        NULL
      }
    )

    models[[model_id]] <- list(
      model           = m,
      mojo_path       = mojo_path,
      mojo_short_path = fp,
      imported        = !is.null(m)
    )
  }
  models
}

# --- domains -------------------------------------------------------------

#' Extract each model's input columns and, for categorical inputs, the
#' training-level domain (the set of factor levels the MOJO was trained on).
#' Writes output/logs/model_domains.csv (shared, variant-independent - this
#' describes the MOJOs, not the data) unless write_csv = FALSE. Only called
#' with write_csv = TRUE from src/02_integrity_checks.R, which runs once.
get_model_domains <- function(models, write_csv = TRUE) {
  rows <- list()
  for (i in seq_len(nrow(MODELS))) {
    model_id <- MODELS$model[i]
    feats    <- MODELS$features[[i]]
    entry    <- models[[model_id]]
    if (is.null(entry) || !entry$imported) next

    mm        <- entry$model
    all_names <- mm@model$names
    doms      <- mm@model$domains
    names(doms) <- all_names

    for (f in feats) {
      is_cat <- !is.null(doms[[f]]) && !all(is.na(doms[[f]]))
      rows[[length(rows) + 1]] <- tibble::tibble(
        model   = model_id,
        feature = f,
        type    = if (is_cat) "categorical" else "numeric",
        levels  = if (is_cat) paste(doms[[f]], collapse = "|") else NA_character_
      )
    }
  }
  out <- dplyr::bind_rows(rows)
  if (write_csv) {
    readr::write_csv(out, file.path(PATHS$logs_shared, "model_domains.csv"))
  }
  out
}

# --- scoring ---------------------------------------------------------------

#' Score a data frame against all four MOJOs.
#'
#' @param df Data frame whose columns use the model feature names:
#'   sys_cond_quant, sys_dansite_quant, sys_protein_semi, sys_glukoz_semi,
#'   sys_ph_semi, sys_albumin_semi, sys_kreatinin_semi. Columns not needed by
#'   a given model are ignored for that model.
#' @param models Named list from import_all_mojos().
#' @param id_col Optional name of a column in df to use as the row id in the
#'   output. Defaults to seq_len(nrow(df)) when NULL or not present.
#' @param strict F1 fix: if TRUE (default), stop with a clear error when any
#'   `*_semi` value in df falls outside a model's training domain. If FALSE,
#'   warn instead and continue (H2O silently treats an out-of-domain level as
#'   missing) - used by the legacy integrity check, where out-of-domain
#'   values are expected and are themselves evidence for F1. Either way, any
#'   violations found are attached to the return value as the
#'   "domain_violations" attribute (model, feature, value, n).
#'
#' @return Long-format tibble: row_id, model, prediction.
score_models <- function(df, models, id_col = NULL, strict = TRUE) {
  stopifnot(is.data.frame(df))

  row_id <- if (!is.null(id_col) && id_col %in% names(df)) df[[id_col]] else seq_len(nrow(df))

  domains <- get_model_domains(models, write_csv = FALSE)

  violations <- list()
  preds      <- list()

  for (i in seq_len(nrow(MODELS))) {
    model_id <- MODELS$model[i]
    feats    <- MODELS$features[[i]]
    entry    <- models[[model_id]]

    missing_feats <- setdiff(feats, names(df))
    if (length(missing_feats) > 0) {
      stop(
        "score_models: model ", model_id, " needs column(s) not present in df: ",
        paste(missing_feats, collapse = ", ")
      )
    }

    sub <- df[, feats, drop = FALSE]

    # F1: cast *_semi inputs to factor and check the training domain.
    semi_cols <- feats[grepl("_semi$", feats)]
    model_bad <- list()
    for (col in semi_cols) {
      sub[[col]] <- factor(as.character(sub[[col]]))
      dom_str <- domains$levels[domains$model == model_id & domains$feature == col]
      dom_levels <- if (length(dom_str) == 1 && !is.na(dom_str)) strsplit(dom_str, "\\|")[[1]] else character(0)

      non_na <- as.character(sub[[col]])[!is.na(sub[[col]])]
      bad_vals <- setdiff(unique(non_na), dom_levels)
      for (b in bad_vals) {
        n_bad <- sum(non_na == b)
        model_bad[[length(model_bad) + 1]] <- tibble::tibble(
          model = model_id, feature = col, value = b, n = n_bad
        )
      }
    }

    if (length(model_bad) > 0) {
      model_bad_df <- dplyr::bind_rows(model_bad)
      violations[[length(violations) + 1]] <- model_bad_df
      msg <- paste0(
        "score_models [F1]: model ", model_id,
        " has categorical value(s) outside its training domain:\n",
        paste(
          sprintf("  %s = '%s' (n = %d)", model_bad_df$feature, model_bad_df$value, model_bad_df$n),
          collapse = "\n"
        )
      )
      if (strict) stop(msg) else warning(msg, call. = FALSE)
    }

    if (isTRUE(entry$imported)) {
      hf      <- h2o::as.h2o(sub)
      pred_hf <- h2o::h2o.predict(entry$model, hf)
      pred    <- as.vector(pred_hf$predict)
    } else {
      # Fallback (see import_all_mojos()): genmodel jar via the mojo zip,
      # no running H2O cluster required.
      pred_df <- h2o::h2o.mojo_predict_df(sub, mojo_zip_path = entry$mojo_path, genmodel_jar_path = NULL)
      pred    <- pred_df$predict
    }

    preds[[model_id]] <- tibble::tibble(row_id = row_id, model = model_id, prediction = pred)
  }

  out <- dplyr::bind_rows(preds)
  if (length(violations) > 0) {
    attr(out, "domain_violations") <- dplyr::bind_rows(violations)
  }
  out
}
