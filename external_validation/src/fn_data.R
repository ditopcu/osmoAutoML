# Reusable functions for data preparation (01_prepare_data.R).
# Source 00_config.R before this file. Do not rename PATHS/MODELS/constants.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(readxl)
  library(writexl)
  library(tibble)
})

# ---- Training category levels (from data/dev/osmo_train_v04.RDS factor levels) ----
# Hard-coded here because they must match the MOJO domain exactly; verified against
# the RDS in exploration and re-checked at run time by fn_check_training_levels().
TRAIN_LEVELS <- list(
  sys_protein_semi   = c("0", "15", "30", "100", "300", "1000"),
  sys_albumin_semi   = c("0", "30", "80", "150", "500"),
  sys_kreatinin_semi = c("10", "50", "100", "200"),
  sys_glukoz_semi    = c("0", "50", "100", "250", "500", "2000"),
  sys_ph_semi        = c("5", "5.5", "6", "6.5", "7", "7.5")
)

#' Verify TRAIN_LEVELS still matches the development training set.
#' Stops the run with a clear message if they have drifted apart.
fn_check_training_levels <- function(train_path = PATHS$dev_train) {
  train <- readRDS(train_path)
  mismatches <- character(0)
  for (col in names(TRAIN_LEVELS)) {
    if (!col %in% names(train)) {
      mismatches <- c(mismatches, paste0(col, ": column not found in ", train_path))
      next
    }
    actual <- levels(as.factor(train[[col]]))
    expected <- TRAIN_LEVELS[[col]]
    if (!setequal(actual, expected)) {
      mismatches <- c(mismatches, sprintf(
        "%s: expected {%s}, found {%s}", col,
        paste(expected, collapse = ","), paste(actual, collapse = ",")
      ))
    }
  }
  if (length(mismatches) > 0) {
    stop("Training level mismatch (fix TRAIN_LEVELS in src/fn_data.R):\n  ",
         paste(mismatches, collapse = "\n  "))
  }
  invisible(TRUE)
}

# ---- Raw sheet column map (0-based positions), v4 and v5 layout (identical) ----
# First sheet (by position since v5: v4 named it Sheet2, v5 names it Sheet1), row 1 = group labels (UN above column 7, KNAUER above 25, PURE above 26),
# row 2 = headers, data from row 3. Positions verified against the headers by
# fn_check_raw_headers() at run time.
RAW_COLS <- list(
  sample_no          = 0,
  age                = 1,
  sex                = 2,
  department         = 3,
  comorbidity        = 4,
  medication         = 5,
  strip_protein      = 6,
  ph_raw             = 7,  # pH, yellow-filled, authoritative
  sg_raw             = 8,  # SG, x1000 scale (e.g. 1014), authoritative
  strip_glucose      = 9,  # GLUKOZ from LIS, strip category, authoritative
  strip_albumin      = 10,
  strip_creatinine   = 11,
  strip_urobilinogen = 12,
  strip_bilirubin    = 13,
  strip_glucose_old  = 14, # old strip glucose column, superseded by strip_glucose; read only for the logged agreement cross-tab
  strip_ketone       = 15,
  refl_protein       = 16,
  refl_albumin       = 17,
  refl_creatinine    = 18,
  refl_urobilinogen  = 19,
  refl_bilirubin     = 20,
  refl_glucose       = 21,
  refl_ketone        = 22,
  sysmex_osm         = 23, # UN group: Sysmex reported osmolality
  knauer_osm         = 24, # KNAUER group: reference osmolality
  calc_osm           = 25, # PURE group: manufacturer-calculated osmolality
  central_protein    = 26,
  central_albumin    = 27,
  central_creatinine = 28,
  central_glucose    = 29,
  central_na         = 30,
  central_urea       = 31,
  central_bun        = 32
)

# Expected header text per 0-based position (upper-cased, whitespace-squished,
# Unicode-normalized to NFC and with Turkish letters transliterated, so the
# check does not depend on the file's normalization form).
RAW_HEADER_EXPECT <- list(
  "0" = "ORNEK NO", "6" = "PROTEIN MG/DL", "7" = "PH", "8" = "SG", "9" = "GLUKOZ",
  "14" = "GLUKOZ MG/DL", "23" = "OSMOLARITE", "24" = "OSMOLARITE", "25" = "OSMOLARITE HESAP",
  "26" = "PROTEIN MG/DL", "30" = "NA MMOL/L"
)
RAW_LABEL_EXPECT <- list("6" = "UN", "24" = "KNAUER", "25" = "PURE")

fn_norm_header <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "NFD; [:Nonspacing Mark:] Remove; NFC; Latin-ASCII")
  x <- stringr::str_squish(stringr::str_to_upper(x))
  x
}

#' Stop if the column positions in RAW_COLS no longer match the file headers.
fn_check_raw_headers <- function(path = PATHS$raw) {
  raw <- suppressMessages(read_excel(path, sheet = 1, col_names = FALSE, col_types = "text", n_max = 2))
  labels  <- fn_norm_header(unlist(raw[1, ]))
  headers <- fn_norm_header(unlist(raw[2, ]))
  bad <- character(0)
  for (k in names(RAW_HEADER_EXPECT)) {
    got <- headers[as.integer(k) + 1L]
    if (is.na(got) || got != RAW_HEADER_EXPECT[[k]])
      bad <- c(bad, sprintf("position %s: expected header '%s', found '%s'", k, RAW_HEADER_EXPECT[[k]], got))
  }
  for (k in names(RAW_LABEL_EXPECT)) {
    got <- labels[as.integer(k) + 1L]
    if (is.na(got) || got != RAW_LABEL_EXPECT[[k]])
      bad <- c(bad, sprintf("position %s: expected group label '%s', found '%s'", k, RAW_LABEL_EXPECT[[k]], got))
  }
  if (length(bad) > 0) stop("Raw column map does not match ", path, ":
  ", paste(bad, collapse = "
  "))
  invisible(TRUE)
}

#' readxl's col_types = "text" round-trips numbers through a double, which can
#' surface floating-point noise (e.g. "77.900000000000006"). Re-serialize any
#' purely-numeric-looking string through as.numeric()/as.character() so the
#' stored value is unchanged but its text form is clean. Non-numeric text
#' (department names, "over", "<4", "*", ...) is left untouched.
fn_clean_numeric_text <- function(x) {
  looks_numeric <- !is.na(x) & grepl("^-?[0-9]+\\.?[0-9]*$", x)
  x[looks_numeric] <- as.character(as.numeric(x[looks_numeric]))
  x
}

#' Read the first sheet of the raw workbook (v4/v5 layout) as a plain character
#' matrix-backed tibble, keyed by 0-based column position, data rows only.
#' Only rows whose first cell is a number count as raw rows (2026-12-05, v5):
#' trailing formula leftovers and text headings in column A are dropped and
#' counted in the attribute `n_dropped_non_numeric_first_cell`.
#' `sheet_row` is the 1-based row number in the sheet.
fn_read_raw_sheet <- function(path, col_map) {
  raw <- suppressMessages(read_excel(path, sheet = 1, col_names = FALSE, col_types = "text"))
  headers <- as.character(raw[2, ])
  dat <- raw[-(1:2), ]
  dat$sheet_row <- seq_len(nrow(dat)) + 2L
  first_nonempty <- !is.na(dat[[1]])
  first_numeric  <- first_nonempty & !is.na(suppressWarnings(as.numeric(dat[[1]])))
  dropped_text <- dat[first_nonempty & !first_numeric, ]
  dat <- dat[first_numeric, ] # drop trailing rows without a sample number (formula leftovers, only a 0 in the calculated-osmolality column) and text headings
  out <- tibble(.row = seq_len(nrow(dat)), sheet_row = dat$sheet_row)
  for (nm in names(col_map)) {
    idx <- col_map[[nm]] + 1L # 0-based -> 1-based
    out[[nm]] <- if (idx <= ncol(dat) - 1L) fn_clean_numeric_text(dat[[idx]]) else NA_character_
  }
  attr(out, "headers") <- headers
  attr(out, "n_dropped_non_numeric_first_cell") <- nrow(dropped_text)
  attr(out, "dropped_text_first_cells") <- paste0("sheet row ", dropped_text$sheet_row, ": ", dropped_text[[1]])
  out
}

#' Parse a lab value that may be "*" (not reported -> NA, uncensored) or "<X"
#' (below detection limit -> value X, censored) or a plain number.
#' Returns a tibble(value = numeric, censored = logical).
fn_parse_censored_numeric <- function(x) {
  x <- str_trim(x)
  is_star <- !is.na(x) & x == "*"
  is_lt <- !is.na(x) & str_starts(x, "<")
  value <- suppressWarnings(as.numeric(x))
  value[is_lt] <- suppressWarnings(as.numeric(str_remove(x[is_lt], "^<")))
  value[is_star] <- NA_real_
  censored <- is_lt
  tibble(value = value, censored = censored)
}

#' Normalize free-text comorbidity for the surrogate patient key:
#' lower case, trim, collapse internal whitespace. Empty -> NA.
fn_normalize_text <- function(x) {
  x <- str_to_lower(x)
  x <- str_squish(x)
  x[x == ""] <- NA_character_
  x
}

# ---- Category mapping functions (fixes F1, F2) ----
# Each returns the mapped level as character, or NA_character_ if the raw
# value does not correspond to a training level and is not an obvious
# identity/collapse per the documented releveling rule.

#' Protein: identity mapping onto the training level set only.
fn_map_protein <- function(raw_protein) {
  x <- suppressWarnings(as.numeric(raw_protein))
  lvl <- as.character(x)
  ifelse(lvl %in% TRAIN_LEVELS$sys_protein_semi, lvl, NA_character_)
}

#' Glucose: "*" -> NA (not reported); identity mapping onto the training level set.
fn_map_glucose <- function(raw_glucose) {
  x <- str_trim(raw_glucose)
  x[!is.na(x) & x == "*"] <- NA_character_
  xn <- suppressWarnings(as.numeric(x))
  lvl <- as.character(xn)
  ifelse(lvl %in% TRAIN_LEVELS$sys_glukoz_semi, lvl, NA_character_)
}

#' pH: raw {5,6,7} identity; {7.5,8,8.5,9} collapse to 7.5 (05 osmo simp.R L138-141);
#' {5.5,6.5} identity if ever seen (already valid training levels).
fn_map_ph <- function(raw_ph) {
  x <- suppressWarnings(as.numeric(raw_ph))
  out <- rep(NA_character_, length(x))
  identity_ok <- !is.na(x) & x %in% c(5, 5.5, 6, 6.5, 7)
  out[identity_ok] <- as.character(x[identity_ok])
  collapse_ok <- !is.na(x) & x %in% c(7.5, 8, 8.5, 9)
  out[collapse_ok] <- "7.5"
  out
}

#' Creatinine: collapse {5,10,20}->10, {40,50}->50 (05 osmo simp.R L136-137);
#' identity for values already in {10,50,100,200}; otherwise NA (not covered by
#' the training releveling rule; see category_mapping.csv / log).
#'
#' CREAT_300_AS_200 switch (src/00_config.R, study decision 2026-09-23): raw 300
#' (n = 24 in this cohort) is collapsed onto the top training category 200, the
#' same top-category-collapse logic already applied to pH (>=7.5 -> 7.5).
#'
#' CREATININE_LOCAL_MAP (set in config_local.R): local rules for entries that are
#' not strip categories.
fn_map_creatinine <- function(raw_creatinine) {
  x <- suppressWarnings(as.numeric(raw_creatinine))
  out <- rep(NA_character_, length(x))
  low <- !is.na(x) & x %in% c(5, 10, 20)
  out[low] <- "10"
  high <- !is.na(x) & x %in% c(40, 50)
  out[high] <- "50"

  creat_300_as_200 <- exists("CREAT_300_AS_200", inherits = TRUE) && isTRUE(get("CREAT_300_AS_200", inherits = TRUE))
  if (creat_300_as_200) {
    top <- !is.na(x) & is.na(out) & x == 300
    n_top <- sum(top)
    if (n_top > 0) {
      message("fn_map_creatinine [CREAT_300_AS_200]: collapsing raw creatinine 300 -> 200 for ", n_top, " row(s).")
    }
    out[top] <- "200"
  }

  local_map <- if (exists("CREATININE_LOCAL_MAP", inherits = TRUE)) get("CREATININE_LOCAL_MAP", inherits = TRUE) else list()
  for (raw_value in names(local_map)) {
    hit <- !is.na(x) & is.na(out) & x == as.numeric(raw_value)
    if (any(hit)) {
      message("fn_map_creatinine [CREATININE_LOCAL_MAP]: local rule applied to ", sum(hit), " row(s).")
    }
    out[hit] <- as.character(local_map[[raw_value]])
  }

  identity_ok <- !is.na(x) & is.na(out) & as.character(x) %in% TRAIN_LEVELS$sys_kreatinin_semi
  out[identity_ok] <- as.character(x[identity_ok])
  out
}

#' Albumin: raw "over" -> 500. When the resolved value is 500, apply the
#' paired-protein correction from 05 osmo simp.R L123-129 (uses the RAW,
#' unmapped protein value from the SAME row), then collapse {0,10}->0,
#' {80,100}->80 (L133). Falls back to NA only if nothing above applies
#' (should not happen for the raw values documented in analysis_plan.md).
fn_map_albumin <- function(raw_albumin, raw_protein) {
  a <- str_trim(raw_albumin)
  a_num <- suppressWarnings(as.numeric(a))
  a_num[!is.na(a) & str_to_lower(a) == "over"] <- 500
  p_num <- suppressWarnings(as.numeric(raw_protein))

  corrected <- a_num
  is500 <- !is.na(a_num) & a_num == 500
  corrected[is500 & !is.na(p_num) & p_num == 0]   <- 0
  corrected[is500 & !is.na(p_num) & p_num == 30]  <- 10
  corrected[is500 & !is.na(p_num) & p_num == 100] <- 30
  corrected[is500 & !is.na(p_num) & p_num == 250] <- 100
  # else: stays 500 (a valid training level)

  out <- rep(NA_character_, length(corrected))
  low <- !is.na(corrected) & corrected %in% c(0, 10)
  out[low] <- "0"
  high <- !is.na(corrected) & corrected %in% c(80, 100)
  out[high] <- "80"
  identity_ok <- !is.na(corrected) & is.na(out) & as.character(corrected) %in% TRAIN_LEVELS$sys_albumin_semi
  out[identity_ok] <- as.character(corrected[identity_ok])
  out
}

#' Build the category_mapping.csv content: one row per (variable, original
#' value, mapped value, n).
fn_build_category_mapping_log <- function(df) {
  make_rows <- function(var, raw_col, mapped_col) {
    df %>%
      count(raw = .data[[raw_col]], mapped = .data[[mapped_col]], name = "n") %>%
      mutate(variable = var, .before = 1) %>%
      arrange(desc(n))
  }
  bind_rows(
    make_rows("protein", "strip_protein", "sys_protein_semi"),
    make_rows("albumin", "strip_albumin", "sys_albumin_semi"),
    make_rows("creatinine", "strip_creatinine", "sys_kreatinin_semi"),
    make_rows("glucose", "glucose_final_raw", "sys_glukoz_semi"),
    make_rows("ph", "ph_final_raw", "sys_ph_semi")
  )
}

#' Surrogate patient key: age + sex + normalized comorbidity. Empty
#' comorbidity gets a unique key per row (cannot be linked across samples).
#' If lis_patient_id is non-missing it replaces the surrogate entirely.
fn_build_patient_key <- function(age, sex, comorbidity_norm, row_id, lis_patient_id = NA_character_,
                                 rows_are_distinct = FALSE) {
  # rows_are_distinct = TRUE (ROWS_ARE_DISTINCT_PATIENTS, 2026-11-30): one key per row.
  surrogate <- if (isTRUE(rows_are_distinct)) {
    paste0("ROW::", row_id)
  } else {
    ifelse(
      is.na(comorbidity_norm),
      paste0("ROW::", row_id),
      paste("AGE", age, "SEX", sex, "COMORB", comorbidity_norm, sep = "|")
    )
  }
  ifelse(!is.na(lis_patient_id) & str_trim(lis_patient_id) != "", lis_patient_id, surrogate)
}

#' Create the LIS supplement template if (and only if) it does not exist yet.
fn_create_lis_template <- function(path, sample_numbers) {
  if (file.exists(path)) {
    return(invisible(FALSE))
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmpl <- tibble(
    sample_no     = sort(unique(sample_numbers)),
    patient_id    = NA_character_,
    sample_date   = NA_character_,
    ph            = NA_character_,
    sg            = NA_character_,
    glucose_strip = NA_character_
  )
  write_xlsx(tmpl, path)
  invisible(TRUE)
}

#' Read the LIS supplement if present; return a zero-row placeholder with the
#' right columns if not (so downstream joins are unconditional).
fn_read_lis_supplement <- function(path) {
  empty <- tibble(
    sample_no = numeric(0), patient_id = character(0), sample_date = character(0),
    ph = character(0), sg = character(0), glucose_strip = character(0)
  )
  if (!file.exists(path)) return(empty)
  lis <- suppressMessages(read_excel(path, col_types = "text"))
  needed <- c("sample_no", "patient_id", "sample_date", "ph", "sg", "glucose_strip")
  missing_cols <- setdiff(needed, names(lis))
  if (length(missing_cols) > 0) {
    stop("data/lis/lis_supplement.xlsx is missing column(s): ", paste(missing_cols, collapse = ", "))
  }
  lis %>%
    mutate(sample_no = suppressWarnings(as.numeric(sample_no))) %>%
    select(all_of(needed))
}

#' "" and NA are both "no value supplied" for LIS override purposes.
fn_is_blank <- function(x) is.na(x) | str_trim(x) == ""

#' LIS-wins coalesce: use `lis` when it is non-blank, else `fallback`.
fn_lis_override <- function(lis, fallback) {
  ifelse(fn_is_blank(lis), fallback, lis)
}

#' Classify each sample_no's duplicate status by comparing all raw columns
#' across its rows: "unique" (1 row), "identical" (>1 row, all columns equal),
#' "discrepant" (>1 row, at least one column differs).
#' Implemented with plain base R (not dplyr data-masking) to avoid ambiguity
#' resolving the loop variable inside a grouped mutate.
fn_classify_duplicates <- function(df, compare_cols) {
  status_by_id <- vapply(split(seq_len(nrow(df)), df$sample_no), function(idx) {
    if (length(idx) == 1) return("unique")
    sub <- df[idx, compare_cols, drop = FALSE]
    all_equal <- all(vapply(compare_cols, function(cc) {
      v <- sub[[cc]]
      all(v == v[1] | (is.na(v) & is.na(v[1])))
    }, logical(1)))
    if (all_equal) "identical" else "discrepant"
  }, character(1))
  df$dup_status <- unname(status_by_id[as.character(df$sample_no)])
  df
}

#' Add an occurrence index (1, 2, ...) per sample_no in row-appearance order,
#' used to pick the first/second row of a duplicated sample number.
fn_add_occurrence <- function(df, key = "sample_no") {
  df %>%
    group_by(.data[[key]]) %>%
    mutate(.occurrence = row_number()) %>%
    ungroup()
}

#' Resolve duplicate sample numbers. Returns a logical vector (keep this row).
#' unique -> kept; identical -> first row kept; discrepant -> DUPLICATE_RULES
#' (default "exclude"). Also returns the rule applied, as attribute "rule".
fn_resolve_duplicates <- function(sample_no, dup_status, occurrence, rules = DUPLICATE_RULES) {
  bad <- setdiff(unlist(rules), DUPLICATE_RULE_CHOICES)
  if (length(bad) > 0) stop("Invalid DUPLICATE_RULES value(s): ", paste(bad, collapse = ", "))
  rule <- rep(NA_character_, length(sample_no))
  rule[dup_status == "unique"] <- "unique"
  rule[dup_status == "identical"] <- "identical_keep_first"
  disc <- dup_status == "discrepant"
  r <- vapply(as.character(sample_no[disc]), function(id) {
    if (!is.null(rules[[id]])) rules[[id]] else "exclude"
  }, character(1))
  rule[disc] <- r
  keep <- rule %in% c("unique", "keep_both_as_separate") |
    (rule %in% c("identical_keep_first", "keep_first") & occurrence == 1) |
    (rule == "keep_second" & occurrence == 2)
  attr(keep, "rule") <- rule
  keep
}

# ---- Analysis variant filter (2026-09-24 study request) --------------------
# Applied once, from src/03_score.R, to the shared (variant-independent)
# analysis_data.rds produced by 01_prepare_data.R - the one place in the
# pipeline the ANALYSIS_VARIANT switch (src/00_config.R) takes effect.
# Everything downstream (S_all, S_cc, every model-specific complete-input
# set, the cluster bootstrap) is unchanged code operating on the result.

#' Apply the ANALYSIS_VARIANT filter to eligible samples (in_s_all), before
#' S_all/S_cc or any model-specific complete-input set is built.
#'
#' "all_samples" (default, current behaviour): no-op. All eligible samples
#' are kept, including repeated samples from the same patient_key; the
#' cluster bootstrap resamples patient_key clusters that may contain more
#' than one row.
#'
#' "one_per_patient": within in_s_all, keep only the first sample (lowest
#' sample_no) per patient_key. in_s_all and in_s_cc are recomputed on the
#' reduced row set (in_s_cc can only lose rows here, never gain any, since it
#' was already a subset of in_s_all). The cluster bootstrap then simply sees
#' one row per patient_key cluster.
#'
#' @param dat analysis_data.rds (or a variant already filtered - idempotent).
#'   Must have row_id, sample_no, patient_key, in_s_all, in_s_cc.
#' @param variant "all_samples" or "one_per_patient" (ANALYSIS_VARIANT).
#' @param model_c_features Model C's feature columns (MODELS$features for
#'   model == "C"), used only to report the "Model C set" row in the flow
#'   table (each model's own complete-input set within S_all, i.e. the
#'   PRIMARY_SET = "model" population for the primary model).
#' @param flow_out_path Where to write flow_variant.csv
#'   (output/<variant>/tables/flow_variant.csv).
#' @return list(data = filtered dat, flow = the flow_variant tibble written).
fn_apply_variant_filter <- function(dat, variant, model_c_features, flow_out_path) {
  stopifnot(variant %in% c("all_samples", "one_per_patient"))
  stopifnot(all(c("row_id", "sample_no", "patient_key", "in_s_all", "in_s_cc") %in% names(dat)))

  count_model_c_set <- function(d) {
    sum(d$in_s_all & stats::complete.cases(d[, model_c_features, drop = FALSE]))
  }

  before <- tibble(
    set = c("S_all", "S_cc", "Model C set"),
    n_before = c(sum(dat$in_s_all), sum(dat$in_s_cc), count_model_c_set(dat))
  )

  if (variant == "one_per_patient") {
    keep_row_id <- dat %>%
      filter(in_s_all) %>%
      group_by(patient_key) %>%
      slice_min(sample_no, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      pull(row_id)
    drop_flag <- dat$in_s_all & !(dat$row_id %in% keep_row_id)
    dat$in_s_all <- dat$in_s_all & !drop_flag
    dat$in_s_cc  <- dat$in_s_cc  & !drop_flag
  }

  after <- tibble(
    set = c("S_all", "S_cc", "Model C set"),
    n_after = c(sum(dat$in_s_all), sum(dat$in_s_cc), count_model_c_set(dat))
  )

  flow_variant <- before %>%
    left_join(after, by = "set") %>%
    mutate(n_dropped = n_before - n_after, variant = variant, .before = 1)

  dir.create(dirname(flow_out_path), recursive = TRUE, showWarnings = FALSE)
  write.csv(flow_variant, flow_out_path, row.names = FALSE)

  list(data = dat, flow = flow_variant)
}
