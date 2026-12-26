# Build data/processed/analysis_data.rds (+.csv), output/tables/flow.csv,
# output/logs/category_mapping.csv, output/logs/prepare_data_log.md.
# Single raw source: PATHS$raw in src/00_config.R (v5, 2026-12-05. pH, SG, strip glucose included).
# Standalone: source(00_config.R) + source(fn_data.R), no other pipeline state assumed.
# Run from the project root: Rscript src/01_prepare_data.R

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(tibble)
})

source("src/00_config.R")
source("src/fn_data.R")

LOG <- character(0)
log_line <- function(...) LOG <<- c(LOG, paste0(...))

log_line("# Data preparation log")
log_line("")
log_line("Run: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))
log_line("")

# ---------------------------------------------------------------------------
# 0. Sanity check: training category levels must still match the MOJO domain.
# ---------------------------------------------------------------------------
fn_check_training_levels(PATHS$dev_train)
log_line("Training level check: TRAIN_LEVELS in src/fn_data.R matches ", PATHS$dev_train, ".")
log_line("")

# ---------------------------------------------------------------------------
# 1. Read the single raw sheet (first sheet by position). Columns checked against the headers.
# ---------------------------------------------------------------------------
fn_check_raw_headers(PATHS$raw)
log_line("Raw column map checked against the file headers (", basename(PATHS$raw), "): OK.")

raw <- fn_read_raw_sheet(PATHS$raw, RAW_COLS) %>%
  mutate(
    sample_no = suppressWarnings(as.numeric(sample_no)),
    age       = suppressWarnings(as.numeric(age))
  )

# Demographic fixes (DEMOGRAPHIC_FIXES, set in config_local.R).
# Fill only empty cells. A conflicting non-empty source value stops the run.
demo_fix_log <- character(0)
for (i in seq_len(nrow(DEMOGRAPHIC_FIXES))) {
  fx <- DEMOGRAPHIC_FIXES[i, ]
  idx <- which(raw$sample_no == fx$sample_no)
  if (length(idx) == 0) {
    demo_fix_log <- c(demo_fix_log, paste0(fx$sample_no, ": not in source, fix skipped"))
    next
  }
  src_age <- raw$age[idx]
  src_sex <- raw$sex[idx]
  if (any(!is.na(src_age) & src_age != fx$age) ||
      any(!is.na(src_sex) & trimws(src_sex) != "" & trimws(src_sex) != fx$sex)) {
    stop("DEMOGRAPHIC_FIXES conflicts with a non-empty source value for sample ", fx$sample_no)
  }
  raw$age[idx] <- fx$age
  raw$sex[idx] <- fx$sex
  demo_fix_log <- c(demo_fix_log, paste0(fx$sample_no, ": age ", fx$age, ", sex ", fx$sex,
                                         " (source empty: age ", sum(is.na(src_age)), "/", length(idx), " rows)"))
}

n_dropped_text_rows <- attr(raw, "n_dropped_non_numeric_first_cell")
dropped_text_cells  <- attr(raw, "dropped_text_first_cells")
n_raw_rows <- nrow(raw)
n_raw_unique <- n_distinct(raw$sample_no)
log_line("**Data source (v5 since 2026-12-05, study decision): ", basename(PATHS$raw), " only.** The earlier files ",
         basename(PATHS$v4_superseded), ", ", basename(PATHS$raw_2025_superseded), " and ", basename(PATHS$v3_superseded),
         " are kept in data/raw/ for provenance and are no longer read. pH, SG and strip glucose come straight from the source file. The first sheet is read by position (v4 named it Sheet2, v5 names it Sheet1).")
log_line("")
log_line("Source file ", basename(PATHS$raw), ": ", n_raw_rows, " rows with a numeric sample number, ", n_raw_unique, " unique sample numbers. ",
         "Trailing rows without a sample number (formula leftovers) are dropped. Rows whose first cell is text, not a sample number, are not raw rows and are dropped too (n = ",
         n_dropped_text_rows, if (n_dropped_text_rows > 0) paste0(": ", paste(dropped_text_cells, collapse = "; ")) else "", ").")
log_line("")

# ---------------------------------------------------------------------------
# 2. Duplicate classification (F3) on the raw rows, before anything else.
#    Compare every raw column read from the sheet (excludes helpers .row and sheet_row).
# ---------------------------------------------------------------------------
compare_cols <- setdiff(names(raw), c(".row", "sheet_row", "sample_no"))
raw <- fn_classify_duplicates(raw, compare_cols)
raw <- fn_add_occurrence(raw, "sample_no")

dup_tab <- raw %>% distinct(sample_no, dup_status) %>% count(dup_status)
log_line("### Duplicate classification (F3)")
log_line("")
for (i in seq_len(nrow(dup_tab))) {
  log_line("- ", dup_tab$dup_status[i], ": ", dup_tab$n[i], " sample number(s)")
}
discrepant_ids <- raw %>% filter(dup_status == "discrepant") %>% distinct(sample_no) %>% pull()
identical_ids  <- raw %>% filter(dup_status == "identical") %>% distinct(sample_no) %>% pull()
log_line("- discrepant sample numbers: ", if (length(discrepant_ids)) paste(discrepant_ids, collapse = ", ") else "none")
log_line("- identical sample numbers (one row kept): ", if (length(identical_ids)) paste(identical_ids, collapse = ", ") else "none")
log_line("")

# Per-duplicate handling (DUPLICATE_RULES, set in config_local.R, default "exclude").
raw$.dup_keep <- fn_resolve_duplicates(raw$sample_no, raw$dup_status, raw$.occurrence)
raw$dup_rule  <- attr(raw$.dup_keep, "rule")
unlisted <- setdiff(as.character(discrepant_ids), names(DUPLICATE_RULES))
stale    <- setdiff(names(DUPLICATE_RULES), as.character(discrepant_ids))
log_line("Duplicate handling rules applied (DUPLICATE_RULES, set in config_local.R):")
log_line("")
for (id in discrepant_ids) {
  log_line("- ", id, ": ", raw$dup_rule[raw$sample_no == id][1],
           " (", sum(raw$sample_no == id), " rows, ", sum(raw$.dup_keep[raw$sample_no == id]), " kept)")
}
if (length(unlisted) > 0) log_line("- discrepant but not listed in DUPLICATE_RULES, defaulted to exclude: ", paste(unlisted, collapse = ", "))
if (length(stale) > 0) log_line("- WARNING: DUPLICATE_RULES names sample number(s) that are not discrepant duplicates in this file: ", paste(stale, collapse = ", "))
log_line("")

# Which columns differ between the rows of each discrepant duplicate, for a study decision.
for (id in discrepant_ids) {
  sub <- raw[raw$sample_no == id, compare_cols, drop = FALSE]
  differing <- compare_cols[vapply(compare_cols, function(cc) length(unique(sub[[cc]])) > 1, logical(1))]
  log_line("- ", id, " rows differ in: ", paste(differing, collapse = ", "))
}
log_line("")

dat <- raw

# Agreement of the new strip glucose (column 10, authoritative) with the old
# strip glucose column (column 15, superseded), over all rows with a sample number.
xt <- dat %>%
  mutate(new_col10 = strip_glucose, old_col15 = strip_glucose_old) %>%
  count(new_col10, old_col15, name = "n") %>%
  arrange(suppressWarnings(as.numeric(new_col10)), old_col15)
log_line("### Strip glucose: new column (10) versus old column (15)")
log_line("")
log_line("Rows: ", nrow(dat), " (all rows with a sample number). The new column is used. `*` in the old column means not reported.")
log_line("")
log_line("| new_glucose (col 10) | old_glucose (col 15) | n |")
log_line("|---|---|---|")
for (i in seq_len(nrow(xt))) log_line("| ", xt$new_col10[i], " | ", xt$old_col15[i], " | ", xt$n[i], " |")
both <- !is.na(dat$strip_glucose_old) & dat$strip_glucose_old != "*"
log_line("")
log_line("Where the old column has a value (n = ", sum(both), "): identical in ", sum(dat$strip_glucose[both] == dat$strip_glucose_old[both]),
         ", different in ", sum(dat$strip_glucose[both] != dat$strip_glucose_old[both]), ".")
log_line("Where the old column is `*` (n = ", sum(!both), "): the new column supplies a value for ", sum(!both & !is.na(dat$strip_glucose)), ".")
log_line("")
write.csv(xt, file.path(PATHS$logs_shared, "strip_glucose_new_vs_old.csv"), row.names = FALSE)

log_line("### Source file notes")
log_line("")
log_line("- Strip protein values outside the training levels in this file = ",
         sum(!is.na(dat$strip_protein) & is.na(fn_map_protein(dat$strip_protein))), ".")
log_line("- A creatinine entry that is not a strip category is resolved by a local rule (CREATININE_LOCAL_MAP): ",
         length(CREATININE_LOCAL_MAP), " rule(s) set. Creatinine 300 maps to 200 if CREAT_300_AS_200 is TRUE (", CREAT_300_AS_200, ").")
log_line("- pH accepted as delivered (study decision 2026-11-28): values 5.5, 6.5 and 7.5 are present in the source.")
log_line("- Demographic fixes applied this run (DEMOGRAPHIC_FIXES): ",
         if (length(demo_fix_log)) paste(demo_fix_log, collapse = "; ") else "none", ".")
log_line("- No patient ID and no sample date in the source. The surrogate patient key and the unapplied study-period filter are unchanged.")
log_line("")

# ---------------------------------------------------------------------------
# 4. LIS supplement: create the template if missing, then read and apply
#    LIS-wins overrides (non-blank LIS value wins over the source values).
# ---------------------------------------------------------------------------
lis_created <- fn_create_lis_template(PATHS$lis, raw$sample_no)
lis_regenerated <- FALSE
if (!lis_created) {
  # An existing template is regenerated for the current sample numbers only if it holds no data at all.
  lis_existing <- fn_read_lis_supplement(PATHS$lis)
  lis_has_data <- any(!fn_is_blank(unlist(lis_existing[, c("patient_id", "sample_date", "ph", "sg", "glucose_strip")])))
  if (!lis_has_data && !setequal(lis_existing$sample_no, unique(raw$sample_no))) {
    file.remove(PATHS$lis)
    fn_create_lis_template(PATHS$lis, raw$sample_no)
    lis_regenerated <- TRUE
  }
}
log_line("### LIS supplement")
log_line("")
log_line(if (lis_regenerated) {
  paste0("The existing template was empty and built for other sample numbers. Regenerated at ", PATHS$lis, " for the sample numbers of ", basename(PATHS$raw), " (", n_distinct(raw$sample_no), " rows, one per unique sample number). No LIS data yet: every column is empty this run.")
} else if (lis_created) {
  paste0("Created template at ", PATHS$lis, " (", n_distinct(raw$sample_no), " rows, one per unique sample number). No LIS data yet: every column is empty this run.")
} else {
  paste0(PATHS$lis, " already existed; not overwritten.")
})

lis <- fn_read_lis_supplement(PATHS$lis)
lis_not_in_data <- setdiff(lis$sample_no, raw$sample_no)
if (length(lis_not_in_data) > 0) {
  log_line("LIS supplement has ", length(lis_not_in_data), " sample number(s) not present in the source file (ignored): ", paste(lis_not_in_data, collapse = ", "), ".")
}
log_line("LIS rows read: ", nrow(lis), ". Non-blank overrides applied: ",
         "patient_id=", sum(!fn_is_blank(lis$patient_id)),
         ", sample_date=", sum(!fn_is_blank(lis$sample_date)),
         ", ph=", sum(!fn_is_blank(lis$ph)),
         ", sg=", sum(!fn_is_blank(lis$sg)),
         ", glucose_strip=", sum(!fn_is_blank(lis$glucose_strip)), ".")
log_line("")

dat <- dat %>%
  left_join(lis, by = "sample_no", suffix = c("", "_lis")) %>%
  rename(lis_patient_id = patient_id, lis_sample_date = sample_date,
         lis_ph = ph, lis_sg = sg, lis_glucose_strip = glucose_strip)

# SG scale normalization for a LIS value: urine SG is naturally ~1.000-1.040;
# the model wants the x1000 scale (e.g. 1014). If a LIS value looks like the
# natural scale (< 10), multiply by 1000. This only matters once real LIS SG
# values arrive; the template is empty on first run. Documented assumption.
fn_normalize_sg_scale <- function(x) {
  xn <- suppressWarnings(as.numeric(x))
  ifelse(!is.na(xn) & xn < 10, xn * 1000, xn)
}

dat <- dat %>%
  mutate(
    ph_final_raw      = fn_lis_override(lis_ph, ph_raw),
    sg_final_num       = fn_normalize_sg_scale(fn_lis_override(lis_sg, sg_raw)),
    glucose_final_raw = fn_lis_override(lis_glucose_strip, strip_glucose)
  )

# ---------------------------------------------------------------------------
# 5. Numeric parsing: central lab analytes (censored text -> NA + flag),
#    reflectance columns, osmolality columns, age, sex.
# ---------------------------------------------------------------------------
parse_into <- function(df, raw_col, value_col, censored_col) {
  parsed <- fn_parse_censored_numeric(df[[raw_col]])
  df[[value_col]] <- parsed$value
  df[[censored_col]] <- parsed$censored
  df
}

dat <- dat %>%
  parse_into("central_protein",    "central_protein_mgdl",    "central_protein_censored") %>%
  parse_into("central_albumin",    "central_albumin_mgl",     "central_albumin_censored") %>%
  parse_into("central_creatinine", "central_creatinine_mgdl", "central_creatinine_censored") %>%
  parse_into("central_glucose",    "central_glucose_mgdl",    "central_glucose_censored") %>%
  parse_into("central_na",         "central_na_mmoll",        "central_na_censored") %>%
  parse_into("central_urea",       "central_urea_mgdl",       "central_urea_censored") %>%
  parse_into("central_bun",        "central_bun_mgdl",        "central_bun_censored") %>%
  parse_into("refl_protein",       "refl_protein_num",        ".drop1") %>%
  parse_into("refl_albumin",       "refl_albumin_num",        ".drop2") %>%
  parse_into("refl_creatinine",    "refl_creatinine_num",     ".drop3") %>%
  parse_into("refl_urobilinogen",  "refl_urobilinogen_num",   ".drop4") %>%
  parse_into("refl_bilirubin",     "refl_bilirubin_num",      ".drop5") %>%
  parse_into("refl_glucose",       "refl_glucose_num",        ".drop6") %>%
  parse_into("refl_ketone",        "refl_ketone_num",         ".drop7") %>%
  parse_into("sysmex_osm",         "sysmex_osmolality_mosm_kg", ".drop8") %>%
  parse_into("knauer_osm",         "target",                  ".drop9") %>%
  parse_into("calc_osm",           "calc_osmolality_mosm_kg", ".drop10") %>%
  select(-starts_with(".drop")) %>%
  mutate(
    sex = case_when(sex == "E" ~ "Male", sex == "K" ~ "Female", TRUE ~ NA_character_),
    comorbidity_norm = fn_normalize_text(comorbidity)
  )

# ---------------------------------------------------------------------------
# 6. Model feature columns (fixes F1, F2).
# ---------------------------------------------------------------------------
dat <- dat %>%
  mutate(
    sys_cond_quant     = sysmex_osmolality_mosm_kg / MC_FACTOR,
    sys_dansite_quant  = sg_final_num,
    sys_protein_semi   = fn_map_protein(strip_protein),
    sys_glukoz_semi    = fn_map_glucose(glucose_final_raw),
    sys_ph_semi        = fn_map_ph(ph_final_raw),
    sys_albumin_semi   = fn_map_albumin(strip_albumin, strip_protein),
    sys_kreatinin_semi = fn_map_creatinine(strip_creatinine)
  )

# ---------------------------------------------------------------------------
# 7. category_mapping.csv
# ---------------------------------------------------------------------------
cat_map <- fn_build_category_mapping_log(dat)
write.csv(cat_map, file.path(PATHS$logs_shared, "category_mapping.csv"), row.names = FALSE)

unmapped <- cat_map %>% filter(is.na(mapped) & !is.na(raw) & raw != "*") # "*" = not reported, documented, not a mapping decision
log_line("### Category mapping (F1, F2)")
log_line("")
log_line("Full table: output/logs/category_mapping.csv.")
log_line("")
log_line("**Raw values without a training-level mapping** (set to NA, not imputed):")
log_line("")
if (nrow(unmapped) == 0) {
  log_line("- none")
} else {
  for (i in seq_len(nrow(unmapped))) {
    log_line("- ", unmapped$variable[i], " raw = ", unmapped$raw[i], ": n = ", unmapped$n[i])
  }
}
log_line("")
log_line("What the legacy pipeline (`data/legacy/osmo_test_set_filled.xlsx`) did for these rows, for reference only (not adopted here):")
log_line("")
log_line("- creatinine raw 300 (n = 24 in this cohort): legacy hand-recoded to 200 for the 16 of those rows that made it into `validation_cohort_n206.xlsx` / `selected`.")
log_line("")

# ---------------------------------------------------------------------------
# 8. Eligibility flags and flow (analysis_plan.md section 4).
# ---------------------------------------------------------------------------
flow_rows <- list()
add_flow <- function(step, label, n_remaining, n_excluded) {
  flow_rows[[length(flow_rows) + 1]] <<- tibble(step = step, label = label,
                                                 n_remaining = n_remaining, n_excluded_this_step = n_excluded)
}

n0 <- nrow(dat)
add_flow(0, "Raw rows read", n0, 0)

dat <- dat %>% mutate(elig_numeric_sample_no = !is.na(sample_no))
n1 <- sum(dat$elig_numeric_sample_no)
add_flow(1, "Numeric sample number", n1, n0 - n1)

dat <- dat %>%
  mutate(elig_dedup = elig_numeric_sample_no & .dup_keep)
n2 <- sum(dat$elig_dedup)
add_flow(2, "Duplicate sample numbers resolved (identical: 1 kept, discrepant: per DUPLICATE_RULES, default excluded)", n2, n1 - n2)

# Copy-error exclusion (study decision 2026-12-05, EXCLUDE_COPY_BLOCKS in src/00_config.R).
# Rows kept after the duplicate step with different sample numbers that share an
# identical central-lab creatinine, glucose, sodium and urea (all four plain numbers,
# exact match of the trimmed raw cell text) are data-entry copies. All rows of such a
# group are flagged. Rows where at least one of the four is not a plain number
# ("*", "<2", empty) cannot be checked.
cb_cols <- c("central_creatinine", "central_glucose", "central_na", "central_urea")
cb_plain <- function(x) { x <- str_trim(x); !is.na(x) & grepl("^-?[0-9]+\\.?[0-9]*$", x) }
cb_ok <- dat$elig_dedup & Reduce(`&`, lapply(cb_cols, function(cc) cb_plain(dat[[cc]])))
cb_key <- ifelse(cb_ok, do.call(paste, c(lapply(cb_cols, function(cc) str_trim(dat[[cc]])), sep = "|")), NA_character_)
cb_nsamp <- tapply(dat$sample_no[cb_ok], cb_key[cb_ok], function(v) n_distinct(v))
cb_keys_flagged <- names(cb_nsamp)[cb_nsamp >= 2]
cb_flag <- cb_ok & cb_key %in% cb_keys_flagged
cb_order <- unique(cb_key[cb_flag])
dat$copy_block_group <- ifelse(cb_flag, match(cb_key, cb_order), NA_integer_)
n_cb_uncheckable <- sum(dat$elig_dedup & !cb_ok)
cb_check <- dat[cb_flag, ] %>%
  transmute(group_id = copy_block_group, sample_no, sheet_row, age, sex,
            sysmex_osmolality_mosm_kg, knauer_osmolality_mosm_kg = target,
            central_creatinine_mgdl = central_creatinine, central_glucose_mgdl = central_glucose,
            central_na_mmoll = central_na, central_urea_mgdl = central_urea,
            excluded = isTRUE(EXCLUDE_COPY_BLOCKS)) %>%
  arrange(group_id, sample_no)
write.csv(cb_check, file.path(PATHS$logs_shared, "copy_block_check.csv"), row.names = FALSE, na = "")
log_line("### Copy-error check (identical central-lab block under different sample numbers)")
log_line("")
log_line("Rule (study decision 2026-12-05): among rows kept after the duplicate step, rows with different sample numbers that share an identical central-laboratory creatinine, glucose, sodium and urea (all four plain numbers) are data-entry copies. All rows of such a group are excluded (EXCLUDE_COPY_BLOCKS = ", EXCLUDE_COPY_BLOCKS, "). Table: output/logs/copy_block_check.csv.")
log_line("")
log_line("- rows checked (all four values plain numbers): ", sum(cb_ok), " of ", sum(dat$elig_dedup), " rows after the duplicate step")
log_line("- rows that could not be checked (at least one of the four values is not a plain number: `*`, censored such as `<2`, or empty): ", n_cb_uncheckable)
log_line("- flagged groups: ", length(cb_order), ", flagged rows: ", sum(cb_flag), if (isTRUE(EXCLUDE_COPY_BLOCKS)) " (all excluded)" else " (not excluded, switch is FALSE)")
for (g in seq_along(cb_order)) {
  gi <- which(cb_flag & dat$copy_block_group == g)
  log_line("  - group ", g, ": sample numbers ", paste(dat$sample_no[gi], collapse = " + "),
           " (sheet rows ", paste(dat$sheet_row[gi], collapse = " + "), "), shared block creatinine|glucose|sodium|urea = ", cb_order[g])
}
log_line("")

dat <- dat %>% mutate(elig_copy_block = elig_dedup & !(!is.na(copy_block_group) & isTRUE(EXCLUDE_COPY_BLOCKS)))
n2b <- sum(dat$elig_copy_block)
add_flow(3, "Rows sharing an identical central-laboratory block with another sample excluded (data-entry copies)", n2b, n2 - n2b)

dat <- dat %>% mutate(elig_age = elig_copy_block & !is.na(age) & age >= AGE_MIN)
n3 <- sum(dat$elig_age)
add_flow(4, paste0("Age >= ", AGE_MIN), n3, n2b - n3)

dat <- dat %>% mutate(elig_ref_sysmex = elig_age & !is.na(target) & !is.na(sysmex_osmolality_mosm_kg))
n4 <- sum(dat$elig_ref_sysmex)
add_flow(5, "Reference (Knauer) and Sysmex osmolality present", n4, n3 - n4)

has_sample_date <- "sample_date" %in% names(lis) && any(!fn_is_blank(lis$sample_date))
if (has_sample_date) {
  dat <- dat %>%
    mutate(sample_date_parsed = suppressWarnings(as.Date(lis_sample_date)))
  dat <- dat %>% mutate(elig_study_period = elig_ref_sysmex &
                           !is.na(sample_date_parsed) &
                           sample_date_parsed >= STUDY_START & sample_date_parsed <= STUDY_END)
  n5 <- sum(dat$elig_study_period)
  add_flow(6, paste0("Study period ", STUDY_START, " to ", STUDY_END), n5, n4 - n5)
  log_line("Study period filter: applied (sample_date available from LIS).")
} else {
  dat <- dat %>% mutate(elig_study_period = elig_ref_sysmex)
  n5 <- n4
  add_flow(6, "Study period: as stated by the data owner, per-sample dates not used (decision 2026-11-30)", n5, 0)
  log_line("Study period filter: not applied. Decision 2026-11-30: the study period comes from the data owner's statement, per-sample dates are not requested. The filter runs only if `sample_date` is ever filled in the LIS supplement.")
}
log_line("")

dat <- dat %>% mutate(in_s_all = elig_study_period)

model_d_features <- MODELS %>% filter(model == "D") %>% pull(features) %>% .[[1]]
dat <- dat %>%
  mutate(across(all_of(model_d_features), ~ !is.na(.x), .names = "has_{.col}")) %>%
  mutate(has_all_7 = if_all(all_of(paste0("has_", model_d_features)))) %>%
  mutate(in_s_cc = in_s_all & has_all_7) %>%
  select(-starts_with("has_"))

n_s_all <- sum(dat$in_s_all)
n_s_cc  <- sum(dat$in_s_cc)
add_flow(7, "S_all (eligible after steps 1-6)", n_s_all, NA_integer_)
add_flow(8, "S_cc (S_all with all seven model inputs present)", n_s_cc, n_s_all - n_s_cc)

flow <- bind_rows(flow_rows)
write.csv(flow, file.path(PATHS$tables_shared, "flow.csv"), row.names = FALSE)

log_line("### Flow")
log_line("")
log_line("Full table: output/tables/flow.csv.")
log_line("")
for (i in seq_len(nrow(flow))) {
  log_line(sprintf("- step %d, %s: n = %d", flow$step[i], flow$label[i], flow$n_remaining[i]))
}
log_line("")
log_line(sprintf("**S_all = %d, S_cc = %d.**", n_s_all, n_s_cc))
log_line("")

# ---------------------------------------------------------------------------
# 9. Patient surrogate key (analysis_plan.md section 5).
# ---------------------------------------------------------------------------
dat <- dat %>%
  mutate(row_id = row_number()) %>%
  mutate(
    patient_key = fn_build_patient_key(age, sex, comorbidity_norm, row_id, lis_patient_id,
                                       rows_are_distinct = ROWS_ARE_DISTINCT_PATIENTS),
    # Informational only: what the old surrogate key (age + sex + comorbidity) would give.
    patient_key_surrogate_old = fn_build_patient_key(age, sex, comorbidity_norm, row_id, lis_patient_id,
                                                     rows_are_distinct = FALSE)
  )

key_counts <- dat %>% filter(in_s_all) %>% count(patient_key)
n_multi <- sum(key_counts$n > 1)
old_counts <- dat %>% filter(in_s_all) %>% count(patient_key_surrogate_old)
n_multi_old <- sum(old_counts$n > 1)
log_line("### Patient key")
log_line("")
log_line("ROWS_ARE_DISTINCT_PATIENTS = ", ROWS_ARE_DISTINCT_PATIENTS,
         " (data owner confirmed 2026-11-30 that every row is a different patient).")
if (ROWS_ARE_DISTINCT_PATIENTS) {
  log_line("patient_key = one key per row (ROW::row_id), unless a non-empty LIS patient_id exists.")
}
log_line("Multi-sample keys among S_all rows (key in use): ", n_multi, " keys covering ",
         sum(key_counts$n[key_counts$n > 1]), " rows.")
log_line("Informational: the old surrogate key (age + sex + comorbidity) would have formed ",
         n_multi_old, " multi-sample groups covering ", sum(old_counts$n[old_counts$n > 1]),
         " of ", sum(dat$in_s_all), " S_all rows (", nrow(old_counts), " surrogate patients).")
log_line("")

# ---------------------------------------------------------------------------
# 10. Subgroup variables (analysis_plan.md section 10, fixes.md F15).
# ---------------------------------------------------------------------------
strip_protein_num <- suppressWarnings(as.numeric(dat$strip_protein))
glucose_num <- suppressWarnings(as.numeric(na_if(dat$glucose_final_raw, "*")))

dat <- dat %>%
  mutate(
    osmo_band = case_when(
      is.na(target) ~ NA_character_,
      target < OSMO_BANDS[1] ~ "<300",
      target <= OSMO_BANDS[2] ~ "300-700",
      TRUE ~ ">700"
    ),
    glucosuria = case_when(is.na(glucose_num) ~ NA_character_,
                            glucose_num > 0 ~ "Positive", TRUE ~ "Negative"),
    proteinuria = case_when(is.na(strip_protein_num) ~ NA_character_,
                             strip_protein_num > 0 ~ "Positive", TRUE ~ "Negative"),
    pediatric = ifelse(is.na(age), NA, age < AGE_MIN),
    age_group = case_when(is.na(age) | age < AGE_MIN ~ NA_character_,
                           age < 65 ~ "18-64", TRUE ~ ">=65")
  )

log_line("### Proteinuria rule")
log_line("")
log_line("Inferred from `data/legacy/validation_cohort_n206.xlsx`: cross-tabulating `Protein` against `Proteinuria` shows Protein = 0 -> Negative and Protein > 0 -> Positive with no exceptions (same rule as Glucosuria). Implemented as strip_protein (raw, numeric) > 0 -> Positive.")
log_line("")

# ---------------------------------------------------------------------------
# 11. Assumptions worth flagging explicitly.
# ---------------------------------------------------------------------------
log_line("### Assumptions (reversible, flagged for review)")
log_line("")
log_line("- Duplicate rows are numbered by row-appearance order within each sample number (used by the keep_first / keep_second rules).")
log_line("- LIS `sg` values below 10 are assumed to be on the natural scale (e.g. 1.014) and multiplied by 1000; values >= 10 are assumed already on the x1000 scale. Moot while the LIS supplement is an empty template.")
log_line("- `central_bun_mgdl` assumes the same unit as urea (mg/dl); the raw header (`BUN/ÜRE AZOTU`) does not state a unit. Not used in any pre-specified analysis.")
log_line("- Reflectance columns are kept as numeric with `*` treated as not-reported (NA); no unit is stated in the source file so none is invented in the column name.")
log_line("")

# ---------------------------------------------------------------------------
# 12. Self-check: reconstruct the first submission's inclusion rule and
#     compare the resulting sample-number set to validation_cohort_n206.xlsx.
#     Informational only since 2026-11-28: the v4/v5 files no longer carries the
#     late-batch / missing-pH-SG structure of the files that produced the first
#     submission, so an exact match is not expected and does not stop the run.
# ---------------------------------------------------------------------------
legacy_like <- dat %>%
  filter(!(sample_no %in% c(discrepant_ids, identical_ids))) %>% # all duplicate sample numbers excluded
  filter(!is.na(strip_glucose_old) & strip_glucose_old != "*") %>% # old strip glucose column (the first submission's glucose), not LIS-aware
  filter(!is.na(ph_raw) & !is.na(sg_raw))

legacy_ids <- sort(unique(legacy_like$sample_no))

vc <- suppressMessages(readxl::read_excel(PATHS$legacy_cohort))
vc_ids <- sort(unique(vc$id))

only_in_reconstruction <- setdiff(legacy_ids, vc_ids)
only_in_legacy_206 <- setdiff(vc_ids, legacy_ids)

self_check_pass <- length(only_in_reconstruction) == 0 && length(only_in_legacy_206) == 0

log_line("### Self-check: reconstruction of the first submission (n = 206), informational")
log_line("")
log_line("Reconstruction rule: exclude all duplicate sample numbers, exclude rows with old-column strip glucose `*`, exclude rows missing pH or SG, no age filter.")
log_line("")
log_line("Reconstructed n = ", length(legacy_ids), "; validation_cohort_n206.xlsx n = ", length(vc_ids), ".")
log_line("")
if (self_check_pass) {
  log_line("**Result: the reconstructed sample-number set exactly matches validation_cohort_n206.xlsx.**")
} else {
  log_line("**Result: differs from validation_cohort_n206.xlsx (informational. The first submission excluded samples that then lacked pH and SG, the current file has them, so extra samples here are expected.)**")
  log_line("")
  log_line("In reconstruction but not in validation_cohort_n206.xlsx (n = ", length(only_in_reconstruction), "): ",
           paste(only_in_reconstruction, collapse = ", "))
  log_line("In validation_cohort_n206.xlsx but not in reconstruction (n = ", length(only_in_legacy_206), "): ",
           paste(only_in_legacy_206, collapse = ", "))
}
log_line("")

# ---------------------------------------------------------------------------
# 13. Write outputs.
# ---------------------------------------------------------------------------
dat_out <- dat %>%
  select(-.occurrence, -.row, -.dup_keep, -any_of("sample_date_parsed")) %>%
  rename(age_years = age)

saveRDS(dat_out, file.path(PATHS$processed_shared, "analysis_data.rds"))
write.csv(dat_out, file.path(PATHS$processed_shared, "analysis_data.csv"), row.names = FALSE, na = "")

log_line("### Output")
log_line("")
log_line("- data/processed/analysis_data.rds / .csv: ", nrow(dat_out), " rows, ", ncol(dat_out), " columns.")
log_line("- output/tables/flow.csv")
log_line("- output/logs/category_mapping.csv")
log_line("")
log_line("Note: this file (analysis_data.rds/.csv) and the eligibility flags")
log_line("(in_s_all, in_s_cc) it carries are variant-independent (all eligible")
log_line("samples). The ANALYSIS_VARIANT ('all_samples' vs 'one_per_patient')")
log_line("filter is applied downstream, once, in src/03_score.R.")
log_line("")

writeLines(LOG, file.path(PATHS$logs_shared, "prepare_data_log.md"))

cat("01_prepare_data.R complete. S_all =", n_s_all, " S_cc =", n_s_cc,
    " legacy-206 reconstruction (informational):", if (self_check_pass) "match" else "differs", "\n")
