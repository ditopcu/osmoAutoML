# Example of the local, sample-specific rules. Copy this file to config_local.R
# (project root) and edit it. config_local.R is listed in .gitignore. Never
# commit it. All sample numbers and values below are fake placeholders.
#
# src/00_config.R reads config_local.R if it exists. Any object you leave out
# keeps its empty default.

# Discrepant duplicate sample numbers. One of "exclude" (default),
# "keep_first", "keep_second", "keep_both_as_separate".
DUPLICATE_RULES <- list(
  "0000000001" = "keep_first",
  "0000000002" = "keep_second"
)

# Creatinine entries that are not strip categories: raw value -> training
# category ("10", "50", "100" or "200").
CREATININE_LOCAL_MAP <- list(
  "999" = "10"
)

# Age and sex (E = male, K = female) for samples with empty source cells.
DEMOGRAPHIC_FIXES <- data.frame(
  sample_no = c(0000000003),
  age       = c(99),
  sex       = c("E"),
  stringsAsFactors = FALSE
)

# Sample numbers removed from the first-submission input before the
# reproduction check (src/02_integrity_checks.R). The check expects 206 rows
# after removal.
LEGACY_EXCLUDE_IDS <- c(0000000004, 0000000005)

# Folder of the original model development project (optional, read-only).
REF_DIR <- "path/to/development_project"
