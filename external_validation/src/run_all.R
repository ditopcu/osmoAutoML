# Run the full pipeline end to end, each step as its own Rscript process
# (fixes.md F9: self-contained scripts, nothing relies on another script's
# already-loaded session). Stops on the first failure. Writes
# output/logs/run_all_log.md (timings, stdout/stderr per step) and
# output/logs/sessionInfo.txt.
#
# 01_prepare_data.R and 02_integrity_checks.R are variant-independent
# (shared outputs, see src/00_config.R) and run exactly once. 03-06 (scoring,
# performance, additional analyses, sensitivity analyses, figures) then run
# once per ANALYSIS_VARIANT ("all_samples", "one_per_patient", 2026-09-24
# study request: both are always run and reported), each child Rscript
# process getting its variant via the OSMO_VARIANT environment variable
# (set here with Sys.setenv() before each variant's steps; child processes
# inherit the parent's environment).
#
# Run from the project root: Rscript src/run_all.R

source("src/00_config.R")

shared_scripts <- c(
  "src/01_prepare_data.R",
  "src/02_integrity_checks.R",
  "src/02b_dev_performance.R"
)
variant_scripts <- c(
  "src/03_score.R",
  "src/04_performance.R",
  "src/05_additional.R",
  "src/06_figures.R"
)
# 2026-11-30: with ROWS_ARE_DISTINCT_PATIENTS one_per_patient is identical to
# all_samples, so only all_samples runs. The variant machinery stays for FALSE.
variants <- if (isTRUE(ROWS_ARE_DISTINCT_PATIENTS)) "all_samples" else c("all_samples", "one_per_patient")

rscript_path <- file.path(R.home("bin"), "Rscript")

log_lines <- c("# run_all.R log", paste0("Run started: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")), "")
overall_start <- Sys.time()

run_script <- function(s) {
  cat(sprintf("\n=== Running %s (OSMO_VARIANT=%s) ===\n", s, Sys.getenv("OSMO_VARIANT", "(unset, defaults to all_samples)")))
  t0 <- Sys.time()
  res <- system2(rscript_path, args = shQuote(s), stdout = TRUE, stderr = TRUE)
  status <- attr(res, "status")
  if (is.null(status)) status <- 0L
  t1 <- Sys.time()
  dur <- as.numeric(difftime(t1, t0, units = "secs"))

  log_lines <<- c(log_lines,
                  sprintf("## %s", s),
                  sprintf("- duration: %.1f s", dur),
                  sprintf("- exit status: %d", status),
                  "", "```", res, "```", "")

  cat(sprintf("%s: exit status %d, %.1f s\n", s, status, dur))

  if (status != 0) {
    log_lines <<- c(log_lines, sprintf("**STOPPED: %s failed (exit status %d). Remaining steps not run.**", s, status))
    writeLines(log_lines, file.path(PATHS$logs_shared, "run_all_log.md"))
    stop(sprintf("run_all.R: %s failed with exit status %d. See output/logs/run_all_log.md for the full output.", s, status))
  }
  invisible(dur)
}

# ---------------------------------------------------------------------------
# 01, 02: shared steps, run once.
# ---------------------------------------------------------------------------
for (s in shared_scripts) run_script(s)

# ---------------------------------------------------------------------------
# 03-06: once per variant.
# ---------------------------------------------------------------------------
variant_durations <- setNames(numeric(length(variants)), variants)
for (variant in variants) {
  cat(sprintf("\n########## Variant: %s ##########\n", variant))
  Sys.setenv(OSMO_VARIANT = variant)
  log_lines <- c(log_lines, sprintf("# Variant: %s", variant), "")
  v_start <- Sys.time()
  for (s in variant_scripts) run_script(s)
  v_end <- Sys.time()
  variant_durations[[variant]] <- as.numeric(difftime(v_end, v_start, units = "secs"))
  log_lines <- c(log_lines, sprintf("**Variant %s total duration: %.1f s**", variant, variant_durations[[variant]]), "")
}
Sys.unsetenv("OSMO_VARIANT")

# 07: HTML report per variant (Python; set OSMO_PYTHON to choose the interpreter). Runs after both variants so each report can compare with the other.
python_path <- Sys.getenv("OSMO_PYTHON", "python")
run_python_step <- function(script, variant) {
  res <- system2(python_path, args = c(shQuote(script), "--variant", variant), stdout = TRUE, stderr = TRUE)
  status <- attr(res, "status"); if (is.null(status)) status <- 0L
  log_lines <<- c(log_lines, sprintf("## %s (%s)", script, variant), sprintf("- exit status: %d", status), "", "```", res, "```", "")
  if (status != 0) {
    writeLines(log_lines, file.path(PATHS$logs_shared, "run_all_log.md"))
    stop(sprintf("run_all.R: %s failed for %s. See output/logs/run_all_log.md.", script, variant))
  }
}
for (variant in variants) run_python_step("src/07_report.py", variant)

# 08, 09: manuscript tables and figures per variant (Python).
# Read only output/<variant>/tables, output/tables, output/logs and
# data/processed/<variant>; never edit any existing table (2026-09-24 study
# request, manuscript-output stage).
for (variant in variants) run_python_step("src/08_manuscript_tables.py", variant)
for (variant in variants) run_python_step("src/09_manuscript_figures.py", variant)

overall_end <- Sys.time()
total_dur <- as.numeric(difftime(overall_end, overall_start, units = "secs"))
log_lines <- c(log_lines,
               "# Summary",
               sprintf("- %s: %.1f s", names(variant_durations), variant_durations),
               sprintf("Run finished: %s", format(overall_end, "%Y-%m-%d %H:%M:%S %Z")),
               sprintf("Total duration: %.1f s", total_dur))
writeLines(log_lines, file.path(PATHS$logs_shared, "run_all_log.md"))

writeLines(capture.output(sessionInfo()), file.path(PATHS$logs_shared, "sessionInfo.txt"))

cat(sprintf("\nrun_all.R complete. Shared steps (%d) + %d variant(s) x %d steps succeeded in %.1f s total. See output/logs/run_all_log.md.\n",
            length(shared_scripts), length(variants), length(variant_scripts), total_dur))
