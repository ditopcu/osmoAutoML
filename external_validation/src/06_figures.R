# Figures, analysis_plan.md section 13: flow diagram, PB 2x2, BA 2x2,
# calibration 2x2 plus MC, subgroup forest plot for Model C within-MAB.
# 600 dpi TIFF (LZW) + PNG preview, output/figures/.
#
# Run from the project root: Rscript src/06_figures.R

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
})

source("src/00_config.R")
source("src/fn_metrics.R")
source("src/fn_plots.R")

predictions <- readRDS(file.path(PATHS$processed, "predictions.rds"))
flow <- read_csv(file.path(PATHS$tables_shared, "flow.csv"), show_col_types = FALSE) # shared, variant-independent
subgroups <- read_csv(file.path(PATHS$tables, "subgroups.csv"), show_col_types = FALSE)

primary_col <- if (PRIMARY_SET == "common") "in_s_cc" else "in_s_all" # 2026-09-23 decision: "model"
preds_primary <- predictions %>% filter(.data[[primary_col]])

# ---------------------------------------------------------------------------
# Flow diagram
# ---------------------------------------------------------------------------

p_flow <- plot_flow_diagram(flow)
save_plot_pair(p_flow, file.path(PATHS$figures, "flow_diagram"), width = 5, height = 9, dpi = 600)
cat("Flow diagram saved.\n")

# ---------------------------------------------------------------------------
# PB 2x2 (Models A-D, primary set)
# ---------------------------------------------------------------------------

pb_panels <- map(MODELS$model, function(m) {
  d <- preds_primary %>% filter(model == m)
  plot_pb(d$reference, d$prediction, title = MODELS$label[MODELS$model == m])
})
p_pb <- combine_panels(pb_panels, ncol = 2)
save_plot_pair(p_pb, file.path(PATHS$figures, "pb_2x2"), width = 10, height = 10, dpi = 600)
cat("PB 2x2 saved.\n")

# ---------------------------------------------------------------------------
# BA 2x2 (Models A-D, primary set)
# ---------------------------------------------------------------------------

ba_panels <- map(MODELS$model, function(m) {
  d <- preds_primary %>% filter(model == m)
  plot_ba_pct(d$reference, d$prediction, title = MODELS$label[MODELS$model == m])
})
p_ba <- combine_panels(ba_panels, ncol = 2)
save_plot_pair(p_ba, file.path(PATHS$figures, "ba_2x2"), width = 10, height = 10, dpi = 600)
cat("BA 2x2 saved.\n")

# ---------------------------------------------------------------------------
# Calibration 2x2 plus MC (Models A-D + MC, primary set for A-D; MC on its
# own S_all-based set, i.e. in_s_all, since MC is not one of MODELS$model).
# ---------------------------------------------------------------------------

calib_panels <- map(MODELS$model, function(m) {
  d <- preds_primary %>% filter(model == m)
  plot_calibration(d$reference, d$prediction, title = MODELS$label[MODELS$model == m])
})
d_mc <- predictions %>% filter(model == "MC", in_s_all)
calib_panels[["MC"]] <- plot_calibration(d_mc$reference, d_mc$prediction, title = "MC (manufacturer calculation)")

p_calib <- combine_panels(calib_panels, ncol = 3)
save_plot_pair(p_calib, file.path(PATHS$figures, "calibration_2x2_plus_mc"), width = 13, height = 9, dpi = 600)
cat("Calibration 2x2 + MC saved.\n")

# ---------------------------------------------------------------------------
# Subgroup forest plot for Model C within-MAB (S_cc, from output/tables/subgroups.csv)
# ---------------------------------------------------------------------------

forest_df <- subgroups %>%
  filter(model == "C", !is.na(within_mab_pct)) %>%
  mutate(label = ifelse(subgroup_variable == "Overall", "Overall",
                         paste0(subgroup_variable, ": ", subgroup_value)),
         label = paste0(label, " (n=", n, ")"),
         estimate = within_mab_pct, lo = within_mab_pct_lo, hi = within_mab_pct_hi) %>%
  arrange(subgroup_variable, subgroup_value)

p_forest <- plot_forest(forest_df, x_lab = "Model C within-MAB (%)",
                         title = "Model C within-MAB by subgroup (S_cc)")
save_plot_pair(p_forest, file.path(PATHS$figures, "subgroup_forest_model_c"), width = 8, height = 6, dpi = 600)
cat("Subgroup forest plot saved.\n")

cat("\n06_figures.R complete.\n")
