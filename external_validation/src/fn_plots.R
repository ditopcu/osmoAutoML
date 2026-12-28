# Plot helpers shared by 06_figures.R (and any script that wants a quick
# look). Reuses src/legacy/helpers.R's visual style (point/line colors,
# theme_bw) but fixes:
#   F5 - coord_cartesian() with data-driven limits, never scale_x/y_continuous
#        limits (which silently drop points before LOESS/other stat fitting).
#   F6 - plot_pb(): the common axis limit is max(reference, prediction), not
#        max(reference) alone, so predictions above the largest reference
#        value are never clipped out of the plot.
#   F7 - plot_ba_pct(): a single implementation (x = mean(reference,
#        prediction)) replaces the legacy dual-branch design where axis breaks
#        were only defined in one of the two branches. There is only one
#        branch here, so there is nothing left to fail depending on how it is
#        called.
# Source 00_config.R and fn_metrics.R before this file (needs MAB_PCT, fit_pb).

suppressPackageStartupMessages({
  library(ggplot2)
  library(patchwork)
})

.osmo_theme <- function() {
  ggplot2::theme_bw() +
    ggplot2::theme(
      axis.title = ggplot2::element_text(face = "bold"),
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      panel.grid.minor = ggplot2::element_line(colour = "gray90"),
      panel.grid.major = ggplot2::element_line(colour = "gray85")
    )
}

#' Passing-Bablok scatter plot with identity line, PB line and analytical CI
#' lines. Fix F5: coord_cartesian only. Fix F6: limit from max(reference,
#' prediction).
plot_pb <- function(reference, prediction, title = NULL,
                     x_lab = "Reference osmolality (mOsm/kg)",
                     y_lab = "Model osmolality (mOsm/kg)") {
  df <- data.frame(reference = reference, prediction = prediction)
  df <- df[is.finite(df$reference) & is.finite(df$prediction), ]

  pb <- fit_pb(df$reference, df$prediction)
  r_spear <- suppressWarnings(stats::cor(df$reference, df$prediction, method = "spearman"))

  lim_max <- max(df$reference, df$prediction, na.rm = TRUE) * 1.03 # F6
  lim <- c(0, lim_max)

  eq_lab <- sprintf("y = %.2f + %.2f x\nSpearman r = %.3f", pb$intercept, pb$slope, r_spear)

  ggplot2::ggplot(df, ggplot2::aes(reference, prediction)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, color = "springgreen3", linewidth = 1) +
    ggplot2::geom_abline(slope = pb$slope, intercept = pb$intercept, color = "steelblue", linewidth = 0.9) +
    ggplot2::geom_abline(slope = pb$slope_lo, intercept = pb$intercept_lo, color = "#A61953", linewidth = 0.6) +
    ggplot2::geom_abline(slope = pb$slope_hi, intercept = pb$intercept_hi, color = "#A61953", linewidth = 0.6) +
    ggplot2::geom_point(size = 2, alpha = 0.75, color = "#F25596") +
    ggplot2::coord_cartesian(xlim = lim, ylim = lim, expand = FALSE) + # F5
    ggplot2::annotate("label", x = -Inf, y = Inf, hjust = -0.05, vjust = 1.1, label = eq_lab, size = 3.1) +
    ggplot2::labs(title = title, x = x_lab, y = y_lab) +
    .osmo_theme() +
    ggplot2::theme(aspect.ratio = 1)
}

#' Bland-Altman percent-difference plot. x = mean(reference, prediction).
#' Fix F5: coord_cartesian only, data-driven y-limits (not a fixed +-100%).
plot_ba_pct <- function(reference, prediction, title = NULL, mab_pct = MAB_PCT,
                         x_lab = "Mean of reference and model (mOsm/kg)",
                         y_lab = "(Reference - Model) / mean x 100 (%)") {
  df <- data.frame(reference = reference, prediction = prediction)
  df <- df[is.finite(df$reference) & is.finite(df$prediction), ]
  df$mean_val <- (df$reference + df$prediction) / 2
  df$pct_diff <- pct_diff(df$reference, df$prediction)

  mean_diff <- mean(df$pct_diff)
  sd_diff <- stats::sd(df$pct_diff)
  loa_lo <- mean_diff - 1.96 * sd_diff
  loa_hi <- mean_diff + 1.96 * sd_diff

  y_span <- c(df$pct_diff, loa_lo, loa_hi, mab_pct, -mab_pct)
  y_pad <- 0.1 * (max(y_span) - min(y_span))
  y_lim <- c(min(y_span) - y_pad, max(y_span) + y_pad)
  x_lim <- c(0, max(df$mean_val, na.rm = TRUE) * 1.03)

  ggplot2::ggplot(df, ggplot2::aes(mean_val, pct_diff)) +
    ggplot2::geom_hline(yintercept = mab_pct, linetype = 3, color = "gray40") +
    ggplot2::geom_hline(yintercept = -mab_pct, linetype = 3, color = "gray40") +
    ggplot2::geom_hline(yintercept = 0, linetype = 2, color = "springgreen3", linewidth = 1) +
    ggplot2::geom_hline(yintercept = mean_diff, color = "steelblue", linewidth = 1) +
    ggplot2::geom_hline(yintercept = loa_lo, color = "#A61953", linewidth = 1) +
    ggplot2::geom_hline(yintercept = loa_hi, color = "#A61953", linewidth = 1) +
    ggplot2::geom_point(size = 2, alpha = 0.75, shape = 21, color = "#F25596", fill = "#F25596") +
    ggplot2::coord_cartesian(xlim = x_lim, ylim = y_lim, expand = FALSE) + # F5
    ggplot2::annotate("label", x = Inf, y = Inf, hjust = 1.02, vjust = 1.1, size = 3.1,
                       label = sprintf("Mean diff %.1f%%\nLoA %.1f to %.1f%%\nMAB +-%.1f%%", mean_diff, loa_lo, loa_hi, mab_pct)) +
    ggplot2::labs(title = title, x = x_lab, y = y_lab) +
    .osmo_theme()
}

#' LOESS calibration plot: prediction (y) vs reference (x), identity line.
#' Fix F5: coord_cartesian only, so LOESS is fit on the full data, not a
#' scale-limited subset.
plot_calibration <- function(reference, prediction, title = NULL,
                              x_lab = "Reference osmolality (mOsm/kg)",
                              y_lab = "Predicted osmolality (mOsm/kg)") {
  df <- data.frame(reference = reference, prediction = prediction)
  df <- df[is.finite(df$reference) & is.finite(df$prediction), ]
  lim_max <- max(df$reference, df$prediction, na.rm = TRUE) * 1.03
  lim <- c(0, lim_max)

  ggplot2::ggplot(df, ggplot2::aes(reference, prediction)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, color = "springgreen3", linewidth = 1) +
    ggplot2::geom_point(size = 2, alpha = 0.7, shape = 21, color = "#F25596", fill = "#F25596") +
    ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = TRUE, color = "steelblue", fill = "steelblue", alpha = 0.2) +
    ggplot2::coord_cartesian(xlim = lim, ylim = lim, expand = FALSE) + # F5
    ggplot2::labs(title = title, x = x_lab, y = y_lab) +
    .osmo_theme() +
    ggplot2::theme(aspect.ratio = 1)
}

#' Horizontal forest plot: one row per (subgroup_variable, subgroup_value),
#' point = estimate, whiskers = CI. `df` needs columns label (already
#' formatted), estimate, lo, hi.
plot_forest <- function(df, x_lab = "Within-MAB (%)", title = NULL) {
  df$label <- factor(df$label, levels = rev(df$label))
  ggplot2::ggplot(df, ggplot2::aes(x = estimate, y = label)) +
    ggplot2::geom_vline(xintercept = 0, linetype = 3, color = "gray60") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0.2, color = "#F25596", orientation = "y") +
    ggplot2::geom_point(size = 2.5, color = "#A61953") +
    ggplot2::labs(title = title, x = x_lab, y = NULL) +
    .osmo_theme()
}

#' Simple top-to-bottom flow diagram from a flow.csv-shaped data frame
#' (columns step, label, n_remaining).
plot_flow_diagram <- function(flow_df) {
  n <- nrow(flow_df)
  y <- rev(seq_len(n))
  df <- data.frame(x = 0, y = y, label = sprintf("%s\nn = %s", flow_df$label, flow_df$n_remaining))

  p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
    ggplot2::geom_rect(ggplot2::aes(xmin = -4, xmax = 4, ymin = y - 0.42, ymax = y + 0.42),
                        fill = "white", color = "black") +
    ggplot2::geom_text(ggplot2::aes(label = label), size = 3, lineheight = 0.9)

  if (n > 1) {
    seg <- data.frame(x = 0, xend = 0, y = y[-n] - 0.42, yend = y[-1] + 0.42)
    p <- p + ggplot2::geom_segment(data = seg, ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                                    arrow = ggplot2::arrow(length = ggplot2::unit(0.15, "cm")), inherit.aes = FALSE)
  }
  p + ggplot2::coord_cartesian(xlim = c(-4.3, 4.3), clip = "off") + ggplot2::theme_void()
}

#' Combine a named list of plots into one patchwork figure, tagged A, B, C, ...
combine_panels <- function(plot_list, ncol = 2) {
  patchwork::wrap_plots(plot_list, ncol = ncol) + patchwork::plot_annotation(tag_levels = "A")
}

#' Save a plot as 600 dpi TIFF (LZW) for submission and a PNG preview.
save_plot_pair <- function(plot, path_stub, width = 7, height = 7, dpi = 600) {
  tif_path <- paste0(path_stub, ".tif")
  png_path <- paste0(path_stub, ".png")
  ggplot2::ggsave(tif_path, plot, width = width, height = height, dpi = dpi,
                   compression = "lzw", device = "tiff", bg = "white")
  ggplot2::ggsave(png_path, plot, width = width, height = height, dpi = 150, device = "png", bg = "white")
  invisible(list(tif = tif_path, png = png_path))
}
