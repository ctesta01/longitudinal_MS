# helper functions --------------------------------------------------------

# Pick closest available value in vec to target.
# - Prefer anything within tol; otherwise take globally closest.
closest_value <- function(vec, target, tol = NULL) {
  vec <- vec[is.finite(vec)]
  vec <- sort(unique(vec))

  if (length(vec) == 0) return(NA_real_)

  if (!is.null(tol)) {
    cand <- vec[abs(vec - target) <= tol]
    if (length(cand) > 0) {
      return(cand[which.min(abs(cand - target))])
    }
  }

  vec[which.min(abs(vec - target))]
}

# Generic: list + read RDS files matching a pattern in a directory
read_rds_matching <- function(dir, pattern) {
  files <- grep(list.files(here(dir)), pattern = pattern, value = TRUE)
  if (length(files) == 0) {
    stop("No files matched pattern '", pattern, "' in dir '", dir, "'.")
  }
  dfs <- lapply(files, \(x) readRDS(here(dir, x)))
  dplyr::bind_rows(dfs)
}

# Build point-estimate surface for geom_line (imputations dir)
# Returns: age, time_since_firstsymp, y_line
aggregate_line_surface <- function(dir, file_pattern, pred_col, y_name = "y_line") {
  df_raw <- read_rds_matching(dir, file_pattern)

  df_raw %>%
    group_by(age, time_since_firstsymp) %>%
    summarize(
      !!y_name := mean(.data[[pred_col]], na.rm = TRUE),
      .groups = "drop"
    )
}

# Build pooled uncertainty surface for geom_ribbon (imputed_and_bootstrapped dir)
# Returns: age, time_since_firstsymp, ci.low, ci.high  (and optionally sd)
aggregate_ribbon_surface <- function(dir, file_pattern, pred_col,
                                     lo_name = "ci.low", hi_name = "ci.high", sd_name = "sd") {
  df_raw <- read_rds_matching(dir, file_pattern)

  df_raw %>%
    group_by(age, time_since_firstsymp) %>%
    summarize(
      !!sd_name := sd(.data[[pred_col]], na.rm = TRUE),
      !!lo_name := quantile(.data[[pred_col]], 0.025, na.rm = TRUE),
      !!hi_name := quantile(.data[[pred_col]], 0.975, na.rm = TRUE),
      .groups = "drop"
    )
}

# Join line + ribbon surfaces (preferred: inner_join so the ribbon is defined where the line is)
# Returns: age, time_since_firstsymp, y_line, ci.low, ci.high, ...
combine_line_and_ribbon <- function(df_line, df_ribbon) {
  inner_join(df_line, df_ribbon, by = c("age", "time_since_firstsymp"))
}

# Build the df slice for a panel (works on the combined surface)
slice_ci <- function(df_agg, fixed_var, fixed_val_target, xvar, tol = NULL) {
  fixed_val <- closest_value(df_agg[[fixed_var]], fixed_val_target, tol = tol)

  out <- df_agg %>%
    filter(.data[[fixed_var]] == fixed_val) %>%
    arrange(.data[[xvar]])

  out <- out[!outside_of_bulk_of_support_hdr(out, climbqol), ]

  attr(out, "fixed_value_used") <- fixed_val
  out
}

make_ci_slices <- function(df_agg,
                           tol_age = 0.6, tol_ysfs2 = 0.3, tol_ysfs30 = 0.5) {
  list(
    ci_age30  = slice_ci(df_agg, "age", 30, "time_since_firstsymp", tol = tol_age),
    ci_age60  = slice_ci(df_agg, "age", 60, "time_since_firstsymp", tol = tol_age),
    ci_ysfs2  = slice_ci(df_agg, "time_since_firstsymp", 2,  "age", tol = tol_ysfs2),
    ci_ysfs30 = slice_ci(df_agg, "time_since_firstsymp", 30, "age", tol = tol_ysfs30)
  )
}

# plotting ---------------------------------------------------------------

# Note: dat must contain yvar (line) and lo/hi (ribbon)
plot_ci_panel <- function(dat, xvar, title,
                          yvar = "y_line",
                          lo = "ci.low",
                          hi = "ci.high",
                          xlab = NULL,
                          ylab = NULL,
                          ylim = NULL) {

  if (is.null(xlab)) xlab <- xvar
  if (is.null(ylab)) ylab <- yvar

  p <- ggplot(
    dat,
    aes(
      x = .data[[xvar]],
      y = .data[[yvar]],
      ymin = .data[[lo]],
      ymax = .data[[hi]]
    )
  ) +
    geom_ribbon(alpha = 0.30, linewidth = 0) +
    geom_line() +
    theme_bw() +
    ggtitle(title) +
    xlab(xlab) +
    ylab(ylab) +
    theme(
      legend.position = "none",
      title = element_text(size = 9)
    )

  if (!is.null(ylim)) p <- p + coord_cartesian(ylim = ylim)
  p
}

plot_ci_4panel <- function(slices,
                           outcome_label = "Outcome",
                           yvar = "y_line",
                           ylim = NULL) {

  p1 <- plot_ci_panel(
    slices$ci_age30,
    xvar = "time_since_firstsymp",
    title = paste0(outcome_label, " Predicted at Age 30"),
    yvar = yvar,
    xlab = "Years Since First Symptom",
    ylab = paste0("Predicted ", outcome_label),
    ylim = ylim
  ) +
  labs(tag = 'B')

  p2 <- plot_ci_panel(
    slices$ci_age60,
    xvar = "time_since_firstsymp",
    title = paste0(outcome_label, " Predicted at Age 60"),
    yvar = yvar,
    xlab = "Years Since First Symptom",
    ylab = paste0("Predicted ", outcome_label),
    ylim = ylim
  ) +
  labs(tag = 'C')

  p3 <- plot_ci_panel(
    slices$ci_ysfs2,
    xvar = "age",
    title = paste0(outcome_label, " Predicted at YSFS 2"),
    yvar = yvar,
    xlab = "Age (Years)",
    ylab = paste0("Predicted ", outcome_label),
    ylim = ylim
  ) +
  labs(tag = 'D')

  p4 <- plot_ci_panel(
    slices$ci_ysfs30,
    xvar = "age",
    title = paste0(outcome_label, " Predicted at YSFS 30"),
    yvar = yvar,
    xlab = "Age (Years)",
    ylab = paste0("Predicted ", outcome_label),
    ylim = ylim
  ) +
  labs(tag = 'E')

  (p1 | p2) / (p3 | p4)
}

# =========================
# MFIS: line from imputations, ribbon from imputed_and_bootstrapped
# =========================

mfis_line <- aggregate_line_surface(
  dir = "intermediate_outputs/sl_fits/imputations/",
  file_pattern = "-mfis_overall_sl\\.rds$",
  pred_col = "mfis_total_pred",
  y_name = "mfis_avg_line"
)

mfis_ribbon <- aggregate_ribbon_surface(
  dir = "intermediate_outputs/sl_fits/imputed_and_bootstrapped/",
  file_pattern = "-mfis_overall_sl\\.rds$",
  pred_col = "mfis_total_pred",
  lo_name = "ci.low",
  hi_name = "ci.high",
  sd_name = "sd"
)

mfis_combined <- combine_line_and_ribbon(mfis_line, mfis_ribbon)

mfis_slices <- make_ci_slices(mfis_combined)

mfis_ci_fig <- plot_ci_4panel(
  slices = mfis_slices,
  outcome_label = "MFIS",
  yvar = "mfis_avg_line",
  ylim = c(18.25, 33.5)
)

mfis_avg_plots$A@data <- mfis_avg_plots$A@data[
  !outside_of_bulk_of_support_hdr(mfis_avg_plots$A@data, climbqol),
]

mfis_avg_plt <- mfis_avg_plots$A +
  ylab("Years Since First Symptom (YSFS)") +
  xlab("Age") +
  labs(fill = "Predicted Average MFIS") +
  scale_fill_viridis_c(option = "magma", n.breaks = 4) +
  ggtitle(
    "Predicted Fatigue Outcomes (MFIS)",
    "Across Age and Years Since First Symptoms in All Study Participants"
  ) +
  labs(tag = 'A')

mfis_avg_plt +
  mfis_ci_fig

ggsave(
  "outputs/mfis_overall_with_uncertainty_4panel_crosssections.png",
  width = 12, height = 6, scale = 0.9
)
ggsave(
  "outputs/mfis_overall_with_uncertainty_4panel_crosssections.tiff",
  width = 12, height = 6, scale = 0.9
)

# export::graph2eps(
#   x = mfis_avg_plt + mfis_ci_fig,
#   file = "outputs/mfis_overall_with_uncertainty_4panel_crosssections.eps",
#   width = 12/0.9, height = 6/0.9, fallback_resolution = 600
# )


legend <- cowplot::get_legend(mfis_avg_plt)
png(here("outputs/figure3_mfis_legend.png"), width=3, height=.5, units = 'in', res = 300)
grid.newpage()
grid.draw(legend)
dev.off()


Cairo::CairoTIFF(
  file = here("outputs/figure3_mfis_legend.tiff"),
  width = 3.5, height = .5, units = 'in', dpi = 300)
grid.newpage()
grid.draw(legend)
dev.off()


# =========================
# CES-D: line from imputations, ribbon from imputed_and_bootstrapped
# =========================

cesd_line <- aggregate_line_surface(
  dir = "intermediate_outputs/sl_fits/imputations/",
  file_pattern = "-cesd_overall_sl\\.rds$",
  pred_col = "ces_d_total_pred",
  y_name = "cesd_avg_line"
)

cesd_ribbon <- aggregate_ribbon_surface(
  dir = "intermediate_outputs/sl_fits/imputed_and_bootstrapped/",
  file_pattern = "-cesd_overall_sl\\.rds$",
  pred_col = "ces_d_total_pred",
  lo_name = "ci.low",
  hi_name = "ci.high",
  sd_name = "sd"
)

cesd_combined <- combine_line_and_ribbon(cesd_line, cesd_ribbon)

cesd_slices <- make_ci_slices(cesd_combined)

cesd_ci_fig <- plot_ci_4panel(
  slices = cesd_slices,
  outcome_label = "CES-D",
  yvar = "cesd_avg_line",
  ylim = c(6.5, 12)
)

cesd_avg_plots$A@data <- cesd_avg_plots$A@data[
  !outside_of_bulk_of_support_hdr(cesd_avg_plots$A@data, climbqol),
]

cesd_avg_plt <- cesd_avg_plots$A +
  ylab("Years Since First Symptom (YSFS)") +
  xlab("Age") +
  labs(fill = "Predicted Average CES-D") +
  scale_fill_viridis_c(option = "D", n.breaks = 4) +
  ggtitle(
    "Predicted Depression Outcomes (CES-D)",
    "Across Age and Years Since First Symptoms in All Study Participants"
  ) +
  labs(tag = 'A')

cesd_avg_plt +
  cesd_ci_fig

ggsave(
  "outputs/cesd_overall_with_uncertainty_4panel_crosssections.png",
  width = 12, height = 6, scale = 0.9
)
ggsave(
  "outputs/cesd_overall_with_uncertainty_4panel_crosssections.tiff",
  width = 12, height = 6, scale = 0.9
)


legend <- cowplot::get_legend(cesd_avg_plt)
png(here("outputs/figure1_cesd_legend.png"), width=3.5, height=.5, units = 'in', res = 300)
grid.newpage()
grid.draw(legend)
dev.off()

Cairo::CairoTIFF(
  file = here("outputs/figure1_cesd_legend.tiff"),
  width = 4, height = .5, units = 'in', dpi = 300)
grid.newpage()
grid.draw(legend)
dev.off()

