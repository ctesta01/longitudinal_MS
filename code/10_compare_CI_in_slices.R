
# ----------------------------
# Helpers: closest match + slice
# ----------------------------

closest_value <- function(vec, target, tol = NULL) {
  vec <- vec[is.finite(vec)]
  vec <- sort(unique(vec))
  if (length(vec) == 0) return(NA_real_)

  if (!is.null(tol)) {
    cand <- vec[abs(vec - target) <= tol]
    if (length(cand) > 0) return(cand[which.min(abs(cand - target))])
  }
  vec[which.min(abs(vec - target))]
}

slice_panel <- function(df_agg, fixed_var, fixed_target, xvar, tol = NULL) {
  fixed_used <- closest_value(df_agg[[fixed_var]], fixed_target, tol = tol)

  out <- df_agg %>%
    filter(.data[[fixed_var]] == fixed_used) %>%
    arrange(.data[[xvar]])

  attr(out, "fixed_value_used") <- fixed_used
  out
}

# ----------------------------
# Read + aggregate predictions
# ----------------------------

read_group_files <- function(measure, group_key, dir = here("intermediate_outputs/sl_fits/imputed_and_bootstrapped")) {
  pat <- paste0("-", measure, "_", group_key, "_sl\\.rds$")
  files <- list.files(dir, pattern = pat, full.names = TRUE)
  if (length(files) == 0) stop("No files matched pattern: ", pat)
  bind_rows(lapply(files, readRDS))
}

aggregate_surface <- function(df, pred_var) {
  df %>%
    group_by(age, time_since_firstsymp) %>%
    summarize(
      avg = mean(.data[[pred_var]], na.rm = TRUE),
      sd = sd(.data[[pred_var]], na.rm = TRUE),
      ci.low = quantile(.data[[pred_var]], 0.025, na.rm = TRUE),
      ci.high = quantile(.data[[pred_var]], 0.975, na.rm = TRUE),
      .groups = "drop"
    )
}

build_df_agg <- function(measure, pred_var,
                         dir = here("intermediate_outputs/sl_fits/imputed_and_bootstrapped")) {
  df_prim_sec_raw <- read_group_files(measure, "prim_sec", dir = dir)
  df_rrms_raw     <- read_group_files(measure, "rrms",     dir = dir)

  df_prim_sec <- aggregate_surface(df_prim_sec_raw, pred_var) %>% mutate(type = "prim_sec")
  df_rrms     <- aggregate_surface(df_rrms_raw,     pred_var) %>% mutate(type = "rrms")

  bind_rows(df_rrms, df_prim_sec)
}

# ----------------------------
# Plotting
# ----------------------------

plot_panel <- function(df_slice, xvar,
                       title, ylab,
                       legend_title = "Disease Status at Baseline") {
  ggplot(
    df_slice,
    aes(
      x = .data[[xvar]],
      y = avg,
      ymin = ci.low,
      ymax = ci.high,
      color = type,
      fill = type
    )
  ) +
    geom_ribbon(alpha = 0.30, linewidth = 0) +
    geom_line() +
    theme_bw() +
    scale_color_discrete(labels = c(
      rrms = "Relapsing MS",
      prim_sec = "Progressive MS"
    )) +
    scale_fill_discrete(labels = c(
      rrms = "Relapsing MS",
      prim_sec = "Progressive MS"
    )) +
    labs(
      title = title,
      x = if (xvar == "time_since_firstsymp") "Years Since First Symptom" else "Age",
      y = ylab,
      fill = legend_title,
      color = legend_title
    ) +
    theme(legend.position = "bottom")
}

plot_4panel <- function(df_agg,
                        outcome_label,
                        tol_age = 0.6,
                        tol_ysfs2 = 0.3,
                        tol_ysfs30 = 0.5) {
  # Age-fixed panels (x = time_since_firstsymp)
  p_age30 <- slice_panel(df_agg, "age", 30, "time_since_firstsymp", tol = tol_age)
  p_age60 <- slice_panel(df_agg, "age", 60, "time_since_firstsymp", tol = tol_age)


  # YSFS-fixed panels (x = age)
  p_ysfs2  <- slice_panel(df_agg, "time_since_firstsymp", 2,  "age", tol = tol_ysfs2)
  p_ysfs30 <- slice_panel(df_agg, "time_since_firstsymp", 30, "age", tol = tol_ysfs30)

  # restrict visualization to 95% bulk of support
  p_age30 <- p_age30[! outside_of_bulk_of_support_hdr(p_age30, climbqol),]
  p_age60 <- p_age60[! outside_of_bulk_of_support_hdr(p_age60, climbqol),]
  p_ysfs2 <- p_ysfs2[! outside_of_bulk_of_support_hdr(p_ysfs2, climbqol),]
  p_ysfs30 <- p_ysfs30[! outside_of_bulk_of_support_hdr(p_ysfs30, climbqol),]

  # Titles show the fixed value used
  t_age30  <- sprintf("%s Predicted at Age 30", outcome_label, attr(p_age30, "fixed_value_used"))
  t_age60  <- sprintf("%s Predicted at Age 60", outcome_label, attr(p_age60, "fixed_value_used"))
  t_ysfs2  <- sprintf("%s Predicted at YSFS 2", outcome_label, attr(p_ysfs2, "fixed_value_used"))
  t_ysfs30 <- sprintf("%s Predicted at YSFS 30", outcome_label, attr(p_ysfs30, "fixed_value_used"))

  g1 <- plot_panel(p_age30,  "time_since_firstsymp", t_age30,  ylab = paste0("Predicted ", outcome_label))
  g2 <- plot_panel(p_age60,  "time_since_firstsymp", t_age60,  ylab = paste0("Predicted ", outcome_label))
  g3 <- plot_panel(p_ysfs2,  "age",                 t_ysfs2,  ylab = paste0("Predicted ", outcome_label))
  g4 <- plot_panel(p_ysfs30, "age",                 t_ysfs30, ylab = paste0("Predicted ", outcome_label))

  # 2x2 with shared legend at bottom
  (g1 + g2) / (g3 + g4) +
    plot_layout(guides = "collect") &
    plot_annotation(tag_levels = 'A') &
    theme(legend.position = "bottom")
}

# ----------------------------
# Run: MFIS + CES-D
# ----------------------------

# MFIS
df_mfis <- build_df_agg(measure = "mfis", pred_var = "mfis_total_pred")
mfis_4panel <- plot_4panel(df_mfis, outcome_label = "MFIS")
mfis_4panel

ggsave("outputs/rrms_vs_primary_in_mfis.png",
       width = 12, height = 11, scale = .6)
ggsave("outputs/rrms_vs_primary_in_mfis.tiff",
       width = 12, height = 11, scale = .6)


legend <- cowplot::get_legend(mfis_4panel)
png(here("outputs/figure2_mfis_legend.png"), width=5.5, height=.5, units = 'in', res = 300)
grid.newpage()
grid.draw(legend)
dev.off()

Cairo::CairoTIFF(
  file = here("outputs/figure1_cesd_legend.tiff"),
  width = 6, height = .5, units = 'in', dpi = 300)
grid.newpage()
grid.draw(legend)
dev.off()



# mfis_avg_plots$A is from 08d_process_bootstrap_results
# { mfis_avg_plots$A +
#   ylab("Years Since First Symptom (YSFS)") +
#   xlab("Age") +
#   labs(fill = 'Predicted Average MFIS') +
#   scale_fill_viridis_c(option = 'magma', n.breaks = 4) +
#   ggtitle("MFIS - Overall") } +
#   mfis_4panel

# CES-D
df_cesd <- build_df_agg(measure = "cesd", pred_var = "ces_d_total_pred")
cesd_4panel <- plot_4panel(df_cesd, outcome_label = "CES-D")
cesd_4panel

ggsave("outputs/rrms_vs_primary_in_cesd.png",
       width = 12, height = 11, scale = .6)

ggsave("outputs/rrms_vs_primary_in_cesd.tiff",
       width = 12, height = 11, scale = .6)

legend <- cowplot::get_legend(cesd_4panel)
png(here("outputs/figure4_cesd_legend.png"), width=5.5, height=.5, units = 'in', res = 300)
grid.newpage()
grid.draw(legend)
dev.off()

Cairo::CairoTIFF(
  file = here("outputs/figure4_cesd_legend.tiff"),
  width = 6, height = .5, units = 'in', dpi = 300)
grid.newpage()
grid.draw(legend)
dev.off()
