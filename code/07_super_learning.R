


# setup for SL ------------------------------------------------------------

# useful for the CES-D models with random forest
options(future.globals.maxSize = Inf)

# process data in advance for super learning ----------------------------------------------

climbqol_orig <- climbqol # copy the data in case we need original later
climbqol_imputed <- completed_datasets[[1]]
climbqol_imputed$id <- factor(climbqol$id)

# make sure to include missing item counts so we can filter for those who
# weren't originally missing more than 5 items
climbqol_imputed$cesd_missing_count <- climbqol_orig$cesd_missing_count
climbqol_imputed$mfis_missing_count <- climbqol_orig$mfis_missing_count

# make sure we have disease category
# TODO: this should have been in the imputation model
climbqol_imputed$discate_desc <- climbqol_orig$discate_desc
climbqol_imputed <- mutate(
  climbqol_imputed,
  discate_desc = forcats::fct_na_value_to_level(discate_desc, level = 'Unknown/Missing')
)



# common methods for super learning and results ---------------------------

## --- common learners ---

sl_learners <- list(
  lm1   = lnr_lm,
  lm2   = lnr_lm,
  lm3   = lnr_lm,
  rf    = lnr_rf,
  xgb   = lnr_xgboost,
  earth = lnr_earth,
  gam1  = lnr_gam,
  gam2  = lnr_gam,
  lmer1 = lnr_lmer,
  lmer2 = lnr_lmer,
  lmer3 = lnr_lmer
)

## --- formula factory: works for mfis / ces_d (or anything with *_total, *_total_mis) ---

make_sl_formulas <- function(outcome_total) {
  # e.g. outcome_total = "mfis_total", outcome_mis = "mfis_total_mis"
  f <- function(rhs) {
    as.formula(paste(outcome_total, "~", rhs))
  }

  list(
    .default = f("age + time_since_firstsymp"),
    lm1      = f("age * time_since_firstsymp"),
    lm2      = f("age_bins * time_since_firstsymp_bins"),
    lm3      = f(paste0(
      "cut(age, breaks = c(15, 30, 40, 50, 60, 70, 85), ",
      "right = FALSE, include.lowest = TRUE) * ",
      "cut(time_since_firstsymp, breaks = c(0, 10, 20, 30, 40, 55), ",
      "right = FALSE, include.lowest = TRUE)")),
    gam1     = f("s(age) + s(time_since_firstsymp)"),
    gam2     = f("s(age, time_since_firstsymp)"),
    lmer1    = f("age * time_since_firstsymp + (1 | id)"),
    lmer2    = f("age * time_since_firstsymp + (age | id)"),
    lmer3    = f("age * time_since_firstsymp + (age + time_since_firstsymp | id)")
  )
}

## --- prediction grid based on full dataset (re-use across groups) ---

make_age_time_grid <- function(data, steps = 60) {
  age_seq  <- with(data, seq(min(age), max(age), length.out = steps))
  time_seq <- with(data, seq(min(time_since_firstsymp),
                             max(time_since_firstsymp),
                             length.out = steps))
  expand.grid(
    age = age_seq,
    time_since_firstsymp = time_seq
  )
}

## --- plot helper (re-use for MFIS / CES-D, any group) ---

plot_surface_df <- function(surface_df, z_col, title = NULL, ylabel = "Years Since First Symptom") {
  ggplot(
    data = surface_df,
    aes(
      x = age,
      y = time_since_firstsymp,
      fill = .data[[z_col]],
      z    = .data[[z_col]]
    )
  ) +
    geom_tile() +
    ylab(ylabel) +
    scale_fill_viridis_c(option = "magma") +
    ggtitle(title %||% "")
}



# fit and plot SL surface -------------------------------------------------

fit_surface_group <- function(data,
                              outcome_total,   # e.g. "mfis_total" or "ces_d_total"
                              # outcome_mis,     # e.g. "mfis_total_mis" or "ces_d_total_mis"
                              grid_base,       # from make_age_time_grid(...)
                              bad_indices,     # from outside_of_bulk_of_support_hdr(...)
                              group_label = "Overall") {

  formulas <- make_sl_formulas(outcome_total)

  sl_fit <- nadir::super_learner(
    data       = data,
    learners   = sl_learners,
    formulas   = formulas,
    cluster_ids = data$id
  )

  # prepare grid with appropriate *_mis and id for prediction
  newdat <- grid_base |>
    mutate(
      # !!outcome_mis := 0,
      !!outcome_total := 0,
      id = 0
    )

  z_name <- paste0(outcome_total, "_pred")

  bad_indices <- outside_of_bulk_of_support_hdr(
    newdat = data.frame(
      age = grid_base$age,
      time_since_firstsymp = grid_base$time_since_firstsymp
    ),
    data,
    cols = c("age", "time_since_firstsymp")
  )

  newdat <- newdat[!bad_indices, ]


  surface_df <- newdat |>
    mutate(
      !!z_name := as.numeric(predict(sl_fit, newdat))
    )


  plt <- plot_surface_df(surface_df, z_col = z_name, title = group_label)

  list(
    fit        = sl_fit,
    surface_df = surface_df,
    plot       = plt
  )
}


# setup for MFIS analysis -------------------------------------------------

# dataset for MFIS SL
climbqol_for_mfis_sl <- climbqol_imputed |>
  filter(mfis_missing_count <= 5) |>
  select(
    id,
    starts_with("age"),
    starts_with("time_since_firstsymp"),
    mfis_total,
    sex,
    discate_desc
  )

# common grid & support indicator
grid_base <- make_age_time_grid(climbqol)  # using original ranges


# MFIS analyses -----------------------------------------------------------

# overall
mfis_overall <- fit_surface_group(
  data         = climbqol_for_mfis_sl,
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Overall"
)
mfis_overall$fit$learner_weights
mfis_overall$plot

saveRDS(mfis_overall, here("intermediate_outputs/sl_fits/mfis_overall_sl.rds"))

# male
mfis_male <- fit_surface_group(
  data         = filter(climbqol_for_mfis_sl, sex == "M"),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Male"
)
mfis_male$fit$learner_weights
mfis_male$plot
saveRDS(mfis_male, here("intermediate_outputs/sl_fits/mfis_male_sl.rds"))

# female
mfis_female <- fit_surface_group(
  data         = filter(climbqol_for_mfis_sl, sex == "F"),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Female"
)
mfis_female$fit$learner_weights
mfis_female$plot
saveRDS(mfis_female, here("intermediate_outputs/sl_fits/mfis_female_sl.rds"))


# primary & secondary progressive
mfis_prim_sec <- fit_surface_group(
  data = filter(
    climbqol_for_mfis_sl,
    discate_desc %in% c("Primary Progressive MS",
                        "Secondary Progressive MS",
                        "Progressive Relapsing MS")
  ),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Primary & Secondary Progressive MS"
)
mfis_prim_sec$fit$learner_weights
mfis_prim_sec$plot
saveRDS(mfis_prim_sec, here("intermediate_outputs/sl_fits/mfis_prim_sec_sl.rds"))

# relapsing-remitting
mfis_rrms <- fit_surface_group(
  data = filter(
    climbqol_for_mfis_sl,
    discate_desc %in% c(
      "Relapsing-Remitting MS",
      "RIS - Clinically silent MS",
      "Demyelinating Disease",
      "Clinically Isolated Syndrome",
      "Suspected MS"
    )
  ),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Relapsing-Remitting MS"
)
mfis_rrms$fit$learner_weights
mfis_rrms$plot
saveRDS(mfis_rrms, here("intermediate_outputs/sl_fits/mfis_rrms_sl.rds"))



# identify prediction ranges for MFIS -------------------------------------

mfis_surfaces <- list(
  overall = mfis_overall$surface_df,
  male    = mfis_male$surface_df,
  female  = mfis_female$surface_df,
  prog    = mfis_prim_sec$surface_df,
  rrms    = mfis_rrms$surface_df
)

# Identify the prediction column
mfis_pred_col <- "mfis_total_pred"

MFIS_global_min <- min(sapply(mfis_surfaces, \(df) min(df[[mfis_pred_col]], na.rm = TRUE)))
MFIS_global_max <- max(sapply(mfis_surfaces, \(df) max(df[[mfis_pred_col]], na.rm = TRUE)))

MFIS_limits <- c(MFIS_global_min, MFIS_global_max)
MFIS_limits
MFIS_limits_floor_ceil <- c(floor(MFIS_limits[1]), ceiling(MFIS_limits[2]))


mfis_overall$plot + scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)
mfis_male$plot + scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)
mfis_female$plot + scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)
mfis_prim_sec$plot + scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)
mfis_rrms$plot + scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)




# setup for CES-D analysis ------------------------------------------------

# dataset for CESD SL
climbqol_for_cesd_sl <- climbqol_imputed |>
  filter(cesd_missing_count <= 5) |>
  select(
    id,
    starts_with("age"),
    starts_with("time_since_firstsymp"),
    ces_d_total,
    sex,
    discate_desc
  )



# CES-D analyses ----------------------------------------------------------


# overall
cesd_overall <- fit_surface_group(
  data         = climbqol_for_cesd_sl,
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Overall"
)
cesd_overall$fit$learner_weights
cesd_overall$plot
cesd_overall$plot + scale_fill_viridis_c(option = 'a')

saveRDS(cesd_overall, here("intermediate_outputs/sl_fits/cesd_overall_sl.rds"))

# male
cesd_male <- fit_surface_group(
  data         = filter(climbqol_for_cesd_sl, sex == "M"),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Male"
)
cesd_male$fit$learner_weights
cesd_male$plot + scale_fill_viridis_c(option = 'a')
saveRDS(cesd_male, here("intermediate_outputs/sl_fits/cesd_male_sl.rds"))

# female
cesd_female <- fit_surface_group(
  data         = filter(climbqol_for_cesd_sl, sex == "F"),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Female"
)
cesd_female$fit$learner_weights
cesd_female$plot
saveRDS(cesd_female, here("intermediate_outputs/sl_fits/cesd_female_sl.rds"))


# primary & secondary progressive
cesd_prim_sec <- fit_surface_group(
  data = filter(
    climbqol_for_cesd_sl,
    discate_desc %in% c("Primary Progressive MS",
                        "Secondary Progressive MS",
                        "Progressive Relapsing MS")
  ),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Primary & Secondary Progressive MS"
)
cesd_prim_sec$fit$learner_weights
cesd_prim_sec$plot
saveRDS(cesd_prim_sec, here("intermediate_outputs/sl_fits/cesd_prim_sec_sl.rds"))


# relapsing-remitting
cesd_rrms <- fit_surface_group(
  data = filter(
    climbqol_for_cesd_sl,
    discate_desc %in% c(
      "Relapsing-Remitting MS",
      "RIS - Clinically silent MS",
      "Demyelinating Disease",
      "Clinically Isolated Syndrome",
      "Suspected MS"
    )
  ),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Relapsing-Remitting MS"
)
cesd_rrms$fit$learner_weights
cesd_rrms$plot
saveRDS(cesd_rrms, here("intermediate_outputs/sl_fits/cesd_rrms_sl.rds"))


# identify prediction ranges for CES-D -------------------------------------

cesd_surfaces <- list(
  overall = cesd_overall$surface_df,
  male    = cesd_male$surface_df,
  female  = cesd_female$surface_df,
  prog    = cesd_prim_sec$surface_df,
  rrms    = cesd_rrms$surface_df
)

# Identify the prediction column
cesd_pred_col <- "ces_d_total_pred"

cesd_global_min <- min(sapply(cesd_surfaces, \(df) min(df[[cesd_pred_col]], na.rm = TRUE)))
cesd_global_max <- max(sapply(cesd_surfaces, \(df) max(df[[cesd_pred_col]], na.rm = TRUE)))

cesd_limits <- c(cesd_global_min, cesd_global_max)
cesd_limits
cesd_limits_floor_ceil <- c(floor(cesd_limits[1]), ceiling(cesd_limits[2]))


cesd_overall$plot + scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)
cesd_male$plot + scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)
cesd_female$plot + scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)
cesd_prim_sec$plot + scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)
cesd_rrms$plot + scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)



# format figures ----------------------------------------------------------

mfis_fig <-
  { mfis_overall$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') +
      mfis_male$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') +
      mfis_female$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') +
      mfis_prim_sec$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') + ggtitle("MFIS - Progressive MS") +
      mfis_rrms$plot + theme(legend.position = 'bottom')} + labs(fill = 'Mean MFIS Predicted') +
  plot_layout(design =
                "1123
                 1145") + plot_annotation(tag_levels = "A")

mfis_fig
ggsave("outputs/mfis_fig.png", width=12, height=6, scale = 1.25)

mfis_fig2 <-
  { mfis_overall$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil) +
      labs(fill = 'Mean MFIS Predicted') +

      mfis_male$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)  +
      labs(fill = 'Mean MFIS Predicted') +

      mfis_female$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)  +
      labs(fill = 'Mean MFIS Predicted') +

      mfis_prim_sec$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)  +
      labs(fill = 'Mean MFIS Predicted') +
      ggtitle("MFIS - Progressive MS") +

      mfis_rrms$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil) +
      labs(fill = 'Mean MFIS Predicted')
    } +
  plot_layout(design =
                "1123
                 1145", guides = 'collect') & theme(legend.position = 'bottom') &
  plot_annotation(tag_levels = "A")

mfis_fig2

ggsave("outputs/mfis_fig2.png", width=12, height=6, scale = 1.25)

cesd_fig <-
  { cesd_overall$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a') +
      labs(fill = 'Mean CES-D Predicted') +
      cesd_male$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a')  +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_female$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a')  +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_prim_sec$plot + theme(legend.position = 'bottom') +
      ggtitle("CES-D - Progressive MS") +
      scale_fill_viridis_c(option = 'a')  +
      labs(fill = 'Mean CES-D Predicted') +
      ggtitle("CES-D - Progressive MS") +

      cesd_rrms$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a') +
      labs(fill = 'Mean CES-D Predicted')
  } +
  plot_layout(design =
                "1123
                 1145") + plot_annotation(tag_levels = "A")

cesd_fig

ggsave("outputs/cesd_fig.png", width=12, height=6, scale = 1.25)



cesd_fig2 <-
  { cesd_overall$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil) +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_male$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)  +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_female$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)  +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_prim_sec$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)  +
      labs(fill = 'Mean CES-D Predicted') +
      ggtitle("CES-D - Progressive MS") +

      cesd_rrms$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil) +
      labs(fill = 'Mean CES-D Predicted')
    } +
  plot_layout(design =
                "1123
                 1145", guides = 'collect') &
  plot_annotation(tag_levels = "A") &
  theme(legend.position = 'bottom')


cesd_fig2

ggsave("outputs/cesd_fig2.png", width=12, height=6, scale = 1.25)

