# read in imputed data ----------------------------------------------------

completed_datasets <- readRDS(
  here("intermediate_outputs/mi_mfis_cesd_completed_list_2lpmm.Rds"))


completed_datasets <- lapply(completed_datasets, function(df) {
  df |> dplyr::filter(!id %in% ids_for_removal)
})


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

# ensure discate_recoded, edss appear in climbqol_imputed
climbqol_imputed$discate_recoded <- climbqol$discate_recoded
climbqol_imputed$discate_recoded <- dplyr::if_else(is.na(climbqol_imputed$discate_recoded),
                                           climbqol_imputed$discate_desc,
                                           climbqol_imputed$discate_recoded)
climbqol_imputed$edss <- climbqol$edss
climbqol_imputed$edss_at_baseline <- climbqol$edss_at_baseline


# common methods for super learning and results ---------------------------

## --- common learners ---

sl_learners <- list(
  lm1   = lnr_lm,
  lm2   = lnr_lm,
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

fit_surface_group <- function(
    data,
    outcome_total,   # e.g. "mfis_total" or "ces_d_total"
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
climbqol_missing_lt5 <- climbqol_imputed |>
  filter(mfis_missing_count <= 5)

climbqol_for_mfis_sl <- climbqol_missing_lt5 |>
  select(
    id,
    starts_with("age"),
    starts_with("time_since_firstsymp"),
    mfis_total,
    sex,
    discate_desc,
    discate_recoded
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

# high edss
mfis_high_edss <- fit_surface_group(
  data         = filter(climbqol_for_mfis_sl, climbqol_missing_lt5$edss_at_baseline >= 5),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - High EDSS at Baseline (>=5)"
)
mfis_high_edss$fit$learner_weights
mfis_high_edss$plot
saveRDS(mfis_high_edss, here("intermediate_outputs/sl_fits/mfis_high_edss_sl.rds"))

# low edss
mfis_low_edss <- fit_surface_group(
  data         = filter(climbqol_for_mfis_sl, climbqol_missing_lt5$edss_at_baseline <= 3.5),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Low EDSS (<=3.5)"
)
mfis_low_edss$fit$learner_weights
mfis_low_edss$plot
saveRDS(mfis_low_edss, here("intermediate_outputs/sl_fits/mfis_low_edss_sl.rds"))

# primary & secondary progressive
mfis_prim_sec <- fit_surface_group(
  data = filter(
    climbqol_for_mfis_sl,
    discate_recoded %in% c("Progressive MS")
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
    discate_recoded == "Relapsing-Remitting MS"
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

climbqol_missing_lt5 <- climbqol_imputed |> filter(cesd_missing_count <= 5)

# dataset for CESD SL
climbqol_for_cesd_sl <-
  climbqol_missing_lt5 |>
  select(
    id,
    starts_with("age"),
    starts_with("time_since_firstsymp"),
    ces_d_total,
    sex,
    discate_desc,
    discate_recoded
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

# high edss
cesd_high_edss <- fit_surface_group(
  data         = filter(climbqol_for_cesd_sl, climbqol_missing_lt5$edss_at_baseline >= 5),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - High EDSS at Baseline (>=5)"
)
cesd_high_edss$fit$learner_weights
cesd_high_edss$plot
saveRDS(cesd_high_edss, here("intermediate_outputs/sl_fits/cesd_high_edss_sl.rds"))

# low edss
cesd_low_edss <- fit_surface_group(
  data         = filter(climbqol_for_cesd_sl, climbqol_missing_lt5$edss_at_baseline <= 3.5),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Low EDSS (<=3.5)"
)
cesd_low_edss$fit$learner_weights
cesd_low_edss$plot
saveRDS(cesd_low_edss, here("intermediate_outputs/sl_fits/cesd_low_edss_sl.rds"))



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
    discate_recoded == "Progressive MS"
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
    discate_recoded == "Relapsing-Remitting MS"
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


