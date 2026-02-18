
set.seed(task_i) # so each task has a different seed
imputation_i <- sample.int(n = 40, size = 1)

climbqol_orig <- climbqol # copy the data in case we need original later
climbqol_imputed <- readRDS(here("intermediate_outputs/mi_mfis_cesd_completed_list_2lpmm.Rds"))
climbqol_imputed <- lapply(climbqol_imputed, function(df) {
  df |> dplyr::filter(!id %in% ids_for_removal)
})

climbqol_imputed <- climbqol_imputed[[imputation_i]]

dir.create(here('intermediate_outputs/sl_fits/imputed_and_bootstrapped'))


# setup for SL ------------------------------------------------------------

# useful for the CES-D models with random forest
options(future.globals.maxSize = Inf)

# process data in advance for super learning ----------------------------------------------

# climbqol_imputed <- climbqol_imputed[
#   setdiff(
#     1:nrow(climbqol_imputed),
#     removed_for_lacking_discate_recoded), ]

climbqol_imputed$id <- factor(climbqol$id)

# make sure to include missing item counts so we can filter for those who
# weren't originally missing more than 5 items
climbqol_imputed$cesd_missing_count <- climbqol_orig$cesd_missing_count
climbqol_imputed$mfis_missing_count <- climbqol_orig$mfis_missing_count

# make sure we have disease category
# TODO: this should have been in the imputation model
climbqol_imputed$discate_desc <- climbqol_orig$discate_desc
climbqol_imputed$discate_recoded <- climbqol_orig$discate_recoded
climbqol_imputed <- mutate(
  climbqol_imputed,
  discate_desc = forcats::fct_na_value_to_level(discate_desc, level = 'Unknown/Missing'),
  discate_recoded = forcats::fct_na_value_to_level(discate_recoded, level = 'Unknown/Missing')
)

climbqol_imputed <- climbqol_imputed[sample.int(
  n = nrow(climbqol_imputed),
  size = nrow(climbqol_imputed),
  replace = TRUE
), ]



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
  select(
    id,
    starts_with("age"),
    starts_with("time_since_firstsymp"),
    mfis_total,
    sex,
    discate_desc,
    discate_recoded,
    mfis_missing_count
  ) |> filter(mfis_missing_count <= 5)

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

saveRDS(mfis_overall$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-mfis_overall_sl.rds")))

# male
mfis_male <- fit_surface_group(
  data         = filter(climbqol_for_mfis_sl, sex == "M"),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Male"
)
saveRDS(mfis_male$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-mfis_male_sl.rds")))

# female
mfis_female <- fit_surface_group(
  data         = filter(climbqol_for_mfis_sl, sex == "F"),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Female"
)
saveRDS(mfis_female$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-mfis_female_sl.rds")))


# primary & secondary progressive
mfis_prim_sec <- fit_surface_group(
  data = filter(
    climbqol_for_mfis_sl,
    discate_recoded == "Progressive MS"
  ),
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Primary & Secondary Progressive MS"
)
saveRDS(mfis_prim_sec$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-mfis_prim_sec_sl.rds")))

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
saveRDS(mfis_rrms$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-mfis_rrms_sl.rds")))



# setup for CES-D analysis ------------------------------------------------

# dataset for CESD SL
climbqol_for_cesd_sl <- climbqol_imputed |>
  select(
    id,
    starts_with("age"),
    starts_with("time_since_firstsymp"),
    ces_d_total,
    sex,
    discate_desc,
    discate_recoded,
    cesd_missing_count ) |>
  filter(cesd_missing_count <= 5)


# CES-D analyses ----------------------------------------------------------


# overall
cesd_overall <- fit_surface_group(
  data         = climbqol_for_cesd_sl,
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Overall"
)

saveRDS(cesd_overall$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-cesd_overall_sl.rds")))

# male
cesd_male <- fit_surface_group(
  data         = filter(climbqol_for_cesd_sl, sex == "M"),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Male"
)
saveRDS(cesd_male$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-cesd_male_sl.rds")))

# female
cesd_female <- fit_surface_group(
  data         = filter(climbqol_for_cesd_sl, sex == "F"),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Female"
)
saveRDS(cesd_female$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-cesd_female_sl.rds")))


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
saveRDS(cesd_prim_sec$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-cesd_prim_sec_sl.rds")))


# relapsing-remitting
cesd_rrms <- fit_surface_group(
  data = filter(
    climbqol_for_cesd_sl,
    discate_desc == "Relapsing-Remitting MS"
  ),
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Relapsing-Remitting MS"
)
saveRDS(cesd_rrms$plot$data, here("intermediate_outputs/sl_fits/imputed_and_bootstrapped", str_c(task_i, "-cesd_rrms_sl.rds")))

