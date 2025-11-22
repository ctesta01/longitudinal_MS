

# process for super learning ----------------------------------------------

climbqol_orig <- climbqol # copy the data in case we need original later
climbqol$id <- factor(climbqol$id)



# handling missingness ----------------------------------------------------

# reporting on missingness
# ========================


mfis_items <- paste0("mfis_", 1:21)

mfis_summary <- climbqol %>%
  filter(! is.na(dob), ! is.na(firstsymp_year)) |>
  # count how many items are non-missing per row
  mutate(
    n_items_non_missing = rowSums(!is.na(across(all_of(mfis_items)))),
    all_items_missing    = n_items_non_missing == 0,
    some_items_missing   = n_items_non_missing > 0 &
      n_items_non_missing < length(mfis_items)
  ) %>%
  # restrict to rows where mfis_total is missing
  filter(is.na(mfis_total)) %>%
  summarise(
    n_missing_total                 = n(),
    n_missing_total_all_items_miss  = sum(all_items_missing),
    n_missing_total_some_items_miss = sum(some_items_missing),
    n_missing_total_no_items_miss   = sum(n_items_non_missing == length(mfis_items))
  )

mfis_summary
# so 1135 of 4891 observations are missing mfis_total
# of those 1135, 1101 are missing ALL items in the MFIS instrument;
# so I think it's completely fine to impute the mfis_total


cesd_items <- paste0("ces_d_", 1:20)

cesd_summary <- climbqol %>%
  # count non-missing CES-D items
  mutate(
    n_items_non_missing = rowSums(!is.na(across(all_of(cesd_items)))),
    all_items_missing    = n_items_non_missing == 0,
    some_items_missing   = n_items_non_missing > 0 &
      n_items_non_missing < length(cesd_items)
  ) %>%
  # restrict to rows where the total score is missing
  filter(is.na(ces_d_total)) %>%
  summarise(
    n_missing_total                 = n(),
    n_missing_total_all_items_miss  = sum(all_items_missing),
    n_missing_total_some_items_miss = sum(some_items_missing),
    n_missing_total_no_items_miss   = sum(n_items_non_missing == length(cesd_items))
  )

cesd_summary
# on the other hand, ces_d_total is only missing for 110 values, most
# of which (74) have some items but not all


# set missingness flags ---------------------------------------------------

item_vars  <- c(mfis_items, cesd_items)

# copy data for mice before creating missingness flags (don't need to impute those)
data_for_mice <- climbqol |> select(
  id, id_origin, question_date,
  starts_with("qol"),
  starts_with("msss"),
  starts_with("ces_d"),
  starts_with("mfis_"),
  starts_with("pdq_"),
  starts_with("mhi_"),
  starts_with("efp_"),
  starts_with("hwq_"),
  starts_with("stai_"),
  starts_with("wpai_"),
  starts_with("tsqm_"),
  sex, race_desc,
  ethnicity_desc,
  firstsymp_year,
  starts_with("med_"),
  age,
  age_firstsymp,
  time_since_firstsymp
  )


# set missingness flags
climbqol <- climbqol %>%
  mutate(
    across(
      all_of(c("mfis_total", "ces_d_total")),
      ~ as.integer(is.na(.x)),
      .names = "{.col}_mis"
    )
  )


# ---------------------------------------------
# 3. Initialize mice, then customize methods & predictorMatrix
# ---------------------------------------------

ini  <- mice(data_for_mice, m = 1, maxit = 0, print = FALSE)
meth <- ini$method
pred <- ini$predictorMatrix

pred[,] <- 0
pred[item_vars, item_vars] <- 1
diag(pred) <- 0  # an item does not predict itself

# ---------------------------------------------
# 4. Run mice with a SINGLE imputed dataset (m = 1)
# ---------------------------------------------

imp <- mice(
  data_for_mice,
  m = 1,
  method = meth,
  predictorMatrix = pred,
  maxit = 10,
  seed = 2025,
  print = FALSE
)

climbqol_imp <- complete(imp, 1)


climbqol[, cesd_items] <- climbqol_imp[, cesd_items]
climbqol[, mfis_items] <- climbqol_imp[, mfis_items]

climbqol <- climbqol |> score_ces_d()
climbqol <- climbqol |> score_mfis()

# prep for super learner --------------------------------------------------


# climbqol_complete <- complete.cases(climbqol[,c('age', 'time_since_firstsymp', 'mfis_total')])
# climbqol_complete <- climbqol[climbqol_complete, ]
# climbqol_complete <- climbqol_complete |> select(starts_with("age"), starts_with("time_since_firstsymp"), mfis_total)

climbqol_for_mfis_sl <- climbqol |> select(id, starts_with("age"),
                                           starts_with("time_since_firstsymp"),
                                           mfis_total,
                                           mfis_total_mis)

sl_fit <- nadir::super_learner(
  data = climbqol_for_mfis_sl,
  learners = list(
    lm1 = lnr_lm,
    lm2 = lnr_lm,
    rf = lnr_rf,
    xgb = lnr_xgboost,
    gam1 = lnr_gam,
    gam2 = lnr_gam,
    lmer1 = lnr_lmer,
    lmer2 = lnr_lmer,
    lmer3 = lnr_lmer
    ),
  formulas = list(
    .default = mfis_total ~ age + time_since_firstsymp + mfis_total_mis,
    lm1 = mfis_total ~ age*time_since_firstsymp + mfis_total_mis,
    lm2 = mfis_total ~ age_bins*time_since_firstsymp_bins + mfis_total_mis,
    gam1 = mfis_total ~ s(age) + s(time_since_firstsymp) + mfis_total_mis,
    gam2 = mfis_total ~ s(age, time_since_firstsymp) + mfis_total_mis,
    lmer1 = mfis_total ~ age*time_since_firstsymp + (1 | id) + mfis_total_mis,
    lmer2 = mfis_total ~ age * time_since_firstsymp + (age | id) + mfis_total_mis,
    lmer3 = mfis_total ~ age * time_since_firstsymp + (age + time_since_firstsymp | id) + mfis_total_mis
  ),
  cluster_ids = climbqol$id)

sl_fit$learner_weights


steps <- 30
age <- with(climbqol, seq(min(age), max(age), length = steps) )
time_since_firstsymp <-  with(climbqol, seq(min(time_since_firstsymp), max(time_since_firstsymp), length = steps) )

newdat <- expand.grid(age = age, time_since_firstsymp = time_since_firstsymp, mfis_total_mis = 0)
newdat <- newdat |> mutate(
  age_bins = cut(age, c(0, 30, 40, 50, 60, 70, 100),
                 labels = c(
                   '[18, 30)',
                   '[30, 40)',
                   '[40, 50)',
                   '[50, 60)',
                   '[60, 70)',
                   '[70, 82]')),
  time_since_firstsymp_bins =
    cut(time_since_firstsymp,
        c(seq(0, 40, by = 10), 60),
        labels = c(paste0(seq(0, 30, by=10), '-', seq(10, 40, by=10)), '40+')),
  mfis_total = 0
)

surface_df <- data.frame(
  age = newdat$age,
  time_since_firstsymp = newdat$time_since_firstsymp,
  MFIS_preds = predict(sl_fit, newdat))

bad_indices <- outside_of_bulk_of_support_hdr(surface_df, climbqol,
                                              cols = c('age', 'time_since_firstsymp'))

surface_df <- surface_df[! bad_indices, ]

ggplot(
  data = surface_df,
  aes(
    x = age,
    y = time_since_firstsymp,
    fill = MFIS_preds,
    z = MFIS_preds)) +
  geom_tile() +
  geom_contour(color = 'black') +
  scale_fill_viridis_c(option = 'magma')



# male --------------------------------------------------------------------

climbqol_for_mfis_sl <- climbqol |> select(id, starts_with("age"),
                                           starts_with("time_since_firstsymp"),
                                           sex,
                                           mfis_total,
                                           mfis_total_mis)

climbqol_for_mfis_sl_male <- climbqol_for_mfis_sl |> filter(sex == 'M')

sl_fit <- nadir::super_learner(
  data = climbqol_for_mfis_sl_male ,
  learners = list(
    lm1 = lnr_lm,
    lm2 = lnr_lm,
    rf = lnr_rf,
    xgb = lnr_xgboost,
    gam1 = lnr_gam,
    gam2 = lnr_gam,
    lmer1 = lnr_lmer,
    lmer2 = lnr_lmer,
    lmer3 = lnr_lmer
  ),
  formulas = list(
    .default = mfis_total ~ age + time_since_firstsymp + mfis_total_mis,
    lm1 = mfis_total ~ age*time_since_firstsymp + mfis_total_mis,
    lm2 = mfis_total ~ age_bins*time_since_firstsymp_bins + mfis_total_mis,
    gam1 = mfis_total ~ s(age) + s(time_since_firstsymp) + mfis_total_mis,
    gam2 = mfis_total ~ s(age, time_since_firstsymp) + mfis_total_mis,
    lmer1 = mfis_total ~ age*time_since_firstsymp + (1 | id) + mfis_total_mis,
    lmer2 = mfis_total ~ age * time_since_firstsymp + (age | id) + mfis_total_mis,
    lmer3 = mfis_total ~ age * time_since_firstsymp + (age + time_since_firstsymp | id) + mfis_total_mis
  ),
  cluster_ids = climbqol_for_mfis_sl_male$id)

sl_fit$learner_weights


steps <- 30
age <- with(climbqol, seq(min(age), max(age), length = steps) )
time_since_firstsymp <-  with(climbqol, seq(min(time_since_firstsymp), max(time_since_firstsymp), length = steps) )

newdat <- expand.grid(age = age, time_since_firstsymp = time_since_firstsymp, mfis_total_mis = 0)
newdat <- newdat |> mutate(
  age_bins = cut(age, c(0, 30, 40, 50, 60, 70, 100),
                 labels = c(
                   '[18, 30)',
                   '[30, 40)',
                   '[40, 50)',
                   '[50, 60)',
                   '[60, 70)',
                   '[70, 82]')),
  time_since_firstsymp_bins =
    cut(time_since_firstsymp,
        c(seq(0, 40, by = 10), 60),
        labels = c(paste0(seq(0, 30, by=10), '-', seq(10, 40, by=10)), '40+')),
  mfis_total = 0
)

surface_df <- data.frame(
  age = newdat$age,
  time_since_firstsymp = newdat$time_since_firstsymp,
  MFIS_preds = predict(sl_fit, newdat))

bad_indices <- outside_of_bulk_of_support_hdr(surface_df, climbqol,
                                              cols = c('age', 'time_since_firstsymp'))

surface_df <- surface_df[! bad_indices, ]

ggplot(
  data = surface_df,
  aes(
    x = age,
    y = time_since_firstsymp,
    fill = MFIS_preds,
    z = MFIS_preds)) +
  geom_tile() +
  geom_contour(color = 'black') +
  scale_fill_viridis_c(option = 'magma') +
  ggtitle("Male")



# female ------------------------------------------------------------------


climbqol_for_mfis_sl <- climbqol |> select(id, starts_with("age"),
                                           starts_with("time_since_firstsymp"),
                                           sex,
                                           mfis_total,
                                           mfis_total_mis)

climbqol_for_mfis_sl_female <- climbqol_for_mfis_sl |> filter(sex == 'F')

sl_fit <- nadir::super_learner(
  data = climbqol_for_mfis_sl_female ,
  learners = list(
    lm1 = lnr_lm,
    lm2 = lnr_lm,
    rf = lnr_rf,
    xgb = lnr_xgboost,
    gam1 = lnr_gam,
    gam2 = lnr_gam,
    lmer1 = lnr_lmer,
    lmer2 = lnr_lmer,
    lmer3 = lnr_lmer
  ),
  formulas = list(
    .default = mfis_total ~ age + time_since_firstsymp + mfis_total_mis,
    lm1 = mfis_total ~ age*time_since_firstsymp + mfis_total_mis,
    lm2 = mfis_total ~ age_bins*time_since_firstsymp_bins + mfis_total_mis,
    gam1 = mfis_total ~ s(age) + s(time_since_firstsymp) + mfis_total_mis,
    gam2 = mfis_total ~ s(age, time_since_firstsymp) + mfis_total_mis,
    lmer1 = mfis_total ~ age*time_since_firstsymp + (1 | id) + mfis_total_mis,
    lmer2 = mfis_total ~ age * time_since_firstsymp + (age | id) + mfis_total_mis,
    lmer3 = mfis_total ~ age * time_since_firstsymp + (age + time_since_firstsymp | id) + mfis_total_mis
  ),
  cluster_ids = climbqol_for_mfis_sl_female$id)

sl_fit$learner_weights


steps <- 30
age <- with(climbqol, seq(min(age), max(age), length = steps) )
time_since_firstsymp <-  with(climbqol, seq(min(time_since_firstsymp), max(time_since_firstsymp), length = steps) )

newdat <- expand.grid(age = age, time_since_firstsymp = time_since_firstsymp, mfis_total_mis = 0)
newdat <- newdat |> mutate(
  age_bins = cut(age, c(0, 30, 40, 50, 60, 70, 100),
                 labels = c(
                   '[18, 30)',
                   '[30, 40)',
                   '[40, 50)',
                   '[50, 60)',
                   '[60, 70)',
                   '[70, 82]')),
  time_since_firstsymp_bins =
    cut(time_since_firstsymp,
        c(seq(0, 40, by = 10), 60),
        labels = c(paste0(seq(0, 30, by=10), '-', seq(10, 40, by=10)), '40+')),
  mfis_total = 0
)

surface_df <- data.frame(
  age = newdat$age,
  time_since_firstsymp = newdat$time_since_firstsymp,
  MFIS_preds = predict(sl_fit, newdat))

bad_indices <- outside_of_bulk_of_support_hdr(surface_df, climbqol,
                                              cols = c('age', 'time_since_firstsymp'))

surface_df <- surface_df[! bad_indices, ]

ggplot(
  data = surface_df,
  aes(
    x = age,
    y = time_since_firstsymp,
    fill = MFIS_preds,
    z = MFIS_preds)) +
  geom_tile() +
  geom_contour(color = 'black') +
  scale_fill_viridis_c(option = 'magma') +
  ggtitle("Female")



