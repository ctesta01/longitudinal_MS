
climbqol_prepped_for_table1 <- climbqol %>%
  mutate(
    # Date for first symptom
    discate_recoded = discate_recoded,
    edss_at_baseline = edss_at_baseline
  )

.first_or_first_not_na <- function(x) {
  if (all(is.na(x))) return(NA)
  ifelse(!is.na(x[1]), x[1], x[which(!is.na(x))[1]])
}

# one record per participant + trajectory classification
climbqol_summary_for_table1 <- climbqol %>%
  arrange(id, question_date) %>%
  group_by(id) %>%
  summarize(
    age = min(age, na.rm = TRUE),
    time_since_firstsymp = min(time_since_firstsymp, na.rm = TRUE),
    n_measurements = n(),
    followup_years = time_length(interval(min(question_date), max(question_date)), "years"),
    discate_recoded = .first_or_first_not_na(discate_recoded),
    edss_at_baseline = .first_or_first_not_na(edss_at_baseline),
    mfis_at_baseline = .first_or_first_not_na(mfis_total),
    cesd_at_baseline = .first_or_first_not_na(ces_d_total),
    race_desc = .first_or_first_not_na(race_desc),
    ethnicity_desc = .first_or_first_not_na(ethnicity_desc),
    sex = .first_or_first_not_na(sex),

    # disease course indicators across all observed visits
    ever_relapsing = any(discate_desc %in% c("Relapsing-Remitting MS", "Clinically Isolated Syndrome"), na.rm = TRUE),
    ever_progressive = any(discate_desc %in% c("Primary Progressive MS", "Secondary Progressive MS", "Progressive Relapsing MS"), na.rm = TRUE),

    # for defining "went from Relapsing -> Progressive"
    first_discate = discate_recoded,
    last_discate = .first_or_first_not_na(discate_recoded[rev(seq_along(discate_recoded))]),

    .groups = "drop"
  ) %>%
  mutate(
    disease_group = case_when(
      # 1) Relapsing MS at first visit, never Progressive MS
      first_discate == "Relapsing MS" & !ever_progressive ~ "Relapsing MS (no progression)",

      # 2) Relapsing MS at first visit, later observed Progressive MS
      first_discate == "Relapsing MS" & ever_progressive ~ "Relapsing → Progressive",

      # 3) Progressive MS at first visit, never observed Relapsing MS
      first_discate == "Progressive MS" & !ever_relapsing ~ "Progressive MS (no progression)",

      # 4) This group only has one person in it:
      first_discate == 'Progressive MS' & ever_relapsing ~ "Progressive → Relapsing",

      TRUE ~ NA_character_
    ),
    disease_group = factor(
      disease_group,
      levels = c(
        "Relapsing MS (no progression)",
        "Relapsing → Progressive",
        "Progressive MS (no progression)",
        "Progressive → Relapsing"
      )
    )
  )

# comparison table with 3 columns
tbl1_by_course <- climbqol_summary_for_table1 %>%
  filter(!is.na(disease_group)) %>%
  filter(disease_group %in% c("Relapsing MS (no progression)",
                              "Relapsing → Progressive",
                              "Progressive MS (no progression)")) |>
  mutate(disease_group = forcats::fct_drop(disease_group, "Progressive → Relapsing")) |>
  mutate(
    race_desc = case_when(
      race_desc == "White" ~ "White",
      race_desc != "Unknown or not reported" ~ "People of Color",
      TRUE ~ "Unknown"
    ),
    ethnicity_desc = case_when(
      ethnicity_desc == "Not hispanic or latino" ~ "Non-Hispanic",
      ethnicity_desc == "Hispanic or latino" ~ "Hispanic",
      TRUE ~ "Unknown or not reported"
    ),
    race_ethnicity = case_when(
      race_desc == "White" & ethnicity_desc == "Non-Hispanic" ~ "Non-Hispanic White",
      race_desc == "People of Color" | ethnicity_desc == "Hispanic" ~ "People of Color",
      race_desc == "Unknown or not reported" & ethnicity_desc == "Unknown or not reported" ~ "Unknown or Not Reported",
      TRUE ~ "Unknown or Not Reported"
    )
  ) %>%
  select(
    disease_group,
    age,
    sex,
    race_ethnicity,
    time_since_firstsymp,
    n_measurements,
    followup_years,
    edss_at_baseline,
    mfis_at_baseline,
    cesd_at_baseline
  ) %>%
  tbl_summary(
    by = disease_group,
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    digits = list(
      all_continuous() ~ 1
    ),
    label = list(
      age ~ "Age at first visit (years)",
      sex ~ "Sex",
      race_ethnicity ~ "Racial/Ethnic Group",
      time_since_firstsymp ~ "Time since first symptom (years)",
      n_measurements ~ "Number of measurements",
      followup_years ~ "Length of follow-up (years)",
      edss_at_baseline ~ "EDSS at First Visit",
      mfis_at_baseline ~ "MFIS at First Visit",
      cesd_at_baseline ~ "CES-D at First Visit"

    ),
    missing = "ifany"
  ) %>%
  modify_header(label ~ "**Characteristic**") %>%
  bold_labels()

tbl1_by_course

gt::gtsave(as_gt(tbl1_by_course), "outputs/table1_by_disease_course.docx")



# difference in surfaces for transitioning --------------------------------

climbqol_imputed <- readRDS("intermediate_outputs/mi_mfis_cesd_completed_list_2lpmm.Rds")

climbqol_imputed <- climbqol_imputed[[1]]
climbqol_imputed$discate_recoded <- climbqol$discate_recoded

climbqol_imputed <- climbqol_imputed |>
  arrange(id, question_date) %>%
  group_by(id) %>%
  mutate(

    # disease course indicators across all observed visits
    ever_relapsing = any(discate_desc %in% c("Relapsing-Remitting MS", "Clinically Isolated Syndrome"), na.rm = TRUE),
    ever_progressive = any(discate_desc %in% c("Primary Progressive MS", "Secondary Progressive MS", "Progressive Relapsing MS"), na.rm = TRUE),

    # for defining "went from Relapsing -> Progressive"
    first_discate = discate_recoded,
    last_discate = .first_or_first_not_na(discate_recoded[rev(seq_along(discate_recoded))])

  ) %>%
  ungroup() |>
  mutate(
    disease_group = case_when(
      # 1) Relapsing MS at first visit, never Progressive MS
      first_discate == "Relapsing MS" & !ever_progressive ~ "Relapsing MS (no progression)",

      # 2) Relapsing MS at first visit, later observed Progressive MS
      first_discate == "Relapsing MS" & ever_progressive ~ "Relapsing → Progressive",

      # 3) Progressive MS at first visit, never observed Relapsing MS
      first_discate == "Progressive MS" & !ever_relapsing ~ "Progressive MS (no progression)",

      # 4) This group only has one person in it:
      first_discate == 'Progressive MS' & ever_relapsing ~ "Progressive → Relapsing",

      TRUE ~ NA_character_
    ),
    disease_group = factor(
      disease_group,
      levels = c(
        "Relapsing MS (no progression)",
        "Relapsing → Progressive",
        "Progressive MS (no progression)",
        "Progressive → Relapsing"
      )
    )
  )

# climbqol_imputed$edss <- climbqol$edss
# climbqol_imputed$edss_at_baseline <- climbqol$edss_at_baseline
climbqol_imputed$mfis_missing_count <- climbqol$mfis_missing_count
climbqol_imputed$cesd_missing_count <- climbqol$cesd_missing_count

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

climbqol_stayed_relapsing <- climbqol_missing_lt5 |> filter(
  disease_group == "Relapsing MS (no progression)")

climbqol_progressed <- climbqol_missing_lt5 |> filter(
  disease_group == "Relapsing → Progressive")


# common grid & support indicator
grid_base <- make_age_time_grid(climbqol)  # using original ranges

climbqol_stayed_relapsing <-  climbqol_stayed_relapsing |>
  select(
    id,
    starts_with("age"),
    starts_with("time_since_firstsymp"),
    mfis_total,
    ces_d_total,
    sex,
    discate_recoded
  )

climbqol_progressed <- climbqol_progressed |>
  select(
    id,
    starts_with("age"),
    starts_with("time_since_firstsymp"),
    mfis_total,
    ces_d_total,
    sex,
    discate_recoded
  )

# stayed relapsing
mfis_stayed_relapsing <- fit_surface_group(
  data         = climbqol_stayed_relapsing,
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Relapsing MS (no progression)"
)
mfis_stayed_relapsing$plot

# progressed
mfis_progressed <- fit_surface_group(
  data         = climbqol_progressed,
  outcome_total = "mfis_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "MFIS - Relapsing → Progressive"
)
mfis_progressed$plot

# stayed relapsing
cesd_stayed_relapsing <- fit_surface_group(
  data         = climbqol_stayed_relapsing,
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Relapsing MS (no progression)"
)
cesd_stayed_relapsing$plot

# progressed
cesd_progressed <- fit_surface_group(
  data         = climbqol_progressed,
  outcome_total = "ces_d_total",
  grid_base     = grid_base,
  bad_indices   = bad_indices,
  group_label   = "CES-D - Relapsing → Progressive"
)
cesd_progressed$plot

