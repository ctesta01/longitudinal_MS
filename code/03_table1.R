
climbqol_prepped_for_table1 <- climbqol %>%
  mutate(
    dob = as.Date(dob),
    # make a Date for first symptom
    firstsymp_date = make_date(firstsymp_year, firstsymp_month, 15),
    age = time_length(interval(dob, question_date), "years"),
    birth_year = year(dob),
    time_since_first_symptom = time_length(interval(firstsymp_date, question_date), "years")
  )

# summarize to one record per participant
climbqol_summary_for_table1 <- climbqol_prepped_for_table1 %>%
  group_by(id, sex, race_desc, ethnicity_desc, birth_year) %>%
  summarize(
    age = min(age, na.rm = TRUE),
    time_since_first_symptom = mean(time_since_first_symptom, na.rm = TRUE),
    n_measurements = n(),
    followup_years = time_length(interval(min(question_date), max(question_date)), "years"),
    .groups = "drop"
  )

# climbqol_summary_for_table1 <- climbqol_summary_for_table1 %>%
#   mutate(race_ethnicity = if_else(!is.na(ethnicity_desc),
#                                   paste(race_desc, ethnicity_desc, sep = ", "),
#                                   race_desc))

tbl1 <- climbqol_summary_for_table1 %>%
  select(
    age,
    birth_year,
    sex,
    race_desc,
    ethnicity_desc,
    time_since_first_symptom,
    n_measurements,
    followup_years
  ) %>%
  tbl_summary(
    statistic = list(all_continuous() ~ "{mean} ({sd})",
                     all_categorical() ~ "{n} ({p}%)"),
    digits = list(
      all_continuous() ~ 1,
      birth_year ~ 0),
    label = list(
      age ~ "Age at first visit (years)",
      birth_year ~ "Year of birth",
      sex ~ "Sex",
      race_desc ~ "Racialized Group",
      ethnicity_desc ~ "Ethnicity Group",
      time_since_first_symptom ~ "Time since first symptom (years)",
      n_measurements ~ "Number of measurements",
      followup_years ~ "Length of follow-up (years)"
    ),
    missing = "no"
  ) %>%
  modify_header(label ~ "**Characteristic**") %>%
  modify_spanning_header(all_stat_cols() ~ "**Overall**") %>%
  bold_labels()

tbl1


climbqol |>
  group_by(id, question_date) |>
  summarize(
    has_mfis_total = any(! is.na(mfis_total)),
    has_cesd_total = any(! is.na(ces_d_total))) |>
  group_by(id) |>
  summarize(
    mfis_obs_n = sum(has_mfis_total),
    cesd_obs_n = sum(has_cesd_total),
    has_mfis_total = any(has_mfis_total),
    has_cesd_total = any(has_cesd_total),
  ) ->
  cesd_and_mfis_summary_table

cesd_and_mfis_summary_table |>
  select(-id) |>
  summary()

