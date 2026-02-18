climbqol_prepped_for_table1 <- climbqol %>%
  mutate(
    dob = as.Date(dob),
    # make a Date for first symptom
    firstsymp_date = make_date(firstsymp_year, ifelse(is.na(firstsymp_month), 6, firstsymp_month), 15),
    age = time_length(interval(dob, question_date), "years"),
    birth_year = year(dob),
    time_since_first_symptom = time_length(interval(firstsymp_date, question_date), "years"),
    discate_recoded = discate_recoded,
    edss_at_baseline = edss_at_baseline
  )

.first_or_first_not_na <- function(x) {
  if (all(is.na(x))) return(NA)
  ifelse(!is.na(x[1]), x[1], x[which(!is.na(x))[1]])
}

# summarize to one record per participant
climbqol_summary_for_table1 <- climbqol_prepped_for_table1 %>%
  group_by(id) |> # , sex, race_desc, ethnicity_desc, birth_year, discate_desc) %>%
  summarize(
    age = min(age, na.rm = TRUE),
    time_since_first_symptom = min(time_since_first_symptom, na.rm = TRUE),
    n_measurements = n(),
    followup_years = time_length(interval(min(question_date), max(question_date)), "years"),
    discate_recoded = .first_or_first_not_na(discate_recoded),
    edss_at_baseline = .first_or_first_not_na(edss_at_baseline),
    .groups = "drop",
    race_desc = .first_or_first_not_na(race_desc),
    ethnicity_desc = .first_or_first_not_na(ethnicity_desc),
    birth_year = .first_or_first_not_na(birth_year),
    sex = .first_or_first_not_na(sex)
  )

tbl1 <- climbqol_summary_for_table1 %>%
  mutate(
    race_desc = case_when(
      race_desc == 'White' ~ 'White',
      race_desc != 'Unknown or not reported' ~ 'People of Color',
      TRUE ~ 'Unknown'
    ),
    ethnicity_desc = case_when(
      ethnicity_desc == 'Not hispanic or latino' ~ 'Non-Hispanic',
      ethnicity_desc == 'Hispanic or latino' ~ 'Hispanic',
      TRUE ~ 'Unknown or not reported'
    )
  ) %>%
  mutate(
    race_ethnicity = case_when(
      race_desc == 'White' & ethnicity_desc == 'Non-Hispanic' ~ 'Non-Hispanic White',
      race_desc == 'People of Color' | ethnicity_desc == 'Hispanic' ~ 'People of Color',
      race_desc == 'Unknown or not reported' & ethnicity_desc == 'Unknown or not reported' ~ 'Unknown or Not Reported'
    )) %>%
  select(
    age,
    birth_year,
    sex,
    race_ethnicity,
    time_since_first_symptom,
    n_measurements,
    followup_years,
    discate_recoded,
    edss_at_baseline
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
      race_ethnicity ~ "Racial/Ethnic Group",
      time_since_first_symptom ~ "Time since first symptom (years)",
      n_measurements ~ "Number of measurements",
      followup_years ~ "Length of follow-up (years)",
      discate_recoded ~ "Disease Status at First Visit",
      edss_at_baseline ~ "EDSS at First Visit"
    ),
    missing = "ifany"
  ) %>%
  modify_header(label ~ "**Characteristic**") %>%
  modify_spanning_header(all_stat_cols() ~ "**Overall**") %>%
  bold_labels()

tbl1

gt::gtsave(as_gt(tbl1), "outputs/table1.docx")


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

