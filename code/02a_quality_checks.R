# Check on the nature of repeated IDs

# Hypothesis:
# Repeated ID + DATE should represent multiple different medications, just a
# feature of the data collection.

repetition_counts <- climbqol |>
  group_by(ID, QUESTION_DATE) |>
  count()

# we can visually confirm that they have distinct medications
climbqol |>
  select(ID, QUESTION_DATE, medication_desc) |>
  left_join(repetition_counts, by = c('ID', 'QUESTION_DATE')) |>
  filter(n >= 2) |>
  View()

# to formally verify, count the n of medications for each obs
n_unique_meds_associated_with_repeated_obs <-
  climbqol |>
  select(ID, QUESTION_DATE, medication_desc) |>
  left_join(repetition_counts, by = c('ID', 'QUESTION_DATE')) |>
  filter(n >= 2) |>
  group_by(ID, QUESTION_DATE) |>
  summarize(n_unique_medications = length(unique(medication_desc)))


# these are the observations that defy our understanding so far:
problematic_observations <- n_unique_meds_associated_with_repeated_obs |>
  filter(n_unique_medications == 1) |>
  View()
# it looks like patient 14138150 had repeated observations on
# 2005-09-20, 2006-10-04, 2007-11-28, 2008-11-19 --
# each date has two rows associated with them, but they ultimately were only on
# COPAXONE at that time.  Later, they appeared to start a 2nd medication.
