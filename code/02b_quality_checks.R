# Check on the nature of repeated IDs ------------------------------------------

# this was done before the medications processing code in 02_....R was done
#
#   # Hypothesis:
#   # Repeated ID + DATE should represent multiple different medications, just a
#   # feature of the data collection.
#
#   repetition_counts <- climbqol |>
#     group_by(id, question_date) |>
#     count()
#
#   # we can visually confirm that they have distinct medications
#   climbqol |>
#     select(id, question_date, medication_desc) |>
#     left_join(repetition_counts, by = c('id', 'question_date')) |>
#     filter(n >= 2)
#
#   # to formally verify, count the n of medications for each obs
#   n_unique_meds_associated_with_repeated_obs <-
#     climbqol |>
#     select(id, question_date, medication_desc) |>
#     left_join(repetition_counts, by = c('id', 'question_date')) |>
#     filter(n >= 2) |>
#     group_by(id, question_date) |>
#     summarize(n_unique_medications = length(unique(medication_desc)))
#
#
#   # these are the observations that defy our understanding so far:
#   problematic_observations <- n_unique_meds_associated_with_repeated_obs |>
#     filter(n_unique_medications == 1)
#   # it looks like patient 14138150 had repeated observations on
#   # 2005-09-20, 2006-10-04, 2007-11-28, 2008-11-19 --
#   # each date has two rows associated with them, but they ultimately were only on
#   # COPAXONE at that time.  Later, they appeared to start a 2nd medication.



# breakdown of missing items in ces_d and mfis ----------------------------

# CES-D Version:

# Vector of CES-D variable names
cesd_vars <- paste0("ces_d_", 1:20)

# Count number of missing CES-D items per row
climbqol$cesd_missing_count <- rowSums(is.na(climbqol[cesd_vars]))

# Tabulate counts
cesd_missing_counts <- table(climbqol$cesd_missing_count)

# Convert to a data frame with N and percent
cesd_missing_summary <- data.frame(
  missing_items = as.integer(names(cesd_missing_counts)),
  N = as.vector(cesd_missing_counts)
)

cesd_missing_summary$percent <- 100 * cesd_missing_summary$N / sum(cesd_missing_summary$N)

gt_cesd_missing_summary <- cesd_missing_summary |> gt::gt() |>
  gt::cols_label(
    missing_items = "N of Missing CES-D Items (out of 20)",
    N = "N of Observations",
    percent = "Percent"
  ) |>
  gt::fmt_number(
    columns = percent,
    decimals = 1
  ) |>
  gt::fmt_number(
    columns = N,
    decimals = 0,
    use_seps = TRUE
  )

# gt_cesd_missing_summary |> gtsave("outputs/cesd_missingness_summary.docx")

# MFIS Version:


# Vector of MFIS variable names
mfis_vars <- paste0("mfis_", 1:21)

# Count number of missing MFIS items per row
climbqol$mfis_missing_count <- rowSums(is.na(climbqol[mfis_vars]))

# Tabulate counts
mfis_missing_count <- table(climbqol$mfis_missing_count)

# Convert to a data frame with N and percent
mfis_missing_summary <- data.frame(
  missing_items = as.integer(names(mfis_missing_count)),
  N = as.vector(mfis_missing_count)
)

mfis_missing_summary$percent <- 100 * mfis_missing_summary$N / sum(mfis_missing_summary$N)

gt_mfis_missing_summary <- mfis_missing_summary |> gt::gt() |>
  gt::cols_label(
    missing_items = "N of Missing MFIS Items (out of 21)",
    N = "N of Observations",
    percent = "Percent"
  ) |>
  gt::fmt_number(
    columns = percent,
    decimals = 1
  ) |>
  gt::fmt_number(
    columns = N,
    decimals = 0,
    use_seps = TRUE
  )

# gt_mfis_missing_summary |> gtsave("outputs/mfis_missingness_summary.docx")


# what happened to the 7 RIS, suspected, demyelinating patients --------

# this was for a one time investigation into exceptional cases
#
# IDs_of_those_who_were_RIS_suspected_demyelinating <- climbqol |> filter(
#   discate_desc %in% c('Demyelinating Disease', 'RIS - Clinically silent MS', 'Suspected MS')) |>
#   pull(id) |>
#   unique()
#
# climbqol |> filter(id %in% IDs_of_those_who_were_RIS_suspected_demyelinating) |>
#   select(id, question_date, discate_desc) |>
#   arrange(id, question_date)


# how many people really had no disease category at baseline --------------

# climbqol |>
#   group_by(id) |>
#   arrange(question_date) |>
#   slice_head(n = 1) |>
#   ungroup() |>
#   filter(is.na(discate_desc)) |>
#   select(id, discate_desc) |>
#   View()


# visualize patient trajectories
# climbqol |>
#   ggplot(aes(
#     x = age,
#     y = time_since_firstsymp,
#     group = factor(id),
#     color = ces_d_total)) +
#   geom_density2d() +
#   geom_point(size = .5, alpha = .5) +
#   scale_color_viridis_c() +
#   facet_wrap(~discate_desc) +
#   theme_bw()
#
#
# climbqol |>
#   ggplot(aes(
#     x = age,
#     y = time_since_firstsymp,
#     group = factor(id),
#     color = mfis_total)) +
#   geom_density2d() +
#   geom_point(size = .5, alpha = .5) +
#   scale_color_viridis_c() +
#   facet_wrap(~discate_desc) +
#   theme_bw()



# difference in EDSS in first 5 years of disease symptoms
#
climbqol |>
  filter(time_since_firstsymp <= 5) |>
  select(edss, discate_recoded) |>
  group_by(discate_recoded) |>
  summarize(mean_edss = mean(edss, na.rm=TRUE),
            sd_edss = sd(edss, na.rm=TRUE))

climbqol |>
  filter(time_since_firstsymp <= 5) |>
  wilcox.test(formula = edss ~ discate_recoded, data = _, exact = FALSE)



