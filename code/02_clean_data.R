

# Handle Repeated Observations ---------------------------------------------------

# the repeated observations are due to the fact that the participants have another
# row for every medication reported.
#
# the following code pivots the data into a wider format with indicators for
# each medication they reported.
#
# observations after this are 1 row per (id, date) combination
climbqol_non_med_data <- climbqol |> group_by(ID, QUESTION_DATE) |>
  select(-medication_desc) |>
  slice_tail(n = 1) |>
  ungroup()

climbqol <- climbqol %>%
  mutate(value = 1) %>%  # mark presence
  pivot_wider(
    id_cols = c(ID, QUESTION_DATE),
    names_from = medication_desc,
    values_from = value,
    values_fill = list(0),  # fill absent categories with 0
    values_fn = list,
    names_prefix = 'med_'
  ) |>
  tidyr::unnest(cols = starts_with("med_"))

climbqol <- left_join(climbqol_non_med_data, climbqol, by = join_by(ID, QUESTION_DATE))

# clean the names for consistent syntax
climbqol <- janitor::clean_names(climbqol)

# cleanup
rm(climbqol_non_med_data)


# Centers for Epidemiological Studies - Depression (CES-D) Scale -----------------

# put onto 0, 1, 2, 3 scale:
climbqol <- mutate(climbqol, across(starts_with("ces_d_"), ~ . - 1))

# reverse items for 4, 8, 12, 16
# i believe the items are already reversed
# climbqol <- mutate(climbqol, across(paste0('ces_d_', c(4, 8, 12, 16)), ~ 3 - .))

# calculate a correlation matrix as a sanity check
climbqol |> select(starts_with("ces_d_")) |>
  as.matrix() |>
  cor(use = 'complete.obs') |>
  ggcorrplot()

# calculate CES-D total
climbqol <- climbqol |>
  rowwise() |>
  mutate(ces_d_total = sum(c_across(starts_with('ces_d_')))) |>
  ungroup()


# MFIS Score ---------------------------------------------------------------------

climbqol <-
  climbqol |> rowwise() |>
  mutate(
    mfis_physical = sum(c_across(paste0(
      'mfis_', c(4, 6, 7, 10, 13, 14, 17, 20, 21)
    ))),
    # ranges from 0-36
    mfis_cognitive = sum(c_across(paste0(
      "mfis_", c(1, 2, 3, 5, 11, 12, 15, 16, 18, 19)
    ))),
    # ranges from 0-40
    mfis_psychosocial = sum(c_across(paste0('mfis_', c(
      8, 9
    )))), # ranges from 0-8
    mfis_total = mfis_physical + mfis_cognitive + mfis_psychosocial
  ) |>
  ungroup()

# diagnostic check:
# summary(climbqol[,c('mfis_physical', 'mfis_cognitive', 'mfis_psychosocial')])
# we can see that the ranges top out at 36, 40, and 8 as they should.

cor(climbqol[,c('mfis_physical', 'mfis_cognitive', 'mfis_psychosocial')], use = 'complete.obs')



