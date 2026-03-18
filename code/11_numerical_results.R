# Defunct Version:
#
# numerical / tabular results ---------------------------------------------
#
#
# # one set of results we want to provide is for a selection of four "typical" patients
# # (Age 20, Disease Duration: 2 yrs)
# # (Age 40, Disease Duration: 2 yrs)
# # (Age 40, Disease Duration: 15 yrs)
# # (Age 60, Disease Duration: 15 yrs)
#
# mfis_example_grid_results <- data.frame(
#   id = rep(0, 4),
#   age = c(20, 40, 40, 60),
#   time_since_firstsymp = c(2, 2, 15, 15),
#   mfis_total = rep(NA, 4)) # id and mfis_total are empty columns so super_learner doesn't throw an error
#
# mfis_overall <- readRDS(here("intermediate_outputs/sl_fits/mfis_overall_sl.rds"))
# mfis_male <- readRDS(here("intermediate_outputs/sl_fits/mfis_male_sl.rds"))
# mfis_female <- readRDS(here("intermediate_outputs/sl_fits/mfis_female_sl.rds"))
# mfis_prim_sec <- readRDS(here("intermediate_outputs/sl_fits/mfis_prim_sec_sl.rds"))
# mfis_rrms <- readRDS(here("intermediate_outputs/sl_fits/mfis_rrms_sl.rds"))
#
# mfis_example_grid_results$mfis_overall_predicted <- mfis_overall$fit$predict(mfis_example_grid_results)
# mfis_example_grid_results$mfis_male_predicted <- mfis_male$fit$predict(mfis_example_grid_results)
# mfis_example_grid_results$mfis_female_predicted <- mfis_female$fit$predict(mfis_example_grid_results)
# mfis_example_grid_results$mfis_prim_sec_predicted <- mfis_prim_sec$fit$predict(mfis_example_grid_results)
# mfis_example_grid_results$mfis_rrms_predicted <- mfis_rrms$fit$predict(mfis_example_grid_results)
# mfis_example_grid_results <- dplyr::select(mfis_example_grid_results, -mfis_total, -id) # remove id, mfis_total NA column
#
# mfis_example_grid_results
#
# gt_mfis_example_grid_results <- gt(mfis_example_grid_results) |>
#   fmt_number(decimals = 1)
#
# gtsave(gt_mfis_example_grid_results, "outputs/mfis_example_grid_results.docx")
#
# cesd_example_grid_results <- data.frame(
#   id = rep(0, 4),
#   age = c(20, 40, 40, 60),
#   time_since_firstsymp = c(2, 2, 15, 15),
#   ces_d_total = rep(NA, 4)) # id and cesd_total are empty columns so super_learner doesn't throw an error
#
# cesd_overall <- readRDS(here("intermediate_outputs/sl_fits/cesd_overall_sl.rds"))
# cesd_male <- readRDS(here("intermediate_outputs/sl_fits/cesd_male_sl.rds"))
# cesd_female <- readRDS(here("intermediate_outputs/sl_fits/cesd_female_sl.rds"))
# cesd_prim_sec <- readRDS(here("intermediate_outputs/sl_fits/cesd_prim_sec_sl.rds"))
# cesd_rrms <- readRDS(here("intermediate_outputs/sl_fits/cesd_rrms_sl.rds"))
#
#
# cesd_example_grid_results$cesd_overall_predicted <- cesd_overall$fit$predict(cesd_example_grid_results)
# cesd_example_grid_results$cesd_male_predicted <- cesd_male$fit$predict(cesd_example_grid_results)
# cesd_example_grid_results$cesd_female_predicted <- cesd_female$fit$predict(cesd_example_grid_results)
# cesd_example_grid_results$cesd_prim_sec_predicted <- cesd_prim_sec$fit$predict(cesd_example_grid_results)
# cesd_example_grid_results$cesd_rrms_predicted <- cesd_rrms$fit$predict(cesd_example_grid_results)
# cesd_example_grid_results <- dplyr::select(cesd_example_grid_results, -ces_d_total, -id) # remove id, cesd_total NA column
#
# cesd_example_grid_results
#
# gt_cesd_example_grid_results <- gt::gt(cesd_example_grid_results) |>
#   gt::fmt_number(decimals = 1)
#
# gtsave(gt_cesd_example_grid_results, "outputs/cesd_example_grid_results.docx")
#
#
# # worst off CES-D
#
# which(cesd_overall$plot@data$ces_d_total_pred == max(cesd_overall$plot@data$ces_d_total_pred))
# #> 1
# head(cesd_overall$plot@data)
#
# # worst off CES-D male
#
# # retry with cesd_avg_plot
# worst_off_CESD_male <- which(cesd_avg_plots$B@data$avg == max(cesd_avg_plots$B@data$avg))
# cesd_avg_plots$B@data[worst_off_CESD_male,]
#
# cesd_avg_plots$B
#
#
#
# worst_off_CESD_male <- which(cesd_male$plot@data$ces_d_total_pred == max(cesd_male$plot@data$ces_d_total_pred))
# cesd_male$plot@data[worst_off_CESD_male,]
# #> 1
#
# # worst off CES-D female
# worst_off_CESD_female <- which(cesd_female$plot@data$ces_d_total_pred == max(cesd_female$plot@data$ces_d_total_pred))
# cesd_female$plot@data[worst_off_CESD_female, ]
#
# # worst off CES-D progressive
# worst_off_CESD_prim_sec <- which(cesd_prim_sec$plot@data$ces_d_total_pred == max(cesd_prim_sec$plot@data$ces_d_total_pred))
# cesd_prim_sec$plot@data[worst_off_CESD_prim_sec, ]
# # age 27.7, years since first symptom 12.5
#
# # worst off CES-D RR
# worst_off_CESD_RR <- which(cesd_rrms$plot@data$ces_d_total_pred == max(cesd_rrms$plot@data$ces_d_total_pred))
# cesd_prim_sec$plot@data[worst_off_CESD_RR, ]
# # age 21.1, time since first symptom 0.06
#
#
# # worst off MFIS
# worst_off_MFIS_overall <- which(mfis_overall$plot@data$mfis_total_pred == max(mfis_overall$plot@data$mfis_total_pred))
# mfis_overall$plot@data[worst_off_MFIS_overall,]
# # age: 65.47157, time since first symptom 6.17274, MFIS: 30.59199
#
# # worst off MFIS - male
# worst_off_mfis_male <- which(mfis_male$plot@data$mfis_total_pred == max(mfis_male$plot@data$mfis_total_pred))
# mfis_male$plot@data[worst_off_mfis_male,]
# # age 65.2, time since first symptom 30.3, MFIS: 32.1
#
# # worst off MFIS - female
# worst_off_mfis_female <- which(mfis_female$plot@data$mfis_total_pred == max(mfis_female$plot@data$mfis_total_pred))
# mfis_female$plot@data[worst_off_mfis_female,]
# # age 63, time since first symptom 5.4, MFIS: 31.2
#
#
# # worst off MFIS - progressive
# worst_off_mfis_prim_sec <- which(mfis_prim_sec$plot@data$mfis_total_pred == max(mfis_prim_sec$plot@data$mfis_total_pred))
# mfis_prim_sec$plot@data[worst_off_mfis_prim_sec,]
# #> age 25.5, time since: 10.7, MFIS: 46.6
#
# # worst off MFIS - RR
# worst_off_mfis_rrms <- which(mfis_rrms$plot@data$mfis_total_pred == max(mfis_rrms$plot@data$mfis_total_pred))
# mfis_rrms$plot@data[worst_off_mfis_rrms,]
# #> age: 58.6, time since: 1.8, MFIS: 28
#

# revised

## Helpers ---------------------------------------------------------------

# Safely pull the @data slot from an S4 object
.get_s4_data <- function(x) {
  x@data
}

# Return the row(s) corresponding to the maximum of `value_col`
# (ties are kept; NA are ignored)
worst_off_rows <- function(obj, value_col = "avg") {
  df <- .get_s4_data(obj)
  if (!value_col %in% names(df)) {
    stop(sprintf("Column '%s' not found in @data. Available: %s",
                 value_col, paste(names(df), collapse = ", ")))
  }
  i <- which(df[[value_col]] == max(df[[value_col]], na.rm = TRUE))
  df[i, , drop = FALSE]
}

## CES-D (using cesd_avg_plots$A..E; max over @data$avg) -----------------

worst_off_CESD_overall     <- worst_off_rows(cesd_avg_plots$A, value_col = "avg")
worst_off_CESD_male        <- worst_off_rows(cesd_avg_plots$B, value_col = "avg")
worst_off_CESD_female      <- worst_off_rows(cesd_avg_plots$C, value_col = "avg")
worst_off_CESD_progressive <- worst_off_rows(cesd_avg_plots$D, value_col = "avg")
worst_off_CESD_relapsing   <- worst_off_rows(cesd_avg_plots$E, value_col = "avg")

# Inspect if you want
worst_off_CESD_overall
worst_off_CESD_male
worst_off_CESD_female
worst_off_CESD_progressive
worst_off_CESD_relapsing

## MFIS (using mfis_avg_plots$A..E; max over @data$avg) ------------------

worst_off_MFIS_overall     <- worst_off_rows(mfis_avg_plots$A, value_col = "avg")
worst_off_MFIS_male        <- worst_off_rows(mfis_avg_plots$B, value_col = "avg")
worst_off_MFIS_female      <- worst_off_rows(mfis_avg_plots$C, value_col = "avg")
worst_off_MFIS_progressive <- worst_off_rows(mfis_avg_plots$D, value_col = "avg")
worst_off_MFIS_relapsing   <- worst_off_rows(mfis_avg_plots$E, value_col = "avg")

worst_off_MFIS_overall
worst_off_MFIS_male
worst_off_MFIS_female
worst_off_MFIS_progressive
worst_off_MFIS_relapsing


# begin new vers ----------------------------------------------------------

# numerical / tabular results ---------------------------------------------
# Goal:
#  (1) For a 4-point “typical patient” grid, compute mean predictions across
#      all available imputation .rds files (by group: overall/male/female/prim_sec/rrms).
#  (2) For each group, find the (age, time_since_firstsymp) location where the
#      *average* predicted MFIS / CES-D is maximal across imputations.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
  library(here)
  library(gt)
})

# --- helpers -------------------------------------------------------------

# Read all .rds in a directory that match a regex, bind rows, and tag file id
read_imputation_stack <- function(dir, pattern) {
  files <- list.files(here(dir), pattern = pattern, full.names = TRUE)
  if (length(files) == 0) stop("No files matched pattern: ", pattern)

  purrr::map_dfr(files, \(f) {
    dat <- readRDS(f)
    dat$file <- basename(f)
    dat
  })
}

# From a stacked long df, compute mean pred per (age, time_since_firstsymp)
# plus a row-wise ranking for maxima.
summarize_mean_surface <- function(df_long, pred_col) {
  df_long %>%
    group_by(age, time_since_firstsymp) %>%
    summarize(
      mean_pred = mean(.data[[pred_col]], na.rm = TRUE),
      .groups = "drop"
    )
}

# Given an averaged surface, compute grid values + max location/value.
extract_grid_and_max <- function(df_mean_surface, grid_df) {
  grid_out <- df_mean_surface %>%
    inner_join(grid_df, by = c("age", "time_since_firstsymp")) %>%
    arrange(age, time_since_firstsymp)

  grid_out <- grid_out[! outside_of_bulk_of_support_hdr(grid_out, climbqol),]

  max_row <- df_mean_surface %>%
    slice_max(order_by = mean_pred, n = 1, with_ties = FALSE)

  list(grid = grid_out, max = max_row)
}

# Wrapper: do everything for one outcome (mfis or cesd) and one group.
# pattern should identify the group's files inside imputations/.
compute_group_results <- function(imputation_dir, pattern, pred_col, grid_df) {
  df_long <- read_imputation_stack(imputation_dir, pattern = pattern)

  # sanity: require needed columns
  needed <- c("age", "time_since_firstsymp", pred_col)
  missing <- setdiff(needed, names(df_long))
  if (length(missing) > 0) {
    stop("Missing columns in imputation data: ", paste(missing, collapse = ", "))
  }

  df_mean <- summarize_mean_surface(df_long, pred_col = pred_col)

  extract_grid_and_max(df_mean, grid_df)
}

# --- “typical patients” grid --------------------------------------------

example_grid <- tibble::tibble(
  age = c(20, 40, 40, 60),
  time_since_firstsymp = c(2, 2, 15, 15)
)

# --- patterns for groups -------------------------------------------------
# Adjust these patterns if your filenames differ.
# They intentionally match "..._overall_sl.rds" etc in the imputations folder.
group_patterns <- list(
  overall  = "-(mfis|cesd)_overall_sl\\.rds$",
  male     = "-(mfis|cesd)_male_sl\\.rds$",
  female   = "-(mfis|cesd)_female_sl\\.rds$",
  prim_sec = "-(mfis|cesd)_prim_sec_sl\\.rds$",
  rrms     = "-(mfis|cesd)_rrms_sl\\.rds$"
)

# If your filenames are exactly like "-mfis_overall_sl.rds" and "-cesd_overall_sl.rds",
# we’ll specialize patterns per outcome below.

imputation_dir <- "intermediate_outputs/sl_fits/imputations/"

# --- MFIS ----------------------------------------------------------------

mfis_results <- list(
  overall  = compute_group_results(imputation_dir, "-mfis_overall_sl\\.rds$",  "mfis_total_pred", example_grid),
  male     = compute_group_results(imputation_dir, "-mfis_male_sl\\.rds$",     "mfis_total_pred", example_grid),
  female   = compute_group_results(imputation_dir, "-mfis_female_sl\\.rds$",   "mfis_total_pred", example_grid),
  prim_sec = compute_group_results(imputation_dir, "-mfis_prim_sec_sl\\.rds$", "mfis_total_pred", example_grid),
  rrms     = compute_group_results(imputation_dir, "-mfis_rrms_sl\\.rds$",     "mfis_total_pred", example_grid)
)

# Grid table: average MFIS at the 4 points, one column per group
mfis_grid_table <- reduce(
  names(mfis_results),
  \(acc, g) {
    tmp <- mfis_results[[g]]$grid %>%
      transmute(age, time_since_firstsymp, !!paste0("mfis_", g, "_avg") := mean_pred)
    if (is.null(acc)) tmp else left_join(acc, tmp, by = c("age", "time_since_firstsymp"))
  },
  .init = NULL
)

mfis_grid_table

gt_mfis_grid <- gt(mfis_grid_table) %>%
  fmt_number(decimals = 1)

gtsave(gt_mfis_grid, "outputs/mfis_example_grid_results.docx")

# Max table: where is MFIS highest on average (per group)?
mfis_max_table <- tibble::tibble(
  group = names(mfis_results),
  age = purrr::map_dbl(mfis_results, \(x) x$max$age),
  time_since_firstsymp = purrr::map_dbl(mfis_results, \(x) x$max$time_since_firstsymp),
  mfis_max_avg = purrr::map_dbl(mfis_results, \(x) x$max$mean_pred)
)

mfis_max_table

gt_mfis_max <- gt(mfis_max_table) %>%
  fmt_number(columns = c(age, time_since_firstsymp, mfis_max_avg), decimals = 1)

gtsave(gt_mfis_max, "outputs/mfis_worst_off_avg_over_imputations.docx")

# --- CES-D ---------------------------------------------------------------

cesd_results <- list(
  overall  = compute_group_results(imputation_dir, "-cesd_overall_sl\\.rds$",  "ces_d_total_pred", example_grid),
  male     = compute_group_results(imputation_dir, "-cesd_male_sl\\.rds$",     "ces_d_total_pred", example_grid),
  female   = compute_group_results(imputation_dir, "-cesd_female_sl\\.rds$",   "ces_d_total_pred", example_grid),
  prim_sec = compute_group_results(imputation_dir, "-cesd_prim_sec_sl\\.rds$", "ces_d_total_pred", example_grid),
  rrms     = compute_group_results(imputation_dir, "-cesd_rrms_sl\\.rds$",     "ces_d_total_pred", example_grid)
)

# Grid table: average CES-D at the 4 points, one column per group
cesd_grid_table <- reduce(
  names(cesd_results),
  \(acc, g) {
    tmp <- cesd_results[[g]]$grid %>%
      transmute(age, time_since_firstsymp, !!paste0("cesd_", g, "_avg") := mean_pred)
    if (is.null(acc)) tmp else left_join(acc, tmp, by = c("age", "time_since_firstsymp"))
  },
  .init = NULL
)

cesd_grid_table

gt_cesd_grid <- gt(cesd_grid_table) %>%
  fmt_number(decimals = 1)

gtsave(gt_cesd_grid, "outputs/cesd_example_grid_results.docx")

# Max table: where is CES-D highest on average (per group)?
cesd_max_table <- tibble::tibble(
  group = names(cesd_results),
  age = purrr::map_dbl(cesd_results, \(x) x$max$age),
  time_since_firstsymp = purrr::map_dbl(cesd_results, \(x) x$max$time_since_firstsymp),
  cesd_max_avg = purrr::map_dbl(cesd_results, \(x) x$max$mean_pred)
)

cesd_max_table

gt_cesd_max <- gt(cesd_max_table) %>%
  fmt_number(columns = c(age, time_since_firstsymp, cesd_max_avg), decimals = 1)

gtsave(gt_cesd_max, "outputs/cesd_worst_off_avg_over_imputations.docx")

