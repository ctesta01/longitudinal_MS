library(here)

task_i <- NA_integer_ # as.integer(commandArgs(trailingOnly = TRUE)[1])

source(here("code/00_dependencies.R"))
source(here("code/01_load_data.R"))
source(here("code/02_clean_data.R"))
source(here("code/02a_clean_age_and_timesince_first_symptom.R"))
# these commented out files were run once, or run on the cluster
source(here("code/03_table1.R"))
# source(here("code/05_multiple_imputation.R"))
source(here("code/06_bulk_of_support.R"))
# source(here("code/07b_super_learning_on_cluster_bootstrap.R"))
# source(here("code/07c_super_learning_on_cluster_imputations.R"))
source(here("code/08_process_bootstrap_results_with_island_removal.R"))
source(here("code/09_main_figs_with_slices.R"))
source(here("code/10_compare_CI_in_slices.R"))
source(here("code/11_numerical_results.R"))
