library(here)

task_i <- as.integer(commandArgs(trailingOnly = TRUE)[1])

source(here("code/00b_dependencies_on_cluster.R"))
source(here("code/01_load_data.R"))
source(here("code/02_clean_data.R"))
source(here("code/02a_clean_age_and_timesince_first_symptom.R"))
source(here("code/02b_quality_checks.R"))
# source(here("code/03_table1.R"))
# source(here("code/05_multiple_imputation.R"))
source(here("code/06_bulk_of_support.R"))
source(here("code/07c_super_learning_on_cluster_imputations.R"))
