## 05_multiple_imputation.R
##
## Multiple imputation for MFIS and CES-D items using mice + miceadds
## - Two-level PMM (2l.pmm) with id as cluster
## - Passive imputation for sum scales (MFIS, CES-D)
## - 40 completed datasets stored in `completed_datasets`

library(dplyr)
library(mice)
library(miceadds)

## ------------------------------------------------------------------
## 0. Define item and scale variables
## ------------------------------------------------------------------

mfis_items  <- paste0("mfis_", 1:21)
cesd_items  <- paste0("ces_d_", 1:20)

stopifnot(all(mfis_items %in% names(climbqol)))
stopifnot(all(cesd_items %in% names(climbqol)))

## Ensure totals & MFIS subscales exist; if not, create NA columns
if (!"ces_d_total" %in% names(climbqol)) {
  climbqol$ces_d_total <- NA_real_
}

mfis_subscales <- c("mfis_physical", "mfis_cognitive", "mfis_psychosocial")

for (v in c(mfis_subscales, "mfis_total")) {
  if (!v %in% names(climbqol)) {
    climbqol[[v]] <- NA_real_
  }
}

## ------------------------------------------------------------------
## 1. Build data_for_mice (your selection template)
## ------------------------------------------------------------------

data_for_mice <- climbqol %>%
  dplyr::select(
    id, id_origin, question_date,
    starts_with("qol"),
    starts_with("msss"),
    all_of(cesd_items),  ces_d_total,
    all_of(mfis_items),  all_of(mfis_subscales), mfis_total,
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

if (any(is.na(data_for_mice$id))) {
  stop("id has missing values; please resolve before multiple imputation.")
}

## ------------------------------------------------------------------
## 2. Initialize mice to get templates for methods & predictor matrix
## ------------------------------------------------------------------

ini  <- mice(data_for_mice, m = 1, maxit = 0, print = FALSE)
meth <- ini$method
pred <- ini$pred   # or ini$predictorMatrix, both are aliases

## ------------------------------------------------------------------
## 3. Specify methods
## ------------------------------------------------------------------
## Strategy:
## - Only MFIS & CES-D items are actively imputed with 2l.pmm.
## - Sum scales are updated deterministically using passive formulas.
## - All other variables: no imputation (method = "").

meth[] <- ""  # default: do not impute

## Active item-level two-level PMM
meth[cesd_items] <- "2l.pmm"
meth[mfis_items] <- "2l.pmm"

## Passive imputation formulas for sum scales

## CES-D total: sum of 20 items
meth["ces_d_total"] <- paste0(
  "~ I(",
  paste(cesd_items, collapse = " + "),
  ")"
)

## MFIS subscales
meth["mfis_physical"] <- paste0(
  "~ I(",
  paste(paste0("mfis_", c(4, 6, 7, 10, 13, 14, 17, 20, 21)), collapse = " + "),
  ")"
)

meth["mfis_cognitive"] <- paste0(
  "~ I(",
  paste(paste0("mfis_", c(1, 2, 3, 5, 11, 12, 15, 16, 18, 19)), collapse = " + "),
  ")"
)

meth["mfis_psychosocial"] <- "~ I(mfis_8 + mfis_9)"

## MFIS total = sum of subscales
meth["mfis_total"] <- "~ I(mfis_physical + mfis_cognitive + mfis_psychosocial)"

## ------------------------------------------------------------------
## 4. Predictor matrix: multilevel + rich / mutual prediction
## ------------------------------------------------------------------
## Here:
##  - For each MFIS/CES-D item, we allow ALL other variables as predictors
##    (including other scales, demographics, meds, etc.), except itself.
##  - We mark `id` as the cluster id with value -2 in the predictor matrix.
##    This follows the JSS example for 2L.norm, but now using 2l.pmm. :contentReference[oaicite:1]{index=1}

pred[,] <- 0

all_vars  <- colnames(data_for_mice)
item_vars <- c(cesd_items, mfis_items)
predictor_vars <- c(item_vars, 'sex', 'race_desc', 'ethnicity_desc', 'age', 'time_since_firstsymp')

for (v in item_vars) {
  pred[v, item_vars] <- 1              # allow all variables as predictors
  pred[v, v] <- 0             # except itself
  pred[v, "id"] <- -2         # id is the class (cluster) variable
}

## If you want to exclude some obvious non-predictors like question_date, you could do:
## pred[item_vars, "question_date"] <- 0

## We don't set random slopes (no '2' values) here, just random intercepts via -2.

## ------------------------------------------------------------------
## 5. Run multiple imputation: m = 40, with 2l.pmm
## ------------------------------------------------------------------

set.seed(20251121)

imp <- mice(
  data  = data_for_mice,
  m     = 40,
  method = meth,
  pred   = pred,     # predictor matrix with -2 coding
  maxit  = 20,
  print  = TRUE
)

## ------------------------------------------------------------------
## 6. Extract completed datasets into a list
## ------------------------------------------------------------------

completed_datasets <- lapply(1:imp$m, function(i) complete(imp, action = i))
names(completed_datasets) <- paste0("imp", seq_len(imp$m))

## Optional: save
## saveRDS(imp,                 here("intermediate_outputs/mi_mfis_cesd_mids_2lpmm.Rds"))
## saveRDS(completed_datasets, here("intermediate_outputs/mi_mfis_cesd_completed_list_2lpmm.Rds"))

## Optional: save to disk
## saveRDS(imp,                 here("intermediate_outputs/mi_mfis_cesd_mids_2lpm.Rds"))
## saveRDS(completed_datasets, here("intermediate_outputs/mi_mfis_cesd_completed_list_2lpm.Rds"))
