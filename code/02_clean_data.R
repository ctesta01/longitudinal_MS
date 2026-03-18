
###########################################################################
# CLIMB QOL ---------------------------------------------------------------
###########################################################################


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
score_ces_d <- function(df) {
  df |>
    rowwise() |>
    mutate(ces_d_total = sum(c_across(matches('ces_d_[0-9]+')))) |>
    ungroup()
}

climbqol <- climbqol |> score_ces_d()

# MFIS Score ---------------------------------------------------------------------

score_mfis <- function(df) {
  df |> rowwise() |>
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
}

climbqol <-
  climbqol |> score_mfis()

# diagnostic check:
# summary(climbqol[,c('mfis_physical', 'mfis_cognitive', 'mfis_psychosocial')])
# we can see that the ranges top out at 36, 40, and 8 as they should.

cor(climbqol[,c('mfis_physical', 'mfis_cognitive', 'mfis_psychosocial')], use = 'complete.obs')



# Add MSQOL-54 to CLIMBQOL ------------------------------------------------

# -------------------------------
# MSQOL-54 scoring (0–100 scales)
# -------------------------------
# Input:
#   - df: data.frame with columns qol_54_1 ... qol_54_54 (integer responses)
# Output:
#   - data.frame with added subscale + composite columns

score_msqol54 <- function(df, prefix = "qol_54_") {
  stopifnot(all(paste0(prefix, 1:54) %in% names(df)))

  get <- function(i) df[[paste0(prefix, i)]]

  # Helper: recode via lookup vector where names = response codes ("1","2",...)
  recode_item <- function(x, lookup) {
    out <- rep(NA_real_, length(x))
    nm <- names(lookup)
    for (k in nm) out[as.character(x) == k] <- lookup[[k]]
    out
  }

  # Lookups per Table 1 (all scores on 0–100 scale)  :contentReference[oaicite:1]{index=1}
  L3_0_50_100   <- c("1"=0, "2"=50, "3"=100)                                          # items 3–12
  YESNO_0_100   <- c("1"=0, "2"=100)                                                  # items 13–19
  L6_100to0     <- c("1"=100,"2"=80,"3"=60,"4"=40,"5"=20,"6"=0)                       # e.g., 21, 23, 27, 32; 26/30 reverse use L6_0to100
  L6_0to100     <- c("1"=0,"2"=20,"3"=40,"4"=60,"5"=80,"6"=100)                       # e.g., 24,25,28,29,31,42–45,38–41
  L5_100_75_... <- c("1"=100,"2"=75,"3"=50,"4"=25,"5"=0)                              # e.g., 1,22,52,20,51,35,37, change-in-health=2, sexual sat=50
  L5_0_25_...   <- c("1"=0,"2"=25,"3"=50,"4"=75,"5"=100)                              # e.g., 34,36,33
  L4_sex        <- c("1"=100,"2"=66.7,"3"=33.3,"4"=0)                                 # 46–49
  L7_0_16p7_... <- c("1"=0,"2"=16.7,"3"=33.3,"4"=50,"5"=66.7,"6"=83.3,"7"=100)        # 54

  # Overall QoL item 53: multiply response by 10 (assumes 1..10 scale)
  oqol53 <- pmin(pmax(as.numeric(get(53)), 1), 10) * 10

  # ---- Recode items ----
  # Physical Function (items 3–12; 3 options each)
  pf_items <- sapply(3:12, function(i) recode_item(get(i), L3_0_50_100))
  physical_function <- rowMeans(pf_items, na.rm = TRUE)

  # Role limitations due to physical problems (13–16; yes/no)
  rlp_items <- sapply(13:16, function(i) recode_item(get(i), YESNO_0_100))
  role_phys <- rowMeans(rlp_items, na.rm = TRUE)

  # Role limitations due to emotional problems (17–19; yes/no)
  rle_items <- sapply(17:19, function(i) recode_item(get(i), YESNO_0_100))
  role_emot <- rowMeans(rle_items, na.rm = TRUE)

  # Pain (21: 6 levels 100→0; 22 & 52: 5 levels 100→0)
  pain21 <- recode_item(get(21), L6_100to0)
  pain22 <- recode_item(get(22), L5_100_75_... )
  pain52 <- recode_item(get(52), L5_100_75_... )
  pain <- rowMeans(cbind(pain21, pain22, pain52), na.rm = TRUE)

  # Emotional well-being (24,25,28,30 use 0→100; 26,30 reversed 100→0)
  ew24 <- recode_item(get(24), L6_0to100)
  ew25 <- recode_item(get(25), L6_0to100)
  ew26 <- recode_item(get(26), L6_100to0)
  ew28 <- recode_item(get(28), L6_0to100)
  ew30 <- recode_item(get(30), L6_100to0)
  emotional_wb <- rowMeans(cbind(ew24, ew25, ew26, ew28, ew30), na.rm = TRUE)

  # Energy/Fatigue (23,27,32: 100→0; 29,31: 0→100)
  en23 <- recode_item(get(23), L6_100to0)
  en27 <- recode_item(get(27), L6_100to0)
  en29 <- recode_item(get(29), L6_0to100)
  en31 <- recode_item(get(31), L6_0to100)
  en32 <- recode_item(get(32), L6_100to0)
  energy <- rowMeans(cbind(en23, en27, en29, en31, en32), na.rm = TRUE)

  # Health perceptions (1,35,37: 100→0; 34,36: 0→100)
  hp1  <- recode_item(get(1),  L5_100_75_... )
  hp34 <- recode_item(get(34), L5_0_25_...  )
  hp35 <- recode_item(get(35), L5_100_75_... )
  hp36 <- recode_item(get(36), L5_0_25_...  )
  hp37 <- recode_item(get(37), L5_100_75_... )
  health_perc <- rowMeans(cbind(hp1, hp34, hp35, hp36, hp37), na.rm = TRUE)

  # Social function (20,51: 100→0; 33: 0→100)
  sf20 <- recode_item(get(20), L5_100_75_... )
  sf33 <- recode_item(get(33), L5_0_25_...  )
  sf51 <- recode_item(get(51), L5_100_75_... )
  social_fn <- rowMeans(cbind(sf20, sf33, sf51), na.rm = TRUE)

  # Cognitive function (42–45: 0→100)
  cf_items <- sapply(42:45, function(i) recode_item(get(i), L6_0to100))
  cognitive_fn <- rowMeans(cf_items, na.rm = TRUE)

  # Health distress (38–41: 0→100)
  hd_items <- sapply(38:41, function(i) recode_item(get(i), L6_0to100))
  health_distress <- rowMeans(hd_items, na.rm = TRUE)

  # Sexual function (46–49: 100,66.7,33.3,0)
  sex_items <- sapply(46:49, function(i) recode_item(get(i), L4_sex))
  sexual_fn <- rowMeans(sex_items, na.rm = TRUE)

  # Change in health (2: 100,75,50,25,0) — single-item scale
  change_in_health <- recode_item(get(2), L5_100_75_... )

  # Satisfaction with sexual function (50: 100,75,50,25,0) — single-item scale
  sexual_satisfaction <- recode_item(get(50), L5_100_75_... )

  # Overall quality of life (mean of: 53*10, 54 mapped 0→100)
  oqol54 <- recode_item(get(54), L7_0_16p7_... )
  overall_qol <- rowMeans(cbind(oqol53, oqol54), na.rm = TRUE)

  # ---- Composite scores (Tables 2 & 3)  :contentReference[oaicite:2]{index=2}
  # Physical Health Composite:
  #   .17*Physical Function + .17*Health Perceptions + .12*Energy +
  #   .12*Role Physical + .11*Pain + .08*Sexual Function + .12*Social Function + .11*Health Distress
  msqol_physical_composite <-
    0.17*physical_function +
    0.17*health_perc +
    0.12*energy +
    0.12*role_phys +
    0.11*pain +
    0.08*sexual_fn +
    0.12*social_fn +
    0.11*health_distress

  # Mental Health Composite:
  #   .14*Health Distress + .18*Overall QoL + .29*Emotional WB +
  #   .24*Role Emotional + .15*Cognitive Function
  msqol_mental_composite <-
    0.14*health_distress +
    0.18*overall_qol +
    0.29*emotional_wb +
    0.24*role_emot +
    0.15*cognitive_fn

  out <- cbind(
    df,
    msqol_physical_function          = physical_function,
    msqol_role_limitations_physical  = role_phys,
    msqol_role_limitations_emotional = role_emot,
    msqol_pain                       = pain,
    msqol_emotional_wellbeing        = emotional_wb,
    msqol_energy_fatigue             = energy,
    msqol_health_perceptions         = health_perc,
    msqol_social_function            = social_fn,
    msqol_cognitive_function         = cognitive_fn,
    msqol_health_distress            = health_distress,
    msqol_sexual_function            = sexual_fn,
    msqol_change_in_health           = change_in_health,
    msqol_sexual_satisfaction        = sexual_satisfaction,
    msqol_overall_qol                = overall_qol,
    msqol_physical_composite         = msqol_physical_composite,
    msqol_mental_composite           = msqol_mental_composite
  )

  out
}


# ---- Example usage ----
# scored <- score_msqol54(climbqol)
# head(scored[ , grep("^msqol_", names(scored), value = TRUE)])

climbqol <- score_msqol54(climbqol)

msqol_cor_mat <- cor(climbqol[,grep("^msqol_", names(climbqol), value = TRUE)], use = 'complete.obs')

ggcorrplot(msqol_cor_mat)


# remove participants not followed  ---------------------------------------

# these participants didn't have further follow-up after checking on them
# but reported Suspected MS, or Demyelinating Disease --- Removed from study
ids_for_removal <- c(17554684, 19606508, 20185120)
climbqol <- dplyr::filter(climbqol, ! id %in% ids_for_removal)


# remove participants who were RIS, Suspected MS
climbqol <- dplyr::filter(climbqol, ! discate_desc %in% c('RIS - Clinically silent MS', 'Suspected MS'))


# recode one Progressive/Relapsing patient  -------------------------------

# patient 17103730 had their first visit coded as Progressive Relapsing MS
# by an "Unknown provider" while their subsequent two visits were coded
# as Relapsing-Remitting MS by a more senior provider.
#
# As such, we decided to code them as Relapsing-Remitting in our analysis
climbqol[climbqol$id == 17103730 &
           climbqol$discate_desc == 'Progressive Relapsing MS',
         'discate_desc'] <- 'Relapsing-Remitting MS'



# recode disease description according to first visit ---------------------
##
## this has some exceptions for people who were first classified as Suspected MS,
## Radiologically Isolated Syndrome, Demyelinating Disease, that are hard-coded below.

climbqol_first_visit_discate <-
  climbqol |> dplyr::select(id, question_date, discate_desc) |>
  dplyr::mutate(
    discate_desc = case_when(
      discate_desc %in% c('Clinically Isolated Syndrome') ~ 'Relapsing MS',
      discate_desc %in% c('Relapsing-Remitting MS') ~ 'Relapsing MS',
      TRUE ~ discate_desc)) |>
  dplyr::group_by(id) |>
  dplyr::filter(! is.na(discate_desc)) |>
  dplyr::filter(question_date == min(question_date, na.rm=TRUE)) |>
  dplyr::slice_head(n = 1) |>
  dplyr::ungroup() |>
  dplyr::rename(discate_recoded = discate_desc) |>
  dplyr::select(-question_date)

climbqol <- dplyr::left_join(climbqol,
                             climbqol_first_visit_discate,
                             by = c('id' = 'id'), relationship = 'many-to-one')

rm(climbqol_first_visit_discate)

# recode 10738714 to Progressive MS
climbqol <- dplyr::mutate(climbqol,
  discate_recoded = ifelse(id == 10738714, 'Progressive MS', discate_recoded))

# combine Primary Progressive and Secondary Progressive and Progressive Relapsing
climbqol <- dplyr::mutate(
  climbqol,
  discate_recoded = ifelse(
    discate_recoded %in% c(
      'Primary Progressive MS',
      'Secondary Progressive MS',
      'Progressive Relapsing MS'
    ),
    'Progressive MS',
    discate_recoded
  )
)



# remove disease category at baseline == NA people ------------------------

removed_for_lacking_discate_recoded <- which(
  is.na(climbqol$discate_recoded))
climbqol <- filter(climbqol, ! is.na(discate_recoded))


# add edss at baseline ---------------------------------------------------

climbqol_baseline <- climbqol |> group_by(id) |>
  filter(question_date == min(question_date, na.rm=TRUE)) |>
  slice_head(n=1) |>
  select(id, edss) |>
  rename(edss_at_baseline = edss)

climbqol <- left_join(climbqol, climbqol_baseline)


# Make sure we have climbqol mfis_missing_count
# Count number of missing MFIS items per row
# Vector of MFIS variable names
mfis_vars <- paste0("mfis_", 1:21)
climbqol$mfis_missing_count <- rowSums(is.na(climbqol[mfis_vars]))
cesd_vars <- paste0("ces_d_", 1:20)
climbqol$cesd_missing_count <- rowSums(is.na(climbqol[cesd_vars]))
