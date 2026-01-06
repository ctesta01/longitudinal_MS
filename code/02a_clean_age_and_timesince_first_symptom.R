
# clean up the time of first symptom data
#
# impute 6 for missing month, 15 for missing day -- year field entirely complete (non-missing)
# calculate age at first symptom from first symptom date
#

climbqol <- mutate(climbqol,
                   firstsymp_date = paste0(
                     firstsymp_year, "-",
                     ifelse(is.na(firstsymp_month), "06", firstsymp_month), "-",
                     ifelse(is.na(firstsymp_day), "15", firstsymp_day)),
                   firstsymp_date = lubridate::ymd(firstsymp_date))

climbqol <- mutate(climbqol,
                   time_since_firstsymp = as.numeric(lubridate::ymd(question_date) - firstsymp_date) / 365.25)

climbqol <- mutate(climbqol,
                   dob_ymd = lubridate::ymd(dob),
                   dob_ymd = if_else(dob_ymd > lubridate::ymd("2025-12-12"),
                                     dob_ymd - lubridate::dyears(100),
                                     dob_ymd))

climbqol <- mutate(climbqol,
                   age = as.numeric(lubridate::ymd(question_date) - dob_ymd) / 365.25)

climbqol <- mutate(climbqol,
                   age_firstsymp = as.numeric(firstsymp_date - dob_ymd) / 365.25)


# age bins
climbqol <- climbqol |> mutate(
  age_bins = cut(age, c(0, 30, 40, 50, 60, 70, 100),
                 labels = c(
                   '[18, 30)',
                   '[30, 40)',
                   '[40, 50)',
                   '[50, 60)',
                   '[60, 70)',
                   '[70, 82]')),
  time_since_firstsymp_bins =
    cut(time_since_firstsymp,
        c(seq(0, 40, by = 10), 60),
        labels = c(paste0(seq(0, 30, by=10), '-', seq(10, 40, by=10)), '40+'))
)
