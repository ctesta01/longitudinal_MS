
# CES-D Spaghetti Plots --------------------------------------------------------------------

# spaghetti plot of everyone over time
ggplot(climbqol, aes(x = question_date, y = ces_d_total, group = id)) +
  geom_line(alpha = 0.25) +
  geom_smooth(aes(group = NULL)) +
  ggtitle("CES-D over Time")

# MFIS Spaghetti Plots ---------------------------------------------------------------------

# spaghetti plot of everyone over time
ggplot(climbqol, aes(x = question_date, y = mfis_total, group = id)) +
  geom_line(alpha = 0.25) +
  geom_smooth(aes(group = NULL)) +
  ggtitle("MFIS Overall Score over Time")


# spaghetti plot by first symptom cohorts
ggplot(climbqol, aes(x = question_date, y = mfis_total, group = id)) +
  geom_line(alpha = 0.25) +
  geom_smooth(aes(group = NULL)) +
  facet_wrap(~ cut(
    firstsymp_year,
    c(-Inf, seq(1980, 2000, by = 10), Inf),
    labels = c('First Symptom: [1959, 1980)', 'First Symptom: [1980, 1990)', 'First Symptom: [1990,2000)', 'First Symptom: [2000, 2012]')
  )) +
  ggtitle("MFIS Overall Score over Time")


# Study Participation - First and Last Observations -----------------------

# compute per-participant span
spans <- climbqol |>
  group_by(id) |>
  summarize(
    first_date = min(question_date, na.rm = TRUE),
    last_date  = max(question_date, na.rm = TRUE),
    n_visits   = n(),
    duration_days = as.numeric(last_date - first_date),
    .groups = "drop"
  )

# ---- Plot 1: sort by earliest start date (earliest at TOP) ----
spans_earliest_top <- spans %>%
  arrange(first_date) %>%
  mutate(id_ord = factor(id, levels = id))  # factor in this arranged order

p_start <- ggplot(spans_earliest_top) +
  geom_segment(aes(x = first_date, xend = last_date, y = id_ord, yend = id_ord),
               linewidth = 0.8, alpha = 0.25) +
  geom_point(aes(x = first_date, y = id_ord), size = .2) +
  geom_point(aes(x = last_date,  y = id_ord), size = .2) +
  scale_y_discrete(limits = rev) +  # reverse so earliest appears at the top
  labs(
    x = "Date",
    y = "Participant",
    title = "Study participation spans (sorted by earliest start date)",
    subtitle = "Dots mark first and last questionnaire dates"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y=element_blank(),
        axis.ticks.y = element_blank())

p_start

# ---- Plot 2: sort by duration (longest at TOP) ----
spans_duration_top <- spans %>%
  arrange(desc(duration_days), first_date) %>%  # tie-break by earlier start
  mutate(id_ord = factor(id, levels = id))

p_duration <- ggplot(spans_duration_top) +
  geom_segment(aes(x = first_date, xend = last_date, y = id_ord, yend = id_ord),
               linewidth = 0.8, alpha = 0.25) +
  geom_point(aes(x = first_date, y = id_ord), size = .2) +
  geom_point(aes(x = last_date,  y = id_ord), size = .2) +
  scale_y_discrete(limits = rev) +  # reverse so longest duration appears at the top
  labs(
    x = "Date",
    y = "Participant",
    title = "Study participation spans (sorted by duration)",
    subtitle = "Dots mark first and last questionnaire dates"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.y=element_blank(),
        axis.ticks.y = element_blank())

p_duration


ggplot(spans_duration_top, aes(x = duration_days / 365.25, )) +
  geom_histogram() +
  xlab("Years")

summary(spans_duration_top$duration_days / 365.25)






