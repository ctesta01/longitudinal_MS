
# formatted figures ----------------------------------------------------------

mfis_overall <- readRDS("intermediate_outputs/sl_fits/mfis_overall_sl.rds")
mfis_male <- readRDS("intermediate_outputs/sl_fits/mfis_male_sl.rds")
mfis_female <- readRDS("intermediate_outputs/sl_fits/mfis_female_sl.rds")
mfis_prim_sec <- readRDS("intermediate_outputs/sl_fits/mfis_prim_sec_sl.rds")
mfis_rrms <- readRDS("intermediate_outputs/sl_fits/mfis_rrms_sl.rds")

cesd_overall <- readRDS("intermediate_outputs/sl_fits/cesd_overall_sl.rds")
cesd_male <- readRDS("intermediate_outputs/sl_fits/cesd_male_sl.rds")
cesd_female <- readRDS("intermediate_outputs/sl_fits/cesd_female_sl.rds")
cesd_prim_sec <- readRDS("intermediate_outputs/sl_fits/cesd_prim_sec_sl.rds")
cesd_rrms <- readRDS("intermediate_outputs/sl_fits/cesd_rrms_sl.rds")

mfis_fig <-
  { mfis_overall$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') +
      mfis_male$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') +
      mfis_female$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') +
      mfis_prim_sec$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') + ggtitle("MFIS - Progressive MS") +
      mfis_rrms$plot + theme(legend.position = 'bottom')} + labs(fill = 'Mean MFIS Predicted') +
  plot_layout(design =
                "1123
                 1145") + plot_annotation(tag_levels = "A")

mfis_fig
ggsave("outputs/mfis_fig.png", width=12, height=6, scale = 1.25)

mfis_overall$plot


## --- figure with surface on left and 2x2 grid of age fixed at 30, age fixed at 60, ysfs = 2, ysfs = 30  ----

npts <- 1000

fixed_ages_and_disease_durations <-
  data.frame(
    group = rep(c('age_fixed_30', 'age_fixed_60', 'disease_duration_fixed_2', 'disease_duration_fixed_30'), each = npts),
    age = c(rep(30, npts), rep(60, npts), seq(20, 70, length.out = npts), seq(20, 70, length.out = npts)),
    time_since_firstsymp = c(seq(0, 45, length.out = npts), seq(0, 45, length.out = npts), rep(2, npts), rep(30, npts)))


bad_indices <- outside_of_bulk_of_support_hdr(newdat = fixed_ages_and_disease_durations, data = climbqol)

fixed_ages_and_disease_durations <- fixed_ages_and_disease_durations[! bad_indices, ] # remove bad rows outside bulk

fixed_ages_and_disease_durations$id <- 0
fixed_ages_and_disease_durations$mfis_total <- NA

fixed_ages_and_disease_durations$mfis_pred <- mfis_overall$fit$predict(fixed_ages_and_disease_durations)
fixed_ages_and_disease_durations$id <- NULL
fixed_ages_and_disease_durations$mfis_total <- NULL

plt1 <-
ggplot(fixed_ages_and_disease_durations |> filter(group == 'age_fixed_30'),
       aes(x = time_since_firstsymp, y = mfis_pred, color = mfis_pred)) +
  geom_line(linewidth = 1) +
  scale_color_viridis_c(option = 'magma', limits = c(21, 31)) +
  theme_bw()  +
  xlab("Years Since First Symptom") +
  ylab("Predicted MFIS") +
  ggtitle("Age fixed at 30") +
  ylim(c(21, 31)) +
  theme(legend.position = 'none', title = element_text(size = 9))

plt2 <-
ggplot(fixed_ages_and_disease_durations |> filter(group == 'age_fixed_60'),
       aes(x = time_since_firstsymp, y = mfis_pred, color = mfis_pred)) +
  geom_line(linewidth = 1) +
  scale_color_viridis_c(option = 'magma', limits = c(21, 31)) +
  theme_bw()  +
  xlab("Years Since First Symptom") +
  ylab("Predicted MFIS") +
  ggtitle("Age fixed at 60") +
  ylim(c(21, 31)) +
  theme(legend.position = 'none', title = element_text(size = 9))

plt3 <-
ggplot(fixed_ages_and_disease_durations |> filter(group == 'disease_duration_fixed_2'),
       aes(x = age, y = mfis_pred, color = mfis_pred)) +
  geom_line(linewidth = 1) +
  scale_color_viridis_c(option = 'magma', limits = c(21, 31)) +
  theme_bw() +
  xlab("Age (Years)") +
  ylab("Predicted MFIS") +
  ggtitle("Years since first symptom fixed at 2") +
  ylim(c(21, 31)) +
  theme(legend.position = 'none', title = element_text(size = 9))

plt4 <-
ggplot(fixed_ages_and_disease_durations |> filter(group == 'disease_duration_fixed_30'),
       aes(x = age, y = mfis_pred, color = mfis_pred)) +
  geom_line(linewidth = 1) +
  scale_color_viridis_c(option = 'magma', limits = c(21, 31)) +
  theme_bw() +
  xlab("Age (Years)") +
  ylab("Predicted MFIS") +
  ggtitle("Years since first symptom fixed at 30") +
  ylim(c(21, 31)) +
  scale_x_continuous(breaks = c(45, 50, 55, 60, 65)) +
  theme(legend.position = 'none', title = element_text(size = 9))


mfis_overall$plot + theme(legend.position = 'bottom') + labs(fill = 'Mean MFIS Predicted') +
  ( plt1 | plt2 ) / (plt3 | plt4 )


ggsave(filename = here("outputs/mfis_fig_with_fixed_4panel.png"), width = 10, height = 4.5, scale = 1.25)


## --- figure with surface on left and 4 kinds of aging trajectories on right ---

npts <- 1000

age_seq <- seq(0, 55, length.out = npts)

example_trajectories <-
  data.frame(
    group = c(rep('age20', npts), rep('age30', npts), rep('age40', npts), rep('age50', npts), rep('age60', npts)),
    age = c(20 + age_seq, 30 + age_seq, 40 + age_seq, 50 + age_seq, 60 + age_seq),
    time_since_firstsymp = c(age_seq, age_seq, age_seq, age_seq, age_seq),
    id = 0,
    mfis_total = NA
  )

example_trajectories$mfis_pred <- mfis_overall$fit$predict(example_trajectories)

bad_indices <- outside_of_bulk_of_support_hdr(newdat = example_trajectories, data = climbqol)
example_trajectories <- example_trajectories[! bad_indices, ]


example_trajectories |>
  mutate(group = factor(group, levels = paste0('age', seq(20, 60, by = 10)), labels = c(paste0('Age at first symptom: ', seq(20, 60, 10))))) |>
  ggplot(aes(group = group, x = time_since_firstsymp, y = mfis_pred, color = group)) +
  geom_line(linewidth = 1) +
  xlab("Years Since First Symptom") +
  ylab("Predicted Mean MFIS") +
  theme_bw() +
  theme(legend.position = 'bottom') +
  scale_color_manual(values = c('#88a0dc', '#7c4b73', '#ed968c', '#ab3329', '#e78429')) +
  ggtitle("Predicted MFIS Profiles for Varying Ages at First Symptom")

example_trajectories_plt <-
  example_trajectories |>
  mutate(group = factor(group, levels = paste0('age', seq(20, 60, by = 10)), labels = c(paste0('Age at first symptom: ', seq(20, 60, 10))))) |>
  ggplot(aes(group = group, x = age + time_since_firstsymp, y = mfis_pred, color = group)) +
  geom_line(linewidth = 1) +
  xlab("Age") +
  ylab("Predicted Mean MFIS") +
  theme_bw() +
  theme(legend.position = 'bottom') +
  scale_color_manual(values = c('#88a0dc', '#7c4b73', '#ed968c', '#ab3329', '#e78429')) +
  ggtitle("Predicted MFIS Profiles for Varying Ages at First Symptom") +
  guides(color=guide_legend(nrow=2,byrow=TRUE))



main_plot <-
  mfis_overall$plot +
  geom_line(
    data = data.frame(
      age = c(20, 40, 60),
      time_since_firstsymp = c(0, 20, 40),
      mfis_total_pred = NA),
    linetype = 'solid',
    linewidth = 1.5, color = 'white') +
  geom_line(
    data = data.frame(
      age = c(20, 40, 60),
      time_since_firstsymp = c(0, 20, 40),
      mfis_total_pred = NA),
    linetype = 'dashed',
    linewidth = .75, color = 'black') +
  annotate(
    geom = 'label',
    x = 60,
    y = 40,
    label = '45º Reference Line',
    hjust = 0.1) +
  theme_bw() +
  theme(legend.position = 'bottom') +
  labs(fill = 'Mean MFIS Predicted') +
  xlab("Age")


main_plot + example_trajectories_plt
ggsave("outputs/mfis_fig_with_example_trajectories.png", width=10, height=4.5, scale=1.15)


mfis_fig2 <-
  { mfis_overall$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil) +
      labs(fill = 'Mean MFIS Predicted') +

      mfis_male$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)  +
      labs(fill = 'Mean MFIS Predicted') +

      mfis_female$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)  +
      labs(fill = 'Mean MFIS Predicted') +

      mfis_prim_sec$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil)  +
      labs(fill = 'Mean MFIS Predicted') +
      ggtitle("MFIS - Progressive MS") +

      mfis_rrms$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'magma', limits = MFIS_limits_floor_ceil) +
      labs(fill = 'Mean MFIS Predicted')
  } +
  plot_layout(design =
                "1123
                 1145", guides = 'collect') & theme(legend.position = 'bottom') &
  plot_annotation(tag_levels = "A")

mfis_fig2

ggsave("outputs/mfis_fig2.png", width=12, height=6, scale = 1.25)

cesd_fig <-
  { cesd_overall$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a') +
      labs(fill = 'Mean CES-D Predicted') +
      cesd_male$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a')  +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_female$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a')  +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_prim_sec$plot + theme(legend.position = 'bottom') +
      ggtitle("CES-D - Progressive MS") +
      scale_fill_viridis_c(option = 'a')  +
      labs(fill = 'Mean CES-D Predicted') +
      ggtitle("CES-D - Progressive MS") +

      cesd_rrms$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a') +
      labs(fill = 'Mean CES-D Predicted')
  } +
  plot_layout(design =
                "1123
                 1145") + plot_annotation(tag_levels = "A")

cesd_fig

ggsave("outputs/cesd_fig.png", width=12, height=6, scale = 1.25)


## --- figure with surface on left and 2x2 grid of age fixed at 30, age fixed at 60, ysfs = 2, ysfs = 30  ----

npts <- 1000

fixed_ages_and_disease_durations <-
  data.frame(
    group = rep(c('age_fixed_30', 'age_fixed_60', 'disease_duration_fixed_2', 'disease_duration_fixed_30'), each = npts),
    age = c(rep(30, npts), rep(60, npts), seq(20, 70, length.out = npts), seq(20, 70, length.out = npts)),
    time_since_firstsymp = c(seq(0, 45, length.out = npts), seq(0, 45, length.out = npts), rep(2, npts), rep(30, npts)))


bad_indices <- outside_of_bulk_of_support_hdr(newdat = fixed_ages_and_disease_durations, data = climbqol)

fixed_ages_and_disease_durations <- fixed_ages_and_disease_durations[! bad_indices, ] # remove bad rows outside bulk

fixed_ages_and_disease_durations$id <- 0
fixed_ages_and_disease_durations$ces_d_total <- NA

fixed_ages_and_disease_durations$cesd_pred <- cesd_overall$fit$predict(fixed_ages_and_disease_durations)
fixed_ages_and_disease_durations$id <- NULL
fixed_ages_and_disease_durations$ces_d_total <- NULL

cesd_main_ylims <- c(7.5, 12.5)

plt1 <-
  ggplot(fixed_ages_and_disease_durations |> filter(group == 'age_fixed_30'),
         aes(x = time_since_firstsymp, y = cesd_pred, color = cesd_pred)) +
  geom_line(linewidth = 1) +
  scale_color_viridis_c(option = 'D', limits = cesd_main_ylims) +
  theme_bw()  +
  xlab("Years Since First Symptom") +
  ylab("Predicted cesd") +
  ggtitle("Age fixed at 30") +
  ylim(cesd_main_ylims) +
  theme(legend.position = 'none', title = element_text(size = 9))

plt2 <-
  ggplot(fixed_ages_and_disease_durations |> filter(group == 'age_fixed_60'),
         aes(x = time_since_firstsymp, y = cesd_pred, color = cesd_pred)) +
  geom_line(linewidth = 1) +
  scale_color_viridis_c(option = 'D', limits = cesd_main_ylims) +
  theme_bw()  +
  xlab("Years Since First Symptom") +
  ylab("Predicted cesd") +
  ggtitle("Age fixed at 60") +
  ylim(cesd_main_ylims) +
  theme(legend.position = 'none', title = element_text(size = 9))

plt3 <-
  ggplot(fixed_ages_and_disease_durations |> filter(group == 'disease_duration_fixed_2'),
         aes(x = age, y = cesd_pred, color = cesd_pred)) +
  geom_line(linewidth = 1) +
  scale_color_viridis_c(option = 'D', limits = cesd_main_ylims) +
  theme_bw() +
  xlab("Age (Years)") +
  ylab("Predicted cesd") +
  ggtitle("Years since first symptom fixed at 2") +
  ylim(cesd_main_ylims) +
  theme(legend.position = 'none', title = element_text(size = 9))

plt4 <-
  ggplot(fixed_ages_and_disease_durations |> filter(group == 'disease_duration_fixed_30'),
         aes(x = age, y = cesd_pred, color = cesd_pred)) +
  geom_line(linewidth = 1) +
  scale_color_viridis_c(option = 'D', limits = cesd_main_ylims) +
  theme_bw() +
  xlab("Age (Years)") +
  ylab("Predicted cesd") +
  ggtitle("Years since first symptom fixed at 30") +
  ylim(cesd_main_ylims) +
  scale_x_continuous(breaks = c(45, 50, 55, 60, 65)) +
  theme(legend.position = 'none', title = element_text(size = 9))


cesd_overall$plot +
  theme(legend.position = 'bottom') +
  labs(fill = 'Mean cesd Predicted') +
  scale_fill_viridis_c(option = "D") +
  ( plt1 | plt2 ) / (plt3 | plt4 )


ggsave(filename = here("outputs/cesd_fig_with_fixed_4panel.png"), width = 10, height = 4.5, scale = 1.25)

## --- figure with surface on left and 4 kinds of aging trajectories on right ---

npts <- 1000

age_seq <- seq(0, 55, length.out = npts)

example_trajectories <-
  data.frame(
    group = c(rep('age20', npts), rep('age30', npts), rep('age40', npts), rep('age50', npts), rep('age60', npts)),
    age = c(20 + age_seq, 30 + age_seq, 40 + age_seq, 50 + age_seq, 60 + age_seq),
    time_since_firstsymp = c(age_seq, age_seq, age_seq, age_seq, age_seq),
    id = 0,
    ces_d_total = NA
  )

example_trajectories$cesd_pred <- cesd_overall$fit$predict(example_trajectories)

bad_indices <- outside_of_bulk_of_support_hdr(newdat = example_trajectories, data = climbqol)
example_trajectories <- example_trajectories[! bad_indices, ]


example_trajectories |>
  mutate(group = factor(group, levels = paste0('age', seq(20, 60, by = 10)), labels = c(paste0('Age at first symptom: ', seq(20, 60, 10))))) |>
  ggplot(aes(group = group, x = time_since_firstsymp, y = cesd_pred, color = group)) +
  geom_line(linewidth = 1) +
  xlab("Years Since First Symptom") +
  ylab("Predicted Mean CES-D") +
  theme_bw() +
  theme(legend.position = 'bottom') +
  scale_color_manual(values = c('#88a0dc', '#7c4b73', '#ed968c', '#ab3329', '#e78429')) +
  ggtitle("Predicted CES-D Profiles for Varying Ages at First Symptom")

example_trajectories_plt <-
  example_trajectories |>
  mutate(group = factor(group, levels = paste0('age', seq(20, 60, by = 10)), labels = c(paste0('Age at first symptom: ', seq(20, 60, 10))))) |>
  ggplot(aes(group = group, x = age + time_since_firstsymp, y = cesd_pred, color = group)) +
  geom_line(linewidth = 1) +
  xlab("Age") +
  ylab("Predicted Mean CES-D") +
  theme_bw() +
  theme(legend.position = 'bottom') +
  scale_color_manual(values = c('#88a0dc', '#7c4b73', '#ed968c', '#ab3329', '#e78429')) +
  ggtitle("Predicted CES-D Profiles for Varying Ages at First Symptom") +
  guides(color=guide_legend(nrow=2,byrow=TRUE))



main_plot <-
  cesd_overall$plot +
  scale_fill_viridis_c(option = 'D') +
  geom_line(
    data = data.frame(
      age = c(20, 40, 60),
      time_since_firstsymp = c(0, 20, 40),
      ces_d_total_pred = NA),
    linetype = 'solid',
    linewidth = 1.5, color = 'white') +
  geom_line(
    data = data.frame(
      age = c(20, 40, 60),
      time_since_firstsymp = c(0, 20, 40),
      ces_d_total_pred = NA),
    linetype = 'dashed',
    linewidth = .75, color = 'black') +
  annotate(
    geom = 'label',
    x = 60,
    y = 40,
    label = '45º Reference Line',
    hjust = 0.1) +
  theme_bw() +
  theme(legend.position = 'bottom') +
  labs(fill = 'Mean CES-D Predicted') +
  xlab("Age")


main_plot + example_trajectories_plt
ggsave("outputs/cesd_fig_with_example_trajectories.png", width=10, height=4.5, scale=1.15)


cesd_fig2 <-
  { cesd_overall$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil) +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_male$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)  +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_female$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)  +
      labs(fill = 'Mean CES-D Predicted') +

      cesd_prim_sec$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil)  +
      labs(fill = 'Mean CES-D Predicted') +
      ggtitle("CES-D - Progressive MS") +

      cesd_rrms$plot + theme(legend.position = 'bottom') +
      scale_fill_viridis_c(option = 'a', limits = cesd_limits_floor_ceil) +
      labs(fill = 'Mean CES-D Predicted')
  } +
  plot_layout(design =
                "1123
                 1145", guides = 'collect') &
  plot_annotation(tag_levels = "A") &
  theme(legend.position = 'bottom')


cesd_fig2

ggsave("outputs/cesd_fig2.png", width=12, height=6, scale = 1.25)




# numerical / tabular results ---------------------------------------------


# one set of results we want to provide is for a selection of four "typical" patients
# (Age 20, Disease Duration: 2 yrs)
# (Age 40, Disease Duration: 2 yrs)
# (Age 40, Disease Duration: 15 yrs)
# (Age 60, Disease Duration: 15 yrs)

mfis_example_grid_results <- data.frame(
  id = rep(0, 4),
  age = c(20, 40, 40, 60),
  time_since_firstsymp = c(2, 2, 15, 15),
  mfis_total = rep(NA, 4)) # id and mfis_total are empty columns so super_learner doesn't throw an error

mfis_example_grid_results$mfis_overall_predicted <- mfis_overall$fit$predict(mfis_example_grid_results)
mfis_example_grid_results$mfis_male_predicted <- mfis_male$fit$predict(mfis_example_grid_results)
mfis_example_grid_results$mfis_female_predicted <- mfis_female$fit$predict(mfis_example_grid_results)
mfis_example_grid_results$mfis_prim_sec_predicted <- mfis_prim_sec$fit$predict(mfis_example_grid_results)
mfis_example_grid_results$mfis_rrms_predicted <- mfis_rrms$fit$predict(mfis_example_grid_results)
mfis_example_grid_results <- dplyr::select(mfis_example_grid_results, -mfis_total, -id) # remove id, mfis_total NA column

mfis_example_grid_results

gt_mfis_example_grid_results <- gt(mfis_example_grid_results) |>
  fmt_number(decimals = 1)

gtsave(gt_mfis_example_grid_results, "outputs/mfis_example_grid_results.docx")

cesd_example_grid_results <- data.frame(
  id = rep(0, 4),
  age = c(20, 40, 40, 60),
  time_since_firstsymp = c(2, 2, 15, 15),
  ces_d_total = rep(NA, 4)) # id and cesd_total are empty columns so super_learner doesn't throw an error

cesd_example_grid_results$cesd_overall_predicted <- cesd_overall$fit$predict(cesd_example_grid_results)
cesd_example_grid_results$cesd_male_predicted <- cesd_male$fit$predict(cesd_example_grid_results)
cesd_example_grid_results$cesd_female_predicted <- cesd_female$fit$predict(cesd_example_grid_results)
cesd_example_grid_results$cesd_prim_sec_predicted <- cesd_prim_sec$fit$predict(cesd_example_grid_results)
cesd_example_grid_results$cesd_rrms_predicted <- cesd_rrms$fit$predict(cesd_example_grid_results)
cesd_example_grid_results <- dplyr::select(cesd_example_grid_results, -ces_d_total, -id) # remove id, cesd_total NA column

cesd_example_grid_results

gt_cesd_example_grid_results <- gt(cesd_example_grid_results) |>
  fmt_number(decimals = 1)

gtsave(gt_cesd_example_grid_results, "outputs/cesd_example_grid_results.docx")


# worst off CES-D

which(cesd_overall$plot@data$ces_d_total_pred == max(cesd_overall$plot@data$ces_d_total_pred))
#> 1
head(cesd_overall$plot@data)

# worst off CES-D male

worst_off_CESD_male <- which(cesd_male$plot@data$ces_d_total_pred == max(cesd_male$plot@data$ces_d_total_pred))
cesd_male$plot@data[worst_off_CESD_male,]
#> 1

# worst off CES-D female
worst_off_CESD_female <- which(cesd_female$plot@data$ces_d_total_pred == max(cesd_female$plot@data$ces_d_total_pred))
cesd_female$plot@data[worst_off_CESD_female, ]

# worst off CES-D progressive
worst_off_CESD_prim_sec <- which(cesd_prim_sec$plot@data$ces_d_total_pred == max(cesd_prim_sec$plot@data$ces_d_total_pred))
cesd_prim_sec$plot@data[worst_off_CESD_prim_sec, ]
# age 27.7, years since first symptom 12.5

# worst off CES-D RR
worst_off_CESD_RR <- which(cesd_rrms$plot@data$ces_d_total_pred == max(cesd_rrms$plot@data$ces_d_total_pred))
cesd_prim_sec$plot@data[worst_off_CESD_RR, ]
# age 21.1, time since first symptom 0.06


# worst off MFIS
worst_off_MFIS_overall <- which(mfis_overall$plot@data$mfis_total_pred == max(mfis_overall$plot@data$mfis_total_pred))
mfis_overall$plot@data[worst_off_MFIS_overall,]
# age: 67.4, time since first symptom 10.7, MFIS: 31.3

# worst off MFIS - male
worst_off_mfis_male <- which(mfis_male$plot@data$mfis_total_pred == max(mfis_male$plot@data$mfis_total_pred))
mfis_male$plot@data[worst_off_mfis_male,]
# age 65.2, time since first symptom 30.3, MFIS: 32.1

# worst off MFIS - female
worst_off_mfis_female <- which(mfis_female$plot@data$mfis_total_pred == max(mfis_female$plot@data$mfis_total_pred))
mfis_female$plot@data[worst_off_mfis_female,]
# age 63, time since first symptom 5.4, MFIS: 31.2


# worst off MFIS - progressive
worst_off_mfis_prim_sec <- which(mfis_prim_sec$plot@data$mfis_total_pred == max(mfis_prim_sec$plot@data$mfis_total_pred))
mfis_prim_sec$plot@data[worst_off_mfis_prim_sec,]
#> age 25.5, time since: 10.7, MFIS: 46.6

# worst off MFIS - RR
worst_off_mfis_rrms <- which(mfis_rrms$plot@data$mfis_total_pred == max(mfis_rrms$plot@data$mfis_total_pred))
mfis_rrms$plot@data[worst_off_mfis_rrms,]
#> age: 58.6, time since: 1.8, MFIS: 28



