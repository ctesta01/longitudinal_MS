
# MFIS Overall -----

relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_overall_sl.rds", value = TRUE)

plot_mfis_bootstrap_avg_results <- function(files_list,
         title) {

  dfs <- lapply(files_list, \(x) readRDS(here("intermediate_outputs/sl_fits/imputations", x)))

  df <- dplyr::bind_rows(dfs)

  df_agg <- df |> group_by(age, time_since_firstsymp) |> summarize(
    mfis_avg = mean(mfis_total_pred, na.rm = TRUE),
    sd = sd(mfis_total_pred, na.rm = TRUE)
  ) |> ungroup()

  ggplot(df_agg, aes(x = age, y = time_since_firstsymp, fill = mfis_avg)) +
    geom_tile() +
    scale_fill_viridis_c(option = 'magma') +
    ggtitle(title)
}

plt_mfis_overall <- plot_mfis_bootstrap_avg_results(relevant_files, "MFIS - Overall - Imputed and Bootstrapped") + theme(legend.position = 'bottom')

# MFIS Male ------

relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_male_sl.rds", value = TRUE)


plt_mfis_male <- plot_mfis_bootstrap_avg_results(relevant_files, "MFIS - Male - Imputed and Bootstrapped") + theme(legend.position = 'bottom')

# MFIS Female

relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_female_sl.rds", value = TRUE)


plt_mfis_female <- plot_mfis_bootstrap_avg_results(relevant_files, "MFIS - Female - Imputed and Bootstrapped") + theme(legend.position = 'bottom')


# MFIS Progressive

relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_prim_sec_sl.rds", value = TRUE)


plt_mfis_prim_sec <- plot_mfis_bootstrap_avg_results(relevant_files, "MFIS - Progressive - Imputed and Bootstrapped") + theme(legend.position = 'bottom')

# MFIS Relapsing/Remitting


relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_rrms_sl.rds", value = TRUE)


plt_mfis_rrms <- plot_mfis_bootstrap_avg_results(relevant_files, "MFIS - Relapsing/Remitting - Imputed and Bootstrapped") + theme(legend.position = 'bottom')


plt_mfis_overall + plt_mfis_male + plt_mfis_female + plt_mfis_prim_sec + plt_mfis_rrms +
  plot_layout(
    design = 'AABC
              AADE')

ggsave("outputs/imputed_bootstrapped_mfis.png", width=12, height=6, scale=1.5)





# uncertainty  ------------------------------------------------------------


relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_overall_sl.rds", value = TRUE)

dfs <- lapply(relevant_files, \(x) readRDS(here("intermediate_outputs/sl_fits/imputations", x)))

  df <- dplyr::bind_rows(dfs)

  df_agg <- df |> group_by(age, time_since_firstsymp) |> summarize(
    mfis_avg = mean(mfis_total_pred, na.rm = TRUE),
    sd = sd(mfis_total_pred, na.rm = TRUE)
  ) |> ungroup()

  plt_sd_overall <- ggplot(df_agg, aes(x = age, y = time_since_firstsymp, fill = sd)) +
    geom_tile() +
    scale_fill_viridis_c(option = 'cividis') +
    ggtitle("MFIS - Standard Deviation in Overall Surface Across Imputations and Bootstrap Iterations")

# ggsave("outputs/mfis_imp_boot_sd.png", width=7, height=5)


relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_male_sl.rds", value = TRUE)

plt_mfis_uncertainty <- function(relevant_files, title_group) {
  dfs <- lapply(relevant_files, \(x) readRDS(here("intermediate_outputs/sl_fits/imputations", x)))

  df <- dplyr::bind_rows(dfs)

  df_agg <- df |> group_by(age, time_since_firstsymp) |> summarize(
    mfis_avg = mean(mfis_total_pred, na.rm = TRUE),
    sd = sd(mfis_total_pred, na.rm = TRUE)
  ) |> ungroup()

  ggplot(df_agg, aes(x = age, y = time_since_firstsymp, fill = sd)) +
    geom_tile() +
    scale_fill_viridis_c(option = 'cividis') +
    ggtitle(stringr::str_c("MFIS - ", title_group), "Standard Deviation Across Imputations and Bootstrap Iterations")
}
plt_sd_male <- plt_mfis_uncertainty(relevant_files, "Male")


# female
relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_female_sl.rds", value = TRUE)

plt_sd_female <- plt_mfis_uncertainty(relevant_files, "Female")

# progressive
relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_prim_sec_sl.rds", value = TRUE)

plt_sd_prim_sec <- plt_mfis_uncertainty(relevant_files, "Progressive")

# rrms
relevant_files <- grep(list.files(here(
  "intermediate_outputs/sl_fits/imputations/"
)), pattern = "-mfis_rrms_sl.rds", value = TRUE)

plt_sd_rrms <- plt_mfis_uncertainty(relevant_files, "Relapsing/Remitting")


plt_sd_overall + plt_sd_male + plt_sd_female +
  plt_sd_prim_sec + plt_sd_rrms +
  plot_layout(design = "AABC
  AADE")


ggsave("outputs/mfis_imp_boot_sd.png", width=12, height=5, scale=1.4)

