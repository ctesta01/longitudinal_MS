library(dplyr)
library(ggplot2)
library(here)
library(patchwork)
library(viridis)
library(rlang)
library(igraph)

imputation_dir <- here("intermediate_outputs/sl_fits/imputations")

GROUP_SPECS <- tibble::tribble(
  ~key,        ~title_group,             ~layout_slot,
  "overall",   "Overall",                "A",
  "male",      "Male",                   "B",
  "female",    "Female",                 "C",
  "prim_sec",  "Progressive",            "D",
  "rrms",      "Relapsing",              "E"
)

LAYOUT_DESIGN <- "AABC
AADE"

# ------------------------------------------------------------------
# Island-removal controls
# ------------------------------------------------------------------
SUPPORT_TRIM <- list(
  enabled = TRUE,
  min_n = 3,          # tiles with < min_n raw rows are dropped before connectivity
  neighborhood = 8    # 4 or 8; 8 connects diagonals
)

list_result_files <- function(measure, group_key, dir = imputation_dir) {
  pattern <- paste0("-", measure, "_", group_key, "_sl.rds$")
  list.files(dir, pattern = pattern, full.names = TRUE)
}

read_and_aggregate_surface <- function(files, pred_col) {
  stopifnot(is.character(pred_col), length(pred_col) == 1)

  df <- dplyr::bind_rows(lapply(files, readRDS))

  if (!pred_col %in% names(df)) {
    stop(
      sprintf(
        "Prediction column '%s' not found. Available columns include: %s",
        pred_col,
        paste(head(names(df), 30), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  df %>%
    dplyr::group_by(age, time_since_firstsymp) %>%
    dplyr::summarize(
      n   = dplyr::n(),
      prop_missing = sum(is.na(.data[[pred_col]])) / dplyr::n(),
      avg = dplyr::if_else(prop_missing < .1,
                           mean(.data[[pred_col]], na.rm = TRUE),
                           NA_real_),
      sd  = sd(.data[[pred_col]],  na.rm = TRUE),
      .groups = "drop"
    )
}

# ------------------------------------------------------------------
# Robust island removal for geom_tile grids
# ------------------------------------------------------------------
remove_islands <- function(df_agg, min_n = 1, neighborhood = 8) {
  stopifnot(neighborhood %in% c(4, 8))
  if (!all(c("age", "time_since_firstsymp") %in% names(df_agg))) {
    stop("df_agg must contain columns age and time_since_firstsymp")
  }

  df_nodes <- df_agg %>%
    filter(is.finite(age), is.finite(time_since_firstsymp))

  # If n exists, use it for a sparse-tile filter.
  if ("n" %in% names(df_nodes)) {
    df_nodes <- df_nodes %>% filter(n >= min_n)
  }

  if (nrow(df_nodes) == 0) return(df_agg)

  # Build index lattice
  ages  <- sort(unique(df_nodes$age))
  times <- sort(unique(df_nodes$time_since_firstsymp))

  df_nodes <- df_nodes %>%
    mutate(
      age_i  = match(age, ages),
      time_i = match(time_since_firstsymp, times),
      id     = paste(age_i, time_i, sep = "_")
    )

  # Edges via adjacency in index space
  make_edges <- function(dai, dti) {
    left <- df_nodes %>%
      transmute(from = id, age2 = age_i + dai, time2 = time_i + dti)

    right <- df_nodes %>%
      transmute(to = id, age2 = age_i, time2 = time_i)

    inner_join(left, right, by = c("age2", "time2")) %>%
      select(from, to)
  }

  edges <- bind_rows(
    make_edges(1, 0),
    make_edges(0, 1),
    if (neighborhood == 8) make_edges(1, 1)  else NULL,
    if (neighborhood == 8) make_edges(1, -1) else NULL
  ) %>%
    distinct()

  # If no edges, nothing to connect; return as-is.
  if (nrow(edges) == 0) return(df_agg)

  g <- graph_from_data_frame(
    edges,
    directed = FALSE,
    vertices = df_nodes %>% transmute(name = id)
  )

  comps <- components(g)

  keep_ids <- names(comps$membership)[comps$membership == which.max(comps$csize)]

  df_agg %>%
    mutate(
      age_i  = match(age, ages),
      time_i = match(time_since_firstsymp, times),
      id     = paste(age_i, time_i, sep = "_")
    ) %>%
    filter(id %in% keep_ids) %>%
    select(-age_i, -time_i, -id)
}

plot_surface_tile <- function(df_agg, fill_var = c("avg", "sd"),
                              title, viridis_option) {
  fill_var <- match.arg(fill_var)

  ggplot(df_agg, aes(x = age, y = time_since_firstsymp, fill = .data[[fill_var]])) +
    geom_tile() +
    scale_fill_viridis_c(option = viridis_option) +
    ggtitle(title) +
    theme(legend.position = "bottom")
}

make_measure_panels <- function(measure,
                                pred_col,
                                group_specs = NULL,
                                dir = imputation_dir,
                                which = c("avg", "sd"),
                                support_trim = SUPPORT_TRIM) {
  which <- match.arg(which)
  if (is.null(group_specs)) group_specs <- GROUP_SPECS

  # Palette choice:
  vir_opt <- if (which == 'sd') {
    'cividis'
  } else if (measure == "cesd") {
    "viridis"
  } else if (measure == 'mfis') {
    "magma"
  }

  subtitle <- if (which == "avg") {
    "Imputed and Bootstrapped"
  } else {
    "Standard Deviation Across Imputations and Bootstrap Iterations"
  }

  plots <- lapply(seq_len(nrow(group_specs)), function(i) {
    g <- group_specs[i, ]

    files <- list_result_files(measure = measure, group_key = g$key, dir = dir)
    if (length(files) == 0) return(NULL)

    df_agg <- read_and_aggregate_surface(files, pred_col = pred_col)

    if (isTRUE(support_trim$enabled)) {
      df_agg <- remove_islands(
        df_agg,
        min_n = support_trim$min_n,
        neighborhood = support_trim$neighborhood
      )
    }

    title <- paste0(toupper(measure), " - ", g$title_group, " - ", subtitle)
    plot_surface_tile(df_agg, fill_var = which, title = title, viridis_option = vir_opt)
  })

  keep <- !vapply(plots, is.null, logical(1))
  plots <- plots[keep]

  names(plots) <- group_specs$layout_slot[keep]
  plots
}

combine_with_layout <- function(plots, design = LAYOUT_DESIGN) {
  wrap_plots(plots, design = design)
}

# ------------------------------------------------------------------
# MFIS
# ------------------------------------------------------------------
measure_mfis <- "mfis"
pred_mfis <- "mfis_total_pred"

mfis_avg_plots <- make_measure_panels(
  measure = measure_mfis,
  pred_col = pred_mfis,
  which = "avg"
)

# mfis_avg_combined <- combine_with_layout(mfis_avg_plots[2:5])

{ mfis_avg_plots$B +
    scale_fill_viridis_c(option = 'magma', limits = c(18, 44.5), name = 'Predicted MFIS') +
    ggtitle("Male") +
    xlab("Age") +
    ylab("Years Since First Symptom") +
    theme(legend.position = 'bottom')} +
  { mfis_avg_plots$C +
    scale_fill_viridis_c(option = 'magma', limits = c(18, 44.5), name = 'Predicted MFIS') +
    theme(legend.position = 'none')
    } +
  { mfis_avg_plots$D  +
      scale_fill_viridis_c(option = 'magma', limits = c(18, 44.5), name = 'Predicted MFIS') +
  theme(legend.position = 'none')
    } +
  { mfis_avg_plots$E  +
      scale_fill_viridis_c(option = 'magma', limits = c(18, 44.5), name = 'Predicted MFIS') +
  theme(legend.position = 'none')} +
  plot_annotation(
    title = 'Predicted Fatigue Outcomes (MFIS)',
    subtitle = 'For Male, Female, Progressive, and Relapsing Study Participants') &
  plot_layout(guides = 'collect') &
  theme(legend.position = 'bottom')

style_surface_panel <- function(measure,
                                p,
                                fill_limits,
                                fill_name,
                                panel_title = NULL,
                                show_legend = FALSE,
                                xlab = NULL,
                                ylab = NULL) {

  p@data <- p@data[! outside_of_bulk_of_support_hdr(p@data, climbqol),]

  p <- p +
    scale_fill_viridis_c(option = if (measure == 'mfis') 'magma' else if (measure == 'cesd') "viridis", limits = fill_limits, name = fill_name)

  if (!is.null(panel_title)) p <- p + ggtitle(panel_title)
  if (!is.null(xlab)) p <- p + xlab(xlab)
  if (!is.null(ylab)) p <- p + ylab(ylab)

  p <- p + theme(legend.position = if (show_legend) "bottom" else "none")
  p
}

# Build a 2x2 patchwork from plots B,C,D,E with consistent styling.
plot_surface_grid_2x2 <- function(measure, # 'mfis' or 'cesd'
                                  plots,
                                  # which panels to include + their titles
                                  keys = c("B", "C", "D", "E"),
                                  titles = c("Male", "Female", "Progressive", "Relapsing"),
                                  # fill scale
                                  fill_limits,
                                  fill_name,
                                  ref_xlab = "Age",
                                  ref_ylab = "Years Since First Symptom",
                                  # annotation
                                  main_title,
                                  subtitle) {

  stopifnot(length(keys) == 4, length(titles) == 4)

  p_list <- Map(function(k, t, i) {
    style_surface_panel(
      measure = measure,
      p = plots[[k]],
      fill_limits = fill_limits,
      fill_name = fill_name,
      panel_title = t,
      show_legend = (i == 1),
      xlab = ref_xlab,
      ylab = ref_ylab
    )
  }, keys, titles, seq_along(keys))

  { p_list[[1]] + p_list[[2]] + p_list[[3]] + p_list[[4]] } +
    plot_annotation(title = main_title, subtitle = subtitle, tag_levels = 'A') +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom")
}

range(unlist(purrr::map(mfis_avg_plots, \(x) range(x@data$avg))))

mfis_grid <- plot_surface_grid_2x2(
  measure = 'mfis',
  plots = mfis_avg_plots,
  keys = c("B", "C", "D", "E"),
  titles = c("Male", "Female", "Progressive", "Relapsing"),
  fill_limits = c(18, 41),
  fill_name = "Predicted MFIS",
  ref_xlab = "Age",
  ref_ylab = "Years Since First Symptom",
  main_title = "Predicted Fatigue Outcomes (MFIS)",
  subtitle = "For Male, Female, Progressive, and Relapsing Study Participants"
)

# mfis_grid[[3]]@data <-
#   mfis_grid[[3]]@data[!outside_of_bulk_of_support_hdr(mfis_grid[[3]]@data, {
#     climbqol |> filter(discate_recoded == 'Progressive MS')
#   }), ]

mfis_grid



ggsave(
  "outputs/imputed_bootstrapped_mfis.png",
  mfis_grid,
  width = 12,
  height = 11,
  scale = .6
)

ggsave(
  "outputs/imputed_bootstrapped_mfis.tiff",
  mfis_grid,
  width = 12,
  height = 11,
  scale = .6
)



mfis_sd_plots <- make_measure_panels(
  measure = measure_mfis,
  pred_col = pred_mfis,
  which = "sd"
)

mfis_sd_combined <- combine_with_layout(mfis_sd_plots)

ggsave(
  "outputs/mfis_imp_boot_sd.png",
  mfis_sd_combined,
  width = 12,
  height = 5,
  scale = 1.4
)
ggsave(
  "outputs/mfis_imp_boot_sd.tiff",
  mfis_sd_combined,
  width = 12,
  height = 5,
  scale = 1.4
)


# ------------------------------------------------------------------
# CESD
# ------------------------------------------------------------------
measure_cesd <- "cesd"
pred_cesd <- "ces_d_total_pred"

cesd_avg_plots <- make_measure_panels(
  measure = measure_cesd,
  pred_col = pred_cesd,
  which = "avg"
)

cesd_avg_combined <- combine_with_layout(cesd_avg_plots)


range(unlist(purrr::map(cesd_avg_plots, \(x) range(x@data$avg))))

cesd_grid <- plot_surface_grid_2x2(
  measure = 'cesd',
  plots = cesd_avg_plots,
  keys = c("B", "C", "D", "E"),
  titles = c("Male", "Female", "Progressive", "Relapsing"),
  fill_limits = c(6, 17),
  fill_name = "Predicted CES-D",
  ref_xlab = "Age",
  ref_ylab = "Years Since First Symptom",
  main_title = "Predicted Depression Outcomes (CES-D)",
  subtitle = "For Male, Female, Progressive, and Relapsing Study Participants"
)

cesd_grid



ggsave(
  "outputs/imputed_bootstrapped_cesd.png",
  cesd_grid,
  width = 12,
  height = 11,
  scale = .6
)
ggsave(
  "outputs/imputed_bootstrapped_cesd.tiff",
  cesd_grid,
  width = 12,
  height = 11,
  scale = .6
)


cesd_sd_plots <- make_measure_panels(
  measure = measure_cesd,
  pred_col = pred_cesd,
  which = "sd"
)

cesd_sd_combined <- combine_with_layout(cesd_sd_plots)

ggsave(
  "outputs/cesd_imp_boot_sd.png",
  cesd_sd_combined,
  width = 12,
  height = 5,
  scale = 1.4
)
ggsave(
  "outputs/cesd_imp_boot_sd.tiff",
  cesd_sd_combined,
  width = 12,
  height = 5,
  scale = 1.4
)
