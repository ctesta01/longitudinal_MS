
library(mgcv)

# age, time_since_firstsymp -----------------------------------------------


climbqol_male <- climbqol |> filter(sex == 'M')
climbqol_female <- climbqol |> filter(sex == 'F')

model <- mgcv::gam(
  formula = mfis_total ~ s(age, time_since_firstsymp),
  data = climbqol)

# Now expand it to a grid so that persp will work
steps <- 30
age <- with(climbqol, seq(min(age), max(age), length = steps) )
time_since_firstsymp <-  with(climbqol, seq(min(time_since_firstsymp), max(time_since_firstsymp), length = steps) )
newdat <- expand.grid(age = age, time_since_firstsymp = time_since_firstsymp)
MFIS_predictions <- matrix(predict(model, newdat), steps, steps)

p <- persp(age, time_since_firstsymp, MFIS_predictions, theta = 45, col = "cornflowerblue")


# Outside-of-bulk detector using a 95% ellipse (Mahalanobis cutoff)
outside_of_bulk_of_support <- function(newdat,
                                       data,
                                       cols = c("age", "time_since_firstsymp"),
                                       level = 0.95,
                                       robust = FALSE,
                                       ridge = 1e-8) {
  stopifnot(all(cols %in% names(data)), all(cols %in% names(newdat)))
  X <- as.matrix(data[ , cols])
  # center and covariance (optionally robust)
  if (robust) {
    # needs MASS
    if (!requireNamespace("MASS", quietly = TRUE)) stop("Install 'MASS' for robust option.")
    cr <- MASS::cov.rob(X, method = "mcd")
    mu <- cr$center
    S  <- cr$cov
  } else {
    mu <- colMeans(X, na.rm = TRUE)
    S  <- stats::cov(X, use = "pairwise.complete.obs")
  }
  # small ridge in case of near-singularity
  S <- S + diag(ridge, nrow = 2)
  # squared Mahalanobis for candidate points
  m2 <- stats::mahalanobis(x = as.matrix(newdat[ , cols]), center = mu, cov = S)
  cutoff <- stats::qchisq(level, df = 2)
  # TRUE = outside the bulk
  m2 > cutoff
}



outside_of_bulk_of_support_hdr <- function(
    newdat,
    data,
    cols = c("age", "time_since_firstsymp"),
    prob = 0.95,
    gridsize = c(151, 151),   # resolution for finding the HDR cutoff
    H = NULL,                 # optional bandwidth/covariance; if NULL, use Hpi
    transform = TRUE          # optionally standardize to balance scales
) {
  stopifnot(all(cols %in% names(data)), all(cols %in% names(newdat)))
  X <- as.matrix(data[, cols])
  Y <- as.matrix(newdat[, cols])

  # Optionally standardize to reduce bandwidth distortion from different scales
  if (transform) {
    mu <- colMeans(X, na.rm = TRUE)
    sdv <- apply(X, 2, sd)
    sdv[sdv == 0] <- 1
    Xs <- sweep(sweep(X, 2, mu, "-"), 2, sdv, "/")
    Ys <- sweep(sweep(Y, 2, mu, "-"), 2, sdv, "/")
  } else {
    Xs <- X; Ys <- Y
  }

  # Bandwidth (symmetric 2x2 matrix)
  if (is.null(H)) H <- ks::Hpi(Xs)  # plug-in bandwidth (stable default)

  # 1) Fit KDE on a grid to determine HDR cutoff c*
  fit_grid <- ks::kde(x = Xs, H = H, gridsize = gridsize)
  # grid axes and density matrix
  gx <- fit_grid$eval.points[[1]]
  gy <- fit_grid$eval.points[[2]]
  fmat <- fit_grid$estimate
  dx <- mean(diff(gx)); dy <- mean(diff(gy))

  # approximate probability mass per cell
  weights <- as.vector(fmat) * dx * dy  # sums ~ 1
  dens    <- as.vector(fmat)

  # sort by density descending; cumulative mass to find c* for given prob
  ord <- order(dens, decreasing = TRUE)
  cum_mass <- cumsum(weights[ord])
  idx <- which(cum_mass >= prob)[1]
  c_star <- dens[ord][idx]

  # 2) Evaluate KDE at the candidate points (using same H)
  fit_pts <- ks::kde(x = Xs, H = H, eval.points = Ys)
  f_at_pts <- as.vector(fit_pts$estimate)

  # Return logical: TRUE means "outside the bulk"
  outside <- f_at_pts < c_star
  outside
}


# bad_indices <- which(newdat$time_since_firstsymp > newdat$age)
bad_indices <- outside_of_bulk_of_support_hdr(newdat, climbqol,
                                              cols = c('age', 'time_since_firstsymp'))

MFIS_predictions[bad_indices] <- NA

library(rgl)
rgl::clear3d()
persp3d(age, time_since_firstsymp, MFIS_predictions, theta = 45, col = "cornflowerblue", polygon_offset = 1)
surface3d(age, time_since_firstsymp, MFIS_predictions,  front = "lines", back = "lines")
# play3d(spin3d(rpm = 5))
# rgl::points3d(x = climbqol[,c('age', 'time_since_firstsymp', 'mfis_total')], col = "black", pch = 16)

surface_df <- data.frame(
  age = newdat$age,
  time_since_firstsymp = newdat$time_since_firstsymp,
  MFIS_preds = predict(model, newdat))

bad_indices <- outside_of_bulk_of_support_hdr(surface_df, climbqol,
                                              cols = c('age', 'time_since_firstsymp'))

surface_df <- surface_df[! bad_indices, ]

ggplot(
  data = surface_df,
  aes(
    x = age,
    y = time_since_firstsymp,
    fill = MFIS_preds,
    z = MFIS_preds)) +
  geom_tile() +
  geom_contour(color = 'black') +
  scale_fill_viridis_c(option = 'magma')


# packages
library(gratia)

# points within ±5 of each slice (label which slice they’re near)
pts_near <- climbqol %>%
  mutate(slice = case_when(
    abs(time_since_firstsymp - 10) <= 5 ~ "tsf = 10",
    abs(time_since_firstsymp - 20) <= 5 ~ "tsf = 20",
    abs(time_since_firstsymp - 30) <= 5 ~ "tsf = 30",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(slice))


slice_vals <- c(10, 20, 30)
newdat2 <- expand.grid(
  time_since_firstsymp = slice_vals,
  age = age)


newdat$slice <- case_when(
  abs(newdat$time_since_firstsymp - 10) <= 5 ~ "tsf = 10",
  abs(newdat$time_since_firstsymp - 20) <= 5 ~ "tsf = 20",
  abs(newdat$time_since_firstsymp - 30) <= 5 ~ "tsf = 30",
  TRUE ~ NA_character_
) |> factor()

# Predict partial effects
pred <- predict(model, newdata = newdat2, se.fit = TRUE, type = "response")
# Extract the smooth term; mgcv will name it something like "s(age,time_since_firstsymp)"
# smooth_name <- grep("s\\(", colnames(pred$fit), value = TRUE)
newdat2$fit <- pred$fit # pred$fit[, smooth_name]
newdat2$se <- pred$se.fit # [, smooth_name]
newdat2$upper <- newdat2$fit + 2 * newdat2$se
newdat2$lower <- newdat2$fit - 2 * newdat2$se



# Plot it
# Identify points near each slice
pts_near <- climbqol %>%
  mutate(slice = case_when(
    abs(time_since_firstsymp - 10) <= 5 ~ "tsf = 10",
    abs(time_since_firstsymp - 20) <= 5 ~ "tsf = 20",
    abs(time_since_firstsymp - 30) <= 5 ~ "tsf = 30",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(slice))

# Plot it
newdat2 |> filter(! is.na(slice)) |>
  ggplot(aes(x = age, y = fit, color = factor(time_since_firstsymp))) +
  geom_line(size = 1) +
  geom_line(aes(y = upper), linetype = "dashed") +
  geom_line(aes(y = lower), linetype = "dashed") +
  labs(x = "Age", y = "Smooth partial effect",
       title = "Slices of s(age, time_since_firstsymp)",
       color = "time_since_firstsymp") +
  theme_classic() +
  facet_grid(time_since_firstsymp ~ .)


newdat2 |> filter(! is.na(slice)) |>
  mutate(fit = ifelse(age > 66.9, NA, fit)) |>
  ggplot(aes(x = age, y = fit, color = factor(time_since_firstsymp))) +
  geom_line(size = 1) +
  # geom_line(aes(y = upper), linetype = "dashed") +
  # geom_line(aes(y = lower), linetype = "dashed") +
  labs(x = "Age", y = "Smooth partial effect",
       title = "Slices of s(age, time_since_firstsymp)",
       color = "time_since_firstsymp") +
  theme_classic() +
  theme(legend.position = 'bottom')



# age, age_firstsymp -----------------------------------------------

model <- mgcv::gam(
  formula = mfis_total ~ s(age, age_firstsymp),
  data = climbqol, method = 'REML')

# Now expand it to a grid so that persp will work
steps <- 60
age <- with(climbqol, seq(min(age), max(age), length = steps) )
age_firstsymp <-  with(climbqol, seq(min(age_firstsymp), max(age_firstsymp), length = steps) )
newdat <- expand.grid(age = age, age_firstsymp = age_firstsymp)
MFIS_predictions <- matrix(predict(model, newdat), steps, steps)

p <- persp(age, age_firstsymp, MFIS_predictions, theta = 45, col = "cornflowerblue")


# Outside-of-bulk detector using a 95% ellipse (Mahalanobis cutoff)
outside_of_bulk_of_support <- function(newdat,
                                       data,
                                       cols = c("age", "time_since_firstsymp"),
                                       level = 0.95,
                                       robust = FALSE,
                                       ridge = 1e-8) {
  stopifnot(all(cols %in% names(data)), all(cols %in% names(newdat)))
  X <- as.matrix(data[ , cols])
  # center and covariance (optionally robust)
  if (robust) {
    # needs MASS
    if (!requireNamespace("MASS", quietly = TRUE)) stop("Install 'MASS' for robust option.")
    cr <- MASS::cov.rob(X, method = "mcd")
    mu <- cr$center
    S  <- cr$cov
  } else {
    mu <- colMeans(X, na.rm = TRUE)
    S  <- stats::cov(X, use = "pairwise.complete.obs")
  }
  # small ridge in case of near-singularity
  S <- S + diag(ridge, nrow = 2)
  # squared Mahalanobis for candidate points
  m2 <- stats::mahalanobis(x = as.matrix(newdat[ , cols]), center = mu, cov = S)
  cutoff <- stats::qchisq(level, df = 2)
  # TRUE = outside the bulk
  m2 > cutoff
}



outside_of_bulk_of_support_hdr <- function(
    newdat,
    data,
    cols = c("age", "time_since_firstsymp"),
    prob = 0.95,
    gridsize = c(151, 151),   # resolution for finding the HDR cutoff
    H = NULL,                 # optional bandwidth/covariance; if NULL, use Hpi
    transform = TRUE          # optionally standardize to balance scales
) {
  stopifnot(all(cols %in% names(data)), all(cols %in% names(newdat)))
  X <- as.matrix(data[, cols])
  Y <- as.matrix(newdat[, cols])

  # Optionally standardize to reduce bandwidth distortion from different scales
  if (transform) {
    mu <- colMeans(X, na.rm = TRUE)
    sdv <- apply(X, 2, sd)
    sdv[sdv == 0] <- 1
    Xs <- sweep(sweep(X, 2, mu, "-"), 2, sdv, "/")
    Ys <- sweep(sweep(Y, 2, mu, "-"), 2, sdv, "/")
  } else {
    Xs <- X; Ys <- Y
  }

  # Bandwidth (symmetric 2x2 matrix)
  if (is.null(H)) H <- ks::Hpi(Xs)  # plug-in bandwidth (stable default)

  # 1) Fit KDE on a grid to determine HDR cutoff c*
  fit_grid <- ks::kde(x = Xs, H = H, gridsize = gridsize)
  # grid axes and density matrix
  gx <- fit_grid$eval.points[[1]]
  gy <- fit_grid$eval.points[[2]]
  fmat <- fit_grid$estimate
  dx <- mean(diff(gx)); dy <- mean(diff(gy))

  # approximate probability mass per cell
  weights <- as.vector(fmat) * dx * dy  # sums ~ 1
  dens    <- as.vector(fmat)

  # sort by density descending; cumulative mass to find c* for given prob
  ord <- order(dens, decreasing = TRUE)
  cum_mass <- cumsum(weights[ord])
  idx <- which(cum_mass >= prob)[1]
  c_star <- dens[ord][idx]

  # 2) Evaluate KDE at the candidate points (using same H)
  fit_pts <- ks::kde(x = Xs, H = H, eval.points = Ys)
  f_at_pts <- as.vector(fit_pts$estimate)

  # Return logical: TRUE means "outside the bulk"
  outside <- f_at_pts < c_star
  outside
}


bad_indices <- outside_of_bulk_of_support_hdr(newdat, climbqol,
                                              cols = c('age', 'age_firstsymp'))

MFIS_predictions[bad_indices] <- NA

library(rgl)
rgl::clear3d()
persp3d(age, age_firstsymp, MFIS_predictions, theta = 45, col = "cornflowerblue", polygon_offset = 1)
surface3d(age, age_firstsymp, MFIS_predictions,  front = "lines", back = "lines")
# rgl::points3d(x = climbqol[,c('age', 'time_since_firstsymp', 'mfis_total')], col = "black", pch = 16)


# packages
library(gratia)

# points within ±5 of each slice (label which slice they’re near)
pts_near <- climbqol %>%
  mutate(slice = case_when(
    abs(age_firstsymp - 25) <= 5 ~ "afs = 25",
    abs(age_firstsymp - 35) <= 5 ~ "afs = 35",
    abs(age_firstsymp - 40) <= 5 ~ "afs = 40",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(slice))


slice_vals <- c(25, 35, 40)
newdat2 <- expand.grid(
  age_firstsymp = slice_vals,
  age = age)


# newdat$slice <- case_when(
#   abs(newdat$age_firstsymp - 25) <= 5 ~ "afs = 25",
#   abs(newdat$age_firstsymp - 35) <= 5 ~ "afs = 35",
#   abs(newdat$age_firstsymp - 40) <= 5 ~ "afs = 40",
#   TRUE ~ NA_character_
# ) |> factor()

# Predict partial effects
pred <- predict(model, newdata = newdat2, se.fit = TRUE, type = "response")
# Extract the smooth term; mgcv will name it something like "s(age,time_since_firstsymp)"
# smooth_name <- grep("s\\(", colnames(pred$fit), value = TRUE)
newdat2$fit <- pred$fit # pred$fit[, smooth_name]

newdat2[newdat2$age < newdat2$age_firstsymp, 'fit'] <- NA
newdat2[newdat2$age < newdat2$age_firstsymp, 'se'] <- NA

newdat2$se <- pred$se.fit # [, smooth_name]
newdat2$upper <- newdat2$fit + 2 * newdat2$se
newdat2$lower <- newdat2$fit - 2 * newdat2$se

# Plot it
# Identify points near each slice
pts_near <- climbqol %>%
  mutate(slice = case_when(
    abs(time_since_firstsymp - 25) <= 5 ~ "afs = 25",
    abs(time_since_firstsymp - 35) <= 5 ~ "afs = 35",
    abs(time_since_firstsymp - 40) <= 5 ~ "afs = 40",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(slice))

# Plot it
newdat2 |> filter(! is.na(slice)) |>
  ggplot(aes(x = age, y = fit, color = factor(age_firstsymp))) +
  geom_line(size = 1) +
  # geom_line(aes(y = upper), linetype = "dashed") +
  # geom_line(aes(y = lower), linetype = "dashed") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = .08, color = NA) +
  labs(x = "Age", y = "Smooth partial effect",
       title = "Slices of s(age, age_firstsymp)",
       color = "age_firstsymp") +
  theme_classic() +
  facet_grid(age_firstsymp ~ .)


bad_indices <- outside_of_bulk_of_support_hdr(newdat2, climbqol, cols = c('age', 'age_firstsymp'))
newdat2[bad_indices, 'fit'] <- NA
newdat2[bad_indices, 'lower'] <- NA
newdat2[bad_indices, 'upper'] <- NA

newdat2 |> filter(! is.na(slice)) |>
  ggplot(aes(x = age, y = fit,
             color = factor(age_firstsymp),
             fill = factor(age_firstsymp))) +
  geom_line(size = 1) +
  # geom_line(aes(y = upper), linetype = "dashed") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = .08, color = NA) +
  # geom_line(aes(y = lower), linetype = "dashed") +
  labs(x = "Age", y = "MFIS Predictions",
       title = "Slices of s(age, age_firstsymp)",
       color = "age_firstsymp", fill = 'age_firstsymp') +
  xlim(c(24, 75)) +
  ylim(c(15, 35)) +
  theme_classic()
