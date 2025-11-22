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
