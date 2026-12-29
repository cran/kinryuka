#' Great-circle distances between points
#'
#' Computes a matrix of great-circle (haversine) distances in kilometres
#' between two sets of longitude and latitude coordinates. It is used
#' internally by \code{\link{gwcca_local}} so that geographical weighting does
#' not require a spatial package.
#'
#' @param coords A two-column matrix or data frame of longitude and latitude
#'   in decimal degrees, in that order.
#' @param coords2 An optional second set of coordinates in the same format.
#'   Defaults to \code{coords}.
#' @param radius Numeric, the Earth radius in kilometres. Default 6371.0088,
#'   the mean radius of the IUGG sphere.
#'
#' @return A numeric matrix with \code{nrow(coords)} rows and
#'   \code{nrow(coords2)} columns, in kilometres.
#'
#' @examples
#' pts <- cbind(lon = c(106.8, 110.4, 112.7), lat = c(-6.2, -7.0, -7.3))
#' round(gw_distance(pts))
#'
#' @export
gw_distance <- function(coords, coords2 = coords, radius = 6371.0088) {
  a <- as.matrix(coords)
  b <- as.matrix(coords2)
  if (ncol(a) != 2 || ncol(b) != 2) {
    stop("Coordinates must have exactly two columns: longitude then latitude.",
         call. = FALSE)
  }

  rad <- pi / 180
  lon1 <- a[, 1] * rad
  lat1 <- a[, 2] * rad
  lon2 <- b[, 1] * rad
  lat2 <- b[, 2] * rad

  dlon <- outer(lon1, lon2, "-")
  dlat <- outer(lat1, lat2, "-")
  h <- sin(dlat / 2)^2 +
    outer(cos(lat1), cos(lat2), "*") * sin(dlon / 2)^2
  h[h > 1] <- 1
  h[h < 0] <- 0
  2 * radius * asin(sqrt(h))
}

#' Geographical kernel weights
#'
#' Turns a vector of distances into geographical weights using the same two
#' kernels as geographically weighted regression. Under an adaptive bandwidth
#' the kernel is rescaled at every location so that it reaches the
#' \code{bw}-th nearest neighbour, which keeps the effective sample size
#' stable where observations are sparse. Under a fixed bandwidth \code{bw} is
#' a distance in the same units as \code{distances}.
#'
#' @param distances Numeric vector of distances from one location to all
#'   locations.
#' @param bw Bandwidth. The number of nearest neighbours when
#'   \code{adaptive = TRUE}, otherwise a distance.
#' @param kernel Either \code{"bisquare"} (compact support, the default) or
#'   \code{"gaussian"} (positive everywhere).
#' @param adaptive Logical, use an adaptive bandwidth. Default \code{TRUE}.
#'
#' @return A numeric vector of weights, the same length as \code{distances}.
#'
#' @examples
#' d <- c(0, 5, 12, 40, 100)
#' gw_weights(d, bw = 3, kernel = "bisquare")
#' gw_weights(d, bw = 25, kernel = "gaussian", adaptive = FALSE)
#'
#' @export
gw_weights <- function(distances, bw, kernel = c("bisquare", "gaussian"),
                       adaptive = TRUE) {
  kernel <- match.arg(kernel)
  if (adaptive) {
    k <- min(max(1L, as.integer(bw)), length(distances))
    d_max <- sort(distances)[k]
    if (is.na(d_max) || d_max <= 0) {
      positive <- distances[distances > 0]
      d_max <- if (length(positive)) max(positive) else 1e-6
    }
  } else {
    d_max <- bw
    if (is.na(d_max) || d_max <= 0) {
      stop("A fixed bandwidth must be a positive distance.", call. = FALSE)
    }
  }

  if (kernel == "bisquare") {
    ifelse(distances <= d_max, (1 - (distances / d_max)^2)^2, 0)
  } else {
    exp(-0.5 * (distances / d_max)^2)
  }
}

#' Geographically Weighted Canonical Correlation Analysis
#'
#' Estimates, at every location, the leading canonical correlation between two
#' sets of variables. Where geographically weighted regression relates one
#' outcome to several predictors, this relates a whole block of variables to
#' another block, and lets the strength of that multivariate association vary
#' across space.
#'
#' At each location the observations are weighted by a geographical kernel,
#' the weighted cross-covariance matrices are formed, and the leading
#' canonical correlation is obtained as the square root of the largest
#' eigenvalue of \eqn{S_{xx}^{-1} S_{xy} S_{yy}^{-1} S_{yx}}. Both blocks are
#' standardised globally before weighting, and a small ridge term is added to
#' the diagonal of the within-block covariance matrices, so the decomposition
#' stays numerically stable when variables inside one block are strongly
#' correlated. Locations whose weighted covariance matrices cannot be
#' inverted yield \code{NA} rather than an error.
#'
#' As the bandwidth grows and the weights approach uniformity, the local
#' estimates converge on the global canonical correlation from
#' \code{\link[stats]{cancor}}; this is checked in the package tests.
#'
#' @param x A matrix or data frame, the first block of variables.
#' @param y A matrix or data frame, the second block of variables, with the
#'   same number of rows as \code{x}.
#' @param coords A two-column matrix or data frame of longitude and latitude
#'   in decimal degrees, with the same number of rows as \code{x}.
#' @param bw Bandwidth passed to \code{\link{gw_weights}}: a neighbour count
#'   when \code{adaptive = TRUE}, otherwise a distance in kilometres.
#' @param kernel Either \code{"bisquare"} or \code{"gaussian"}.
#' @param adaptive Logical, use an adaptive bandwidth. Default \code{TRUE}.
#' @param ridge Numeric, the ridge term added to the within-block covariance
#'   diagonals, as a multiple of their mean diagonal element. Default
#'   \code{1e-6}.
#'
#' @return A data frame with one row per location and columns
#'   \code{cancor1}, the leading local canonical correlation, and
#'   \code{n_effective}, the number of observations receiving a non-negligible
#'   weight.
#'
#' @references
#' Hotelling, H. (1936). Relations between two sets of variates.
#' \emph{Biometrika}, 28, 321--377. \doi{10.2307/2333955}
#'
#' @examples
#' d <- simulate_ikp(n = 80, seed = 17)
#' res <- gwcca_local(
#'   x = d[, c("rice_yield", "road_density")],
#'   y = d[, c("poverty_rate", "stunting")],
#'   coords = d[, c("lon", "lat")],
#'   bw = 30
#' )
#' summary(res$cancor1)
#'
#' @export
gwcca_local <- function(x, y, coords, bw,
                        kernel = c("bisquare", "gaussian"),
                        adaptive = TRUE, ridge = 1e-6) {
  kernel <- match.arg(kernel)
  xm <- as.matrix(x)
  ym <- as.matrix(y)
  cm <- as.matrix(coords)

  if (nrow(xm) != nrow(ym) || nrow(xm) != nrow(cm)) {
    stop("`x`, `y` and `coords` must have the same number of rows.", call. = FALSE)
  }
  if (ncol(xm) < 1 || ncol(ym) < 1) {
    stop("Both `x` and `y` must have at least one column.", call. = FALSE)
  }

  n <- nrow(xm)
  xs <- scale(xm)
  ys <- scale(ym)
  dist_mat <- gw_distance(cm)

  out <- data.frame(cancor1 = rep(NA_real_, n), n_effective = rep(NA_real_, n))

  for (i in seq_len(n)) {
    w <- gw_weights(dist_mat[i, ], bw = bw, kernel = kernel, adaptive = adaptive)
    sw <- sum(w)
    if (sw <= 1e-8) next

    xc <- sweep(xs, 2, colSums(xs * w) / sw)
    yc <- sweep(ys, 2, colSums(ys * w) / sw)

    sxx <- crossprod(xc, xc * w) / sw
    syy <- crossprod(yc, yc * w) / sw
    sxy <- crossprod(xc, yc * w) / sw

    eps_x <- ridge * mean(diag(sxx))
    eps_y <- ridge * mean(diag(syy))
    sxx_inv <- tryCatch(solve(sxx + diag(eps_x, ncol(xs))), error = function(e) NULL)
    syy_inv <- tryCatch(solve(syy + diag(eps_y, ncol(ys))), error = function(e) NULL)
    if (is.null(sxx_inv) || is.null(syy_inv)) next

    m <- sxx_inv %*% sxy %*% syy_inv %*% t(sxy)
    eig <- tryCatch(eigen(m, symmetric = FALSE, only.values = TRUE),
                    error = function(e) NULL)
    if (is.null(eig)) next

    rho2 <- suppressWarnings(max(Re(eig$values), na.rm = TRUE))
    rho2 <- min(max(rho2, 0), 1)
    out$cancor1[i] <- sqrt(rho2)
    out$n_effective[i] <- sum(w > 1e-4)
  }

  out
}
