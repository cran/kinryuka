#' First-principal-component composite index
#'
#' Builds a composite index as the first principal component of a block of
#' standardised indicators. Principal components are only identified up to a
#' sign, which makes a raw score hard to interpret and awkward to reproduce;
#' passing a reference variable to \code{orient_with} fixes the orientation so
#' that the score correlates positively with it.
#'
#' Columns that are non-numeric or constant are dropped before the
#' decomposition. Rows with any missing value among the retained columns
#' receive \code{NA} in the returned score, so the score aligns with the rows
#' of \code{data}.
#'
#' @param data A data frame or matrix of candidate indicators.
#' @param orient_with Optional numeric vector, of length \code{nrow(data)},
#'   whose positive correlation with the score defines the sign convention.
#'   \code{NULL}, the default, leaves the sign as returned by
#'   \code{\link[stats]{prcomp}}.
#'
#' @return A list with components:
#'   \item{score}{Numeric vector of length \code{nrow(data)}, the composite.}
#'   \item{loadings}{Named numeric vector of first-component loadings.}
#'   \item{weights}{Absolute loadings rescaled to sum to one.}
#'   \item{var_explained}{Share of total variance taken by the first
#'     component.}
#'
#' @examples
#' d <- simulate_ikp(n = 90, seed = 3)
#' block <- c("clean_water", "market_access", "road_density")
#' idx <- pc1_index(d[, block], orient_with = d$ikp)
#' round(idx$var_explained, 3)
#' round(idx$weights, 3)
#'
#' @export
pc1_index <- function(data, orient_with = NULL) {
  m <- as.data.frame(data)
  n <- nrow(m)
  m <- m[, vapply(
    m,
    function(x) is.numeric(x) && !is.na(sd(x, na.rm = TRUE)) && sd(x, na.rm = TRUE) > 1e-12,
    logical(1)
  ), drop = FALSE]

  score <- rep(NA_real_, n)
  if (ncol(m) < 2) {
    return(list(score = score, loadings = NULL, weights = NULL,
                var_explained = NA_real_))
  }

  ok <- complete.cases(m)
  if (sum(ok) < 3) {
    return(list(score = score, loadings = NULL, weights = NULL,
                var_explained = NA_real_))
  }

  pc <- prcomp(m[ok, , drop = FALSE], center = TRUE, scale. = TRUE)
  sc <- pc$x[, 1]
  ld <- pc$rotation[, 1]

  if (!is.null(orient_with)) {
    if (length(orient_with) != n) {
      stop("`orient_with` must have the same length as `nrow(data)`.", call. = FALSE)
    }
    r <- suppressWarnings(cor(sc, orient_with[ok], use = "complete.obs"))
    if (!is.na(r) && r < 0) {
      sc <- -sc
      ld <- -ld
    }
  }

  score[ok] <- sc
  list(
    score = score,
    loadings = ld,
    weights = abs(ld) / sum(abs(ld)),
    var_explained = (pc$sdev[1]^2) / sum(pc$sdev^2)
  )
}
