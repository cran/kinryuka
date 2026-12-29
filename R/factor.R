#' Exploratory factor analysis of an indicator block
#'
#' Runs a varimax-rotated minimum-residual factor analysis over a block of
#' indicators and returns the loadings, the variance accounted for and the
#' correlation-matrix eigenvalues used for a scree inspection. Where
#' \code{\link{compute_vif}} asks whether indicators are redundant, this
#' function asks how they group: it shows empirically which indicators move
#' together, which can be compared with a conceptual grouping into pillars.
#'
#' The computation is delegated to \code{\link[psych]{fa}}, so the \pkg{psych}
#' package must be installed; the function returns a flagged result rather
#' than failing when it is not.
#'
#' @param data A data frame holding the indicators.
#' @param vars Character vector naming the columns to analyse.
#' @param nfactors Integer, number of factors to extract. Capped at one less
#'   than the number of usable variables. Default 3.
#'
#' @return A list. When the analysis succeeds, \code{ok} is \code{TRUE} and
#'   the list also contains \code{fa} (the object returned by
#'   \code{\link[psych]{fa}}), \code{loadings}, \code{var_explained},
#'   \code{eigenvalues}, \code{nfactors_used} and \code{n_vars}. Otherwise
#'   \code{ok} is \code{FALSE} and \code{message} explains why.
#'
#' @examples
#' d <- simulate_ikp(n = 120, seed = 13)
#' vars <- c("rice_yield", "road_density", "poverty_rate",
#'           "clean_water", "stunting", "market_access")
#' res <- run_factor_analysis(d, vars, nfactors = 2)
#' if (res$ok) head(res$loadings)
#'
#' @export
run_factor_analysis <- function(data, vars, nfactors = 3) {
  if (!requireNamespace("psych", quietly = TRUE)) {
    return(list(
      ok = FALSE,
      message = "Package 'psych' is required for factor analysis; install it to use this function."
    ))
  }

  data <- as.data.frame(data)
  vars <- unique(vars[vars %in% names(data)])
  num <- data[, vars, drop = FALSE]
  num <- num[, vapply(
    num,
    function(x) is.numeric(x) && !is.na(sd(x, na.rm = TRUE)) && sd(x, na.rm = TRUE) > 1e-8,
    logical(1)
  ), drop = FALSE]

  if (ncol(num) < 3) {
    return(list(
      ok = FALSE,
      message = "At least 3 varying numeric variables are required for factor analysis."
    ))
  }

  nf <- max(1L, min(as.integer(nfactors), ncol(num) - 1L))
  fit <- tryCatch(
    psych::fa(num, nfactors = nf, rotate = "varimax", fm = "minres"),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (is.null(fit)) {
    fit <- tryCatch(
      suppressWarnings(psych::fa(num, nfactors = nf, rotate = "varimax", fm = "minres")),
      error = function(e) NULL
    )
  }
  if (is.null(fit)) {
    return(list(
      ok = FALSE,
      message = "Factor analysis did not converge; the selected variables may be nearly collinear."
    ))
  }

  load <- as.data.frame(unclass(fit$loadings)[, , drop = FALSE])
  load <- round(load, 3)
  load <- data.frame(variable = rownames(load), load,
                     row.names = NULL, check.names = FALSE)

  var_exp <- tryCatch({
    ve <- as.data.frame(fit$Vaccounted)
    data.frame(statistic = rownames(ve), ve, row.names = NULL, check.names = FALSE)
  }, error = function(e) NULL)

  eig <- tryCatch(
    eigen(cor(num, use = "pairwise.complete.obs"))$values,
    error = function(e) NULL
  )

  list(ok = TRUE, fa = fit, loadings = load, var_explained = var_exp,
       eigenvalues = eig, nfactors_used = nf, n_vars = ncol(num))
}
