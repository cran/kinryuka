#' Variance inflation factors for a set of indicators
#'
#' Computes the variance inflation factor of every selected variable from the
#' auxiliary regression of that variable on all the other selected variables,
#' \eqn{VIF_j = 1 / (1 - R^2_j)}. Non-numeric and constant columns are dropped
#' before the auxiliary regressions are run. Variables that are an exact linear
#' combination of the others receive an infinite factor rather than an error;
#' use \code{\link{detect_exact_aliases}} to find out which combination
#' reproduces them.
#'
#' @param data A data frame holding the indicators.
#' @param vars Character vector naming the columns of \code{data} to screen.
#'
#' @return A data frame with one row per usable variable, sorted by decreasing
#'   \code{vif}, and columns:
#'   \item{variable}{Indicator name.}
#'   \item{vif}{Variance inflation factor, \code{Inf} for an exact alias.}
#'   \item{status}{One of \code{"ok"} (below 5), \code{"watch"} (5 to 10),
#'     \code{"high"} (above 10) and \code{"perfect"} (exact collinearity).}
#'
#' @seealso \code{\link{detect_exact_aliases}} for exact dependencies.
#'
#' @examples
#' d <- simulate_ikp(n = 80, seed = 1)
#' compute_vif(d, c("rice_yield", "road_density", "poverty_rate"))
#'
#' @export
compute_vif <- function(data, vars) {
  data <- as.data.frame(data)
  vars <- unique(vars[vars %in% names(data)])
  num <- data[, vars, drop = FALSE]
  usable <- vapply(
    num,
    function(x) is.numeric(x) && !is.na(sd(x, na.rm = TRUE)) && sd(x, na.rm = TRUE) > 1e-8,
    logical(1)
  )
  num <- num[, usable, drop = FALSE]

  empty <- data.frame(
    variable = character(0),
    vif = numeric(0),
    status = character(0),
    stringsAsFactors = FALSE
  )
  if (ncol(num) < 2) {
    return(empty)
  }

  vif_vals <- vapply(names(num), function(v) {
    others <- setdiff(names(num), v)
    form <- as.formula(
      paste0("`", v, "` ~ ", paste0("`", others, "`", collapse = " + "))
    )
    r2 <- tryCatch(summary(lm(form, data = num))$r.squared,
                   error = function(e) NA_real_)
    if (is.na(r2) || r2 >= 1 - 1e-6) Inf else 1 / (1 - r2)
  }, numeric(1))

  status <- ifelse(
    is.infinite(vif_vals), "perfect",
    ifelse(vif_vals > 10, "high", ifelse(vif_vals > 5, "watch", "ok"))
  )

  out <- data.frame(
    variable = names(vif_vals),
    vif = round(unname(vif_vals), 3),
    status = status,
    stringsAsFactors = FALSE
  )
  out <- out[order(-out$vif), , drop = FALSE]
  row.names(out) <- NULL
  out
}

#' Detect exact linear aliases by pivoted QR decomposition
#'
#' Identifies variables that are an exact linear combination of the others,
#' which is a stronger statement than a high pairwise correlation. The selected
#' columns are standardised and submitted to a pivoted QR decomposition; the
#' rank of the resulting factorisation gives a maximal set of linearly
#' independent columns. Variables listed earlier in \code{vars} are kept in
#' preference to later ones, so the caller controls which member of an alias
#' group survives.
#'
#' Because a dropped variable is by construction an exact linear function of
#' the retained ones, removing it discards no information and introduces no
#' omitted-variable bias.
#'
#' @param data A data frame holding the indicators.
#' @param vars Character vector naming the columns to screen, in order of
#'   decreasing preference for being retained.
#' @param tol Numeric tolerance passed to \code{\link[base]{qr}} when the rank
#'   is determined. Default \code{1e-7}.
#'
#' @return A list with components:
#'   \item{keep}{Character vector of linearly independent variables.}
#'   \item{drop}{Character vector of exact aliases and constant columns.}
#'   \item{report}{A data frame with one row per dropped variable, giving the
#'     reason, the leading coefficients of the reproducing linear combination
#'     and its \eqn{R^2}.}
#'
#' @seealso \code{\link{compute_vif}} for approximate collinearity.
#'
#' @examples
#' d <- simulate_ikp(n = 60, seed = 2)
#' # share_b is, by construction, 100 minus share_a
#' d$share_a <- d$poverty_rate
#' d$share_b <- 100 - d$poverty_rate
#' res <- detect_exact_aliases(d, c("share_a", "share_b", "rice_yield"))
#' res$keep
#' res$report
#'
#' @export
detect_exact_aliases <- function(data, vars, tol = 1e-7) {
  data <- as.data.frame(data)
  vars <- unique(vars[vars %in% names(data)])
  x <- data[, vars, drop = FALSE]
  x <- x[complete.cases(x), , drop = FALSE]

  constant <- names(x)[vapply(
    x,
    function(v) !is.numeric(v) || is.na(sd(v)) || sd(v) <= 1e-12,
    logical(1)
  )]
  usable <- setdiff(names(x), constant)

  empty <- data.frame(
    variable = character(0),
    reason = character(0),
    r_squared = numeric(0),
    stringsAsFactors = FALSE
  )
  if (length(usable) < 2) {
    report <- empty
    if (length(constant)) {
      report <- data.frame(
        variable = constant,
        reason = "constant across units",
        r_squared = NA_real_,
        stringsAsFactors = FALSE
      )
    }
    return(list(keep = usable, drop = constant, report = report))
  }

  z <- scale(as.matrix(x[, usable, drop = FALSE]))
  decomp <- qr(z, tol = tol)
  pivot_keep <- usable[sort(decomp$pivot[seq_len(decomp$rank)])]
  keep <- usable[usable %in% pivot_keep]
  dropped <- setdiff(usable, keep)

  rows <- lapply(dropped, function(v) {
    fit <- lm.fit(cbind(1, z[, keep, drop = FALSE]), z[, v])
    cf <- fit$coefficients[-1]
    cf[is.na(cf)] <- 0
    names(cf) <- keep
    big <- cf[abs(cf) > 1e-6]
    big <- big[order(-abs(big))]
    big <- big[seq_len(min(4L, length(big)))]
    rss <- sum(fit$residuals^2)
    tss <- sum((z[, v] - mean(z[, v]))^2)
    data.frame(
      variable = v,
      reason = paste0(
        "exact linear combination of: ",
        paste(sprintf("%s (%.3f)", names(big), big), collapse = ", ")
      ),
      r_squared = round(1 - rss / tss, 6),
      stringsAsFactors = FALSE
    )
  })

  report <- if (length(rows)) do.call(rbind, rows) else empty
  if (length(constant)) {
    report <- rbind(report, data.frame(
      variable = constant,
      reason = "constant across units",
      r_squared = NA_real_,
      stringsAsFactors = FALSE
    ))
  }
  row.names(report) <- NULL

  list(keep = keep, drop = c(dropped, constant), report = report)
}
