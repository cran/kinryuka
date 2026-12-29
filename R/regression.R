#' Principal component regression with a ridge benchmark
#'
#' Fits a regression that keeps every selected predictor, including mutually
#' collinear ones, instead of discarding variables. Two estimators are
#' reported side by side:
#'
#' \itemize{
#'   \item Principal component regression. The predictors are standardised,
#'     decomposed, and the number of retained components is chosen by k-fold
#'     cross-validated root mean squared error. The component coefficients are
#'     mapped back to the standardised predictor scale through the rotation
#'     matrix, \eqn{\beta = V_k \gamma}, so they can be read next to the other
#'     estimates.
#'   \item Ridge regression, when \pkg{glmnet} is installed, with the penalty
#'     chosen by cross-validation on the same folds.
#' }
#'
#' Ordinary least squares coefficients are added for reference. Predictors
#' that are exact aliases of the others are not identified by least squares
#' and appear as \code{NA} with a note, which is the expected behaviour rather
#' than a failure; see \code{\link{detect_exact_aliases}}.
#'
#' @param data A data frame holding the outcome and the predictors.
#' @param y Character, name of the outcome column.
#' @param x Character vector naming the predictor columns.
#' @param nfold Integer, number of cross-validation folds. Default 5.
#' @param seed Integer passed to \code{\link{set.seed}} before the folds are
#'   drawn, or \code{NULL} to leave the random number stream untouched.
#'   Default 123.
#'
#' @return A list. When the fit succeeds, \code{ok} is \code{TRUE} and the
#'   list also contains \code{n}, \code{p}, \code{k_best} (components
#'   retained), \code{cv_rmse_pcr} (cross-validated error by number of
#'   components), \code{var_explained}, \code{r_squared_pcr}, \code{ridge}
#'   (\code{NULL} when \pkg{glmnet} is absent) and \code{coefficients}, a data
#'   frame of standardised coefficients from the three estimators. When the
#'   data are insufficient, \code{ok} is \code{FALSE} and \code{message}
#'   explains why.
#'
#' @examples
#' d <- simulate_ikp(n = 150, seed = 5)
#' fit <- run_pcr_ridge(
#'   d,
#'   y = "ikp",
#'   x = c("rice_yield", "poverty_rate", "clean_water", "market_access")
#' )
#' fit$k_best
#' fit$coefficients
#'
#' @export
run_pcr_ridge <- function(data, y, x, nfold = 5, seed = 123) {
  data <- as.data.frame(data)
  if (!y %in% names(data)) {
    stop("`y` must name a column of `data`.", call. = FALSE)
  }
  x <- unique(x[x %in% names(data)])

  d0 <- data[, c(y, x), drop = FALSE]
  d0 <- d0[complete.cases(d0), , drop = FALSE]
  if (nrow(d0) > 0) {
    x <- x[vapply(d0[, x, drop = FALSE],
                  function(v) is.numeric(v) && sd(v) > 1e-12, logical(1))]
  }

  if (length(x) < 2 || nrow(d0) < 30) {
    return(list(
      ok = FALSE,
      message = "At least 2 varying predictors and 30 complete cases are required."
    ))
  }

  yv <- d0[[y]]
  xm <- scale(as.matrix(d0[, x, drop = FALSE]))
  n <- nrow(xm)
  p <- ncol(xm)

  if (!is.null(seed)) set.seed(seed)
  folds <- sample(rep(seq_len(nfold), length.out = n))
  kmax <- min(p, n - 2L, 15L)

  cv_rmse <- vapply(seq_len(kmax), function(k) {
    err <- unlist(lapply(seq_len(nfold), function(f) {
      tr <- folds != f
      mu <- colMeans(xm[tr, , drop = FALSE])
      s <- apply(xm[tr, , drop = FALSE], 2, sd)
      s[s < 1e-12] <- 1
      xtr <- sweep(sweep(xm[tr, , drop = FALSE], 2, mu), 2, s, "/")
      xte <- sweep(sweep(xm[!tr, , drop = FALSE], 2, mu), 2, s, "/")
      pc <- prcomp(xtr, center = FALSE, scale. = FALSE)
      ttr <- pc$x[, seq_len(k), drop = FALSE]
      g <- lm.fit(cbind(1, ttr), yv[tr])$coefficients
      g[is.na(g)] <- 0
      pred <- cbind(1, xte %*% pc$rotation[, seq_len(k), drop = FALSE]) %*% g
      yv[!tr] - pred
    }))
    sqrt(mean(err^2))
  }, numeric(1))

  k_best <- which.min(cv_rmse)
  pc <- prcomp(xm, center = FALSE, scale. = FALSE)
  tk <- pc$x[, seq_len(k_best), drop = FALSE]
  g <- lm.fit(cbind(1, tk), yv)$coefficients
  g[is.na(g)] <- 0
  beta_pcr <- as.numeric(pc$rotation[, seq_len(k_best), drop = FALSE] %*% g[-1])
  fit_pcr <- cbind(1, tk) %*% g
  r2_pcr <- 1 - sum((yv - fit_pcr)^2) / sum((yv - mean(yv))^2)
  var_exp <- sum(pc$sdev[seq_len(k_best)]^2) / sum(pc$sdev^2)

  ridge <- NULL
  has_glmnet <- requireNamespace("glmnet", quietly = TRUE)
  if (has_glmnet) {
    ridge <- tryCatch({
      if (!is.null(seed)) set.seed(seed)
      cvr <- glmnet::cv.glmnet(xm, yv, alpha = 0, nfolds = nfold,
                               foldid = folds, standardize = FALSE)
      b <- as.numeric(coef(cvr, s = "lambda.min"))[-1]
      pr <- as.numeric(predict(cvr, newx = xm, s = "lambda.min"))
      list(
        beta = b,
        lambda = cvr$lambda.min,
        cv_rmse = sqrt(cvr$cvm[cvr$lambda == cvr$lambda.min]),
        r_squared = 1 - sum((yv - pr)^2) / sum((yv - mean(yv))^2)
      )
    }, error = function(e) NULL)
  }

  ols <- tryCatch(as.numeric(coef(lm(yv ~ xm))[-1]),
                  error = function(e) rep(NA_real_, p))

  coefs <- data.frame(
    variable = x,
    beta_pcr = round(beta_pcr, 4),
    beta_ridge = if (!is.null(ridge)) round(ridge$beta, 4) else NA_real_,
    beta_ols = round(ols, 4),
    stringsAsFactors = FALSE
  )
  coefs$note <- ifelse(is.na(coefs$beta_ols),
                       "not identified (exact alias)", "")

  list(
    ok = TRUE,
    n = n,
    p = p,
    k_best = k_best,
    cv_rmse_pcr = cv_rmse,
    var_explained = var_exp,
    r_squared_pcr = r2_pcr,
    ridge = ridge,
    ridge_available = has_glmnet,
    coefficients = coefs
  )
}
