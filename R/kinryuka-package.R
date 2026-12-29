#' kinryuka: Spatial Analytics Toolkit for Food Security Index Modelling
#'
#' Regional food-security analytics built around the Food Security Index
#' (Indeks Ketahanan Pangan) of Indonesian districts. The package groups
#' five families of tools that are normally needed together when a composite
#' regional index is built from a large block of candidate indicators:
#'
#' \describe{
#'   \item{Collinearity screening}{\code{\link{detect_exact_aliases}} finds
#'     exact linear dependencies by pivoted QR decomposition, and
#'     \code{\link{compute_vif}} reports variance inflation factors.}
#'   \item{Composite construction}{\code{\link{pc1_index}} builds a
#'     first-principal-component index with a reproducible sign convention.}
#'   \item{Regularised regression}{\code{\link{run_pcr_ridge}} fits principal
#'     component regression with a cross-validated number of components and,
#'     when \pkg{glmnet} is installed, a ridge benchmark.}
#'   \item{Cluster diagnostics}{\code{\link{cluster_factuality}} and
#'     \code{\link{adjusted_rand_index}} test whether an administrative or
#'     conceptual grouping actually separates the outcome.}
#'   \item{Local multivariate association}{\code{\link{gwcca_local}} implements
#'     Geographically Weighted Canonical Correlation Analysis with bisquare or
#'     Gaussian kernels.}
#' }
#'
#' None of the functions write to the file system. The optional
#' \pkg{shiny} application started by \code{\link{run_kinryuka_app}} caches
#' downloads under \code{\link{kinryuka_cache_dir}}, which is a session
#' directory inside \code{\link{tempdir}}.
#'
#' @references
#' Hubert, L. and Arabie, P. (1985). Comparing partitions.
#' \emph{Journal of Classification}, 2, 193--218.
#' \doi{10.1007/BF01908075}
#'
#' @keywords internal
#' @importFrom stats as.formula coef complete.cases cor kmeans kruskal.test
#' @importFrom stats lm lm.fit median prcomp predict sd
"_PACKAGE"

#' Session cache directory used by the package
#'
#' Returns the directory the optional 'shiny' application uses to cache
#' downloaded layers. The location is a subdirectory of \code{\link{tempdir}},
#' so nothing is ever written to the user's home file space, the working
#' directory or the package installation directory.
#'
#' The directory is created on first use only when \code{create = TRUE}.
#'
#' @param create Logical. Create the directory if it does not exist yet.
#'   Defaults to \code{FALSE}, so that merely asking for the path has no
#'   side effect.
#'
#' @return A length-one character vector with the cache path.
#'
#' @examples
#' # A path inside the session temporary directory; nothing is created here.
#' kinryuka_cache_dir()
#'
#' # Create it explicitly when a file really has to be cached.
#' d <- kinryuka_cache_dir(create = TRUE)
#' dir.exists(d)
#'
#' @export
kinryuka_cache_dir <- function(create = FALSE) {
  path <- file.path(tempdir(), "kinryuka-cache")
  if (isTRUE(create) && !dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
  path
}
