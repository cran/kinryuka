#' Launch the interactive food-security application
#'
#' Starts the optional \pkg{shiny} application shipped with the package. The
#' application exposes the collinearity screening, composite index,
#' regularised regression, cluster diagnostic, factor analysis and
#' Geographically Weighted Canonical Correlation Analysis functions through a
#' browser interface, and runs on a simulated data set unless the user
#' uploads a CSV file of their own.
#'
#' The application creates no file in the user's home file space, the working
#' directory or the package directory. Anything it caches goes to
#' \code{\link{kinryuka_cache_dir}}, a subdirectory of \code{\link{tempdir}}
#' that is removed when the session ends, and files offered for download are
#' written to the temporary path supplied by \pkg{shiny} at the moment of the
#' download. The application keeps its state in its own reactive values and
#' does not assign into the global environment.
#'
#' @param launch_browser Logical, open the system browser. Defaults to
#'   \code{interactive()}.
#' @param port Integer port to listen on, or \code{NULL} to let \pkg{shiny}
#'   choose one.
#' @param ... Further arguments passed to \code{\link[shiny]{runApp}}.
#'
#' @return Invoked for its side effect of running the application. Returns
#'   the value of \code{\link[shiny]{runApp}} invisibly, which is reached only
#'   after the application is stopped.
#'
#' @examples
#' # The application takes over the R session, so it is only started
#' # in an interactive one.
#' if (interactive() && requireNamespace("shiny", quietly = TRUE)) {
#'   run_kinryuka_app()
#' }
#'
#' @export
run_kinryuka_app <- function(launch_browser = interactive(), port = NULL, ...) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Package 'shiny' is required to run the application; install it first.",
         call. = FALSE)
  }

  app_dir <- system.file("app", package = "kinryuka")
  if (!nzchar(app_dir) || !dir.exists(app_dir)) {
    stop("The application directory could not be found in the installed package.",
         call. = FALSE)
  }

  invisible(shiny::runApp(
    appDir = app_dir,
    launch.browser = launch_browser,
    port = port,
    ...
  ))
}
