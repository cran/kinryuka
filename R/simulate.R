#' Simulate a district-level food-security data set
#'
#' Generates a reproducible synthetic data set with the shape of the
#' district-level tables the package is designed for: a Food Security Index
#' outcome, a handful of correlated socio-economic and agro-climatic
#' indicators, longitude and latitude within the Indonesian bounding box, and
#' an island-group factor. It exists so that the examples, tests and vignette
#' of this package run without downloading anything and without touching any
#' file on disk.
#'
#' The values are drawn from simple parametric distributions and are
#' \emph{not} observations of any real district. They must not be used for
#' substantive inference about Indonesian food security.
#'
#' @param n Integer, number of districts to simulate. Default 120.
#' @param seed Integer passed to \code{\link{set.seed}} for reproducibility,
#'   or \code{NULL} to leave the random number stream untouched. Default 42.
#'
#' @return A data frame with \code{n} rows and the columns \code{district},
#'   \code{island}, \code{lon}, \code{lat}, \code{ikp}, \code{rice_yield},
#'   \code{road_density}, \code{poverty_rate}, \code{clean_water},
#'   \code{stunting} and \code{market_access}.
#'
#' @examples
#' d <- simulate_ikp(n = 50, seed = 7)
#' str(d)
#' summary(d$ikp)
#'
#' @export
simulate_ikp <- function(n = 120, seed = 42) {
  if (!is.null(seed)) set.seed(seed)
  n <- as.integer(n)
  if (is.na(n) || n < 5L) stop("`n` must be an integer of at least 5.", call. = FALSE)

  island <- factor(sample(
    c("Sumatera", "Jawa-Bali", "Nusa Tenggara", "Kalimantan", "Sulawesi", "Maluku-Papua"),
    size = n, replace = TRUE
  ))
  lon <- stats::runif(n, 95, 141)
  lat <- stats::runif(n, -11, 6)

  rice_yield   <- stats::rnorm(n, 5.1, 0.9)
  road_density <- stats::rgamma(n, shape = 2, scale = 0.6)
  clean_water  <- stats::rnorm(n, 72, 12)
  poverty_rate <- stats::rnorm(n, 13 - 1.1 * road_density - 0.08 * clean_water, 2.5)
  stunting     <- stats::rnorm(n, 10 + 0.9 * poverty_rate, 3)
  market_access <- stats::rnorm(n, 60 + 4 * road_density - 0.2 * abs(lat), 7)

  ikp <- stats::rnorm(
    n,
    mean = 55 + 2.2 * rice_yield - 0.8 * poverty_rate + 0.15 * clean_water +
      0.08 * market_access - 0.25 * stunting,
    sd = 3
  )

  data.frame(
    district = sprintf("District %03d", seq_len(n)),
    island = island,
    lon = round(lon, 4),
    lat = round(lat, 4),
    ikp = round(ikp, 2),
    rice_yield = round(rice_yield, 3),
    road_density = round(road_density, 3),
    poverty_rate = round(poverty_rate, 2),
    clean_water = round(clean_water, 2),
    stunting = round(stunting, 2),
    market_access = round(market_access, 2),
    stringsAsFactors = FALSE
  )
}
