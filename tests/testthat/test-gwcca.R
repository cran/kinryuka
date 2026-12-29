test_that("gw_distance reproduces a known great-circle distance", {
  # Jakarta (106.8272 E, 6.1751 S) to Surabaya (112.7521 E, 7.2575 S):
  # about 664 km along a great circle.
  pts <- cbind(lon = c(106.8272, 112.7521), lat = c(-6.1751, -7.2575))

  d <- gw_distance(pts)

  expect_equal(dim(d), c(2L, 2L))
  expect_equal(diag(d), c(0, 0))
  expect_equal(d[1, 2], d[2, 1])
  expect_equal(d[1, 2], 664, tolerance = 0.02)
})

test_that("gw_distance rejects coordinates that are not two columns", {
  expect_error(gw_distance(matrix(1:9, ncol = 3)), "two columns")
})

test_that("gw_weights behaves as the kernels require", {
  d <- c(0, 5, 12, 40, 100)

  bi <- gw_weights(d, bw = 3, kernel = "bisquare")
  expect_equal(bi[1], 1)
  expect_true(all(diff(bi) <= 0))
  expect_equal(bi[5], 0)

  ga <- gw_weights(d, bw = 25, kernel = "gaussian", adaptive = FALSE)
  expect_equal(ga[1], 1)
  expect_true(all(ga > 0))
  expect_true(all(diff(ga) < 0))
})

test_that("gw_weights rejects a non-positive fixed bandwidth", {
  expect_error(gw_weights(c(1, 2), bw = 0, adaptive = FALSE), "positive distance")
})

test_that("gwcca_local converges on stats::cancor under near-uniform weights", {
  d <- simulate_ikp(n = 70, seed = 1212)
  x <- d[, c("rice_yield", "road_density")]
  y <- d[, c("poverty_rate", "stunting")]

  global <- stats::cancor(scale(as.matrix(x)), scale(as.matrix(y)))$cor[1]

  # A fixed Gaussian bandwidth far larger than the study area makes every
  # weight essentially one, so the local estimates must reproduce the global
  # canonical correlation.
  local <- gwcca_local(x, y, coords = d[, c("lon", "lat")],
                       bw = 1e7, kernel = "gaussian", adaptive = FALSE)

  expect_equal(mean(local$cancor1), global, tolerance = 0.002)
  expect_lt(stats::sd(local$cancor1), 1e-6)
})

test_that("gwcca_local returns correlations in range with an adaptive kernel", {
  d <- simulate_ikp(n = 80, seed = 1313)

  res <- gwcca_local(
    x = d[, c("rice_yield", "road_density")],
    y = d[, c("poverty_rate", "stunting")],
    coords = d[, c("lon", "lat")],
    bw = 25
  )

  expect_equal(nrow(res), nrow(d))
  expect_setequal(names(res), c("cancor1", "n_effective"))
  finite <- res$cancor1[!is.na(res$cancor1)]
  expect_true(length(finite) > 0)
  expect_true(all(finite >= 0 & finite <= 1))
  expect_true(all(res$n_effective[!is.na(res$n_effective)] >= 1))
})

test_that("gwcca_local validates dimensions", {
  d <- simulate_ikp(n = 30, seed = 1414)

  expect_error(
    gwcca_local(d[, c("rice_yield", "road_density")],
                d[1:10, c("poverty_rate", "stunting")],
                d[, c("lon", "lat")], bw = 10),
    "same number of rows"
  )
})
