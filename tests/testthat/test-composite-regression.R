test_that("pc1_index orients the score positively with the reference", {
  d <- simulate_ikp(n = 120, seed = 606)
  block <- c("clean_water", "market_access", "road_density")

  idx <- pc1_index(d[, block], orient_with = d$ikp)

  expect_length(idx$score, nrow(d))
  expect_gt(cor(idx$score, d$ikp, use = "complete.obs"), 0)
  expect_equal(sum(idx$weights), 1, tolerance = 1e-8)
  expect_true(idx$var_explained > 0 && idx$var_explained <= 1)
})

test_that("pc1_index flips the sign when the reference is reversed", {
  d <- simulate_ikp(n = 100, seed = 707)
  block <- c("clean_water", "market_access")

  up <- pc1_index(d[, block], orient_with = d$ikp)
  down <- pc1_index(d[, block], orient_with = -d$ikp)

  expect_equal(up$score, -down$score, tolerance = 1e-8)
})

test_that("pc1_index propagates missing rows as NA", {
  d <- simulate_ikp(n = 50, seed = 808)
  d$clean_water[c(2, 9)] <- NA

  idx <- pc1_index(d[, c("clean_water", "market_access", "road_density")])

  expect_true(all(is.na(idx$score[c(2, 9)])))
  expect_false(anyNA(idx$score[-c(2, 9)]))
})

test_that("pc1_index errors when orient_with has the wrong length", {
  d <- simulate_ikp(n = 30, seed = 909)

  expect_error(
    pc1_index(d[, c("clean_water", "market_access")], orient_with = 1:5),
    "same length"
  )
})

test_that("run_pcr_ridge recovers the sign of a known effect", {
  d <- simulate_ikp(n = 200, seed = 111)

  fit <- run_pcr_ridge(
    d, y = "ikp",
    x = c("rice_yield", "poverty_rate", "clean_water", "market_access")
  )

  expect_true(fit$ok)
  expect_true(fit$k_best >= 1 && fit$k_best <= fit$p)
  expect_true(fit$r_squared_pcr > 0.5)

  poverty <- fit$coefficients$beta_pcr[fit$coefficients$variable == "poverty_rate"]
  rice <- fit$coefficients$beta_pcr[fit$coefficients$variable == "rice_yield"]
  expect_lt(poverty, 0)
  expect_gt(rice, 0)
})

test_that("run_pcr_ridge refuses insufficient data instead of failing", {
  d <- simulate_ikp(n = 12, seed = 222)

  fit <- run_pcr_ridge(d, y = "ikp", x = c("rice_yield", "poverty_rate"))

  expect_false(fit$ok)
  expect_match(fit$message, "complete cases")
})

test_that("run_pcr_ridge marks an unidentified OLS coefficient", {
  d <- simulate_ikp(n = 120, seed = 333)
  d$mirror <- 100 - d$poverty_rate

  fit <- run_pcr_ridge(
    d, y = "ikp",
    x = c("poverty_rate", "mirror", "rice_yield", "clean_water")
  )

  expect_true(fit$ok)
  expect_true(any(is.na(fit$coefficients$beta_ols)))
  expect_true(any(nzchar(fit$coefficients$note)))
})

test_that("run_pcr_ridge is reproducible for a fixed seed", {
  d <- simulate_ikp(n = 150, seed = 444)
  x <- c("rice_yield", "poverty_rate", "clean_water")

  a <- run_pcr_ridge(d, y = "ikp", x = x, seed = 99)
  b <- run_pcr_ridge(d, y = "ikp", x = x, seed = 99)

  expect_equal(a$k_best, b$k_best)
  expect_equal(a$coefficients$beta_pcr, b$coefficients$beta_pcr)
})
