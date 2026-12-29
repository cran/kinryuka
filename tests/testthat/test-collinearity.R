test_that("compute_vif flags an exact alias as infinite", {
  d <- simulate_ikp(n = 80, seed = 101)
  d$mirror <- 100 - d$poverty_rate

  res <- compute_vif(d, c("poverty_rate", "mirror", "rice_yield"))

  expect_s3_class(res, "data.frame")
  expect_setequal(names(res), c("variable", "vif", "status"))
  expect_true(any(is.infinite(res$vif)))
  expect_true(all(res$status[is.infinite(res$vif)] == "perfect"))
})

test_that("compute_vif is near one for independent columns", {
  set.seed(202)
  d <- data.frame(a = rnorm(200), b = rnorm(200), c = rnorm(200))

  res <- compute_vif(d, c("a", "b", "c"))

  expect_equal(nrow(res), 3L)
  expect_true(all(res$vif < 1.2))
  expect_true(all(res$status == "ok"))
})

test_that("compute_vif returns an empty frame when fewer than two usable columns", {
  d <- data.frame(a = rnorm(20), b = rep(1, 20), txt = letters[1:20])

  res <- compute_vif(d, c("a", "b", "txt"))

  expect_equal(nrow(res), 0L)
})

test_that("detect_exact_aliases keeps the earlier variable and explains the drop", {
  d <- simulate_ikp(n = 60, seed = 303)
  d$share_a <- d$poverty_rate
  d$share_b <- 100 - d$poverty_rate

  res <- detect_exact_aliases(d, c("share_a", "share_b", "rice_yield"))

  expect_true("share_a" %in% res$keep)
  expect_true("share_b" %in% res$drop)
  expect_equal(
    res$report$r_squared[res$report$variable == "share_b"], 1,
    tolerance = 1e-6
  )
  expect_match(
    res$report$reason[res$report$variable == "share_b"],
    "exact linear combination"
  )
})

test_that("detect_exact_aliases reports constant columns separately", {
  d <- simulate_ikp(n = 40, seed = 404)
  d$flat <- 7

  res <- detect_exact_aliases(d, c("rice_yield", "poverty_rate", "flat"))

  expect_true("flat" %in% res$drop)
  expect_equal(res$report$reason[res$report$variable == "flat"],
               "constant across units")
})

test_that("detect_exact_aliases keeps everything when columns are independent", {
  set.seed(505)
  d <- data.frame(a = rnorm(100), b = rnorm(100), c = rnorm(100))

  res <- detect_exact_aliases(d, c("a", "b", "c"))

  expect_setequal(res$keep, c("a", "b", "c"))
  expect_length(res$drop, 0L)
})
