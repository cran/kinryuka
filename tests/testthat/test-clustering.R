test_that("adjusted_rand_index is one for identical partitions", {
  a <- rep(1:4, each = 7)

  expect_equal(adjusted_rand_index(a, a), 1)
  expect_equal(adjusted_rand_index(a, paste0("g", a)), 1)
})

test_that("adjusted_rand_index is near zero for unrelated partitions", {
  set.seed(555)
  a <- sample(1:3, 400, replace = TRUE)
  b <- sample(1:3, 400, replace = TRUE)

  expect_lt(abs(adjusted_rand_index(a, b)), 0.05)
})

test_that("adjusted_rand_index requires equal lengths", {
  expect_error(adjusted_rand_index(1:5, 1:4), "same length")
})

test_that("cluster_factuality separates an informative from an empty grouping", {
  d <- simulate_ikp(n = 240, seed = 666)
  d$by_outcome <- cut(d$ikp, 3, labels = c("low", "mid", "high"))
  d$by_noise <- sample(c("x", "y", "z"), nrow(d), replace = TRUE)

  res <- cluster_factuality(d, y = "ikp", groups = c("by_outcome", "by_noise"))

  eta_outcome <- res$tests$eta_squared[res$tests$grouping == "by_outcome"]
  eta_noise <- res$tests$eta_squared[res$tests$grouping == "by_noise"]
  ari_outcome <- res$tests$ari_vs_kmeans[res$tests$grouping == "by_outcome"]
  ari_noise <- res$tests$ari_vs_kmeans[res$tests$grouping == "by_noise"]

  expect_gt(eta_outcome, 0.7)
  expect_lt(eta_noise, 0.1)
  expect_gt(ari_outcome, ari_noise)
  expect_lt(res$tests$p_value[res$tests$grouping == "by_outcome"], 0.001)
})

test_that("cluster_factuality returns aligned summary and cluster labels", {
  d <- simulate_ikp(n = 90, seed = 777)

  res <- cluster_factuality(d, y = "ikp", groups = "island", k = 3)

  expect_length(res$cluster, nrow(d))
  expect_equal(nrow(res$kmeans), 3L)
  expect_equal(sum(res$kmeans$n), nrow(d))
  expect_setequal(names(res$tests),
                  c("grouping", "n_groups", "eta_squared", "kruskal_h",
                    "p_value", "ari_vs_kmeans"))
  expect_equal(sum(res$summary$n[res$summary$grouping == "island"]), nrow(d))
})

test_that("cluster_factuality validates its inputs", {
  d <- simulate_ikp(n = 40, seed = 888)

  expect_error(cluster_factuality(d, y = "missing", groups = "island"),
               "must name a column")
  expect_error(cluster_factuality(d, y = "ikp", groups = "nope"),
               "at least one column")
})
