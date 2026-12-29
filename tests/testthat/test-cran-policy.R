# Regression tests for the two CRAN policy points raised in review:
# no writing outside tempdir(), and no modification of .GlobalEnv.

test_that("kinryuka_cache_dir lives in tempdir and is not created unasked", {
  path <- kinryuka_cache_dir()

  expect_length(path, 1L)
  expect_true(startsWith(normalizePath(dirname(path), mustWork = FALSE),
                         normalizePath(tempdir(), mustWork = FALSE)))

  unlink(path, recursive = TRUE)
  expect_false(dir.exists(kinryuka_cache_dir()))

  created <- kinryuka_cache_dir(create = TRUE)
  expect_true(dir.exists(created))
  unlink(created, recursive = TRUE)
})

test_that("no exported function writes into the working directory or home", {
  d <- simulate_ikp(n = 60, seed = 1515)
  vars <- c("rice_yield", "road_density", "poverty_rate", "clean_water")

  wd_before <- sort(list.files(getwd(), all.files = TRUE, recursive = TRUE))
  home_before <- sort(list.files(path.expand("~"), all.files = TRUE))

  compute_vif(d, vars)
  detect_exact_aliases(d, vars)
  pc1_index(d[, vars], orient_with = d$ikp)
  run_pcr_ridge(d, y = "ikp", x = vars)
  cluster_factuality(d, y = "ikp", groups = "island")
  adjusted_rand_index(d$island, d$island)
  gwcca_local(d[, vars[1:2]], d[, vars[3:4]],
              coords = d[, c("lon", "lat")], bw = 20)
  llm_advice("nothing is sent without a key", api_key = "")

  expect_equal(sort(list.files(getwd(), all.files = TRUE, recursive = TRUE)),
               wd_before)
  expect_equal(sort(list.files(path.expand("~"), all.files = TRUE)),
               home_before)
})

test_that("no exported function creates or alters objects in .GlobalEnv", {
  d <- simulate_ikp(n = 50, seed = 1616)
  vars <- c("rice_yield", "road_density", "poverty_rate", "clean_water")

  before <- sort(ls(envir = globalenv(), all.names = TRUE))

  compute_vif(d, vars)
  detect_exact_aliases(d, vars)
  pc1_index(d[, vars])
  run_pcr_ridge(d, y = "ikp", x = vars)
  cluster_factuality(d, y = "ikp", groups = "island")
  run_factor_analysis(d, vars, nfactors = 2)
  gwcca_local(d[, vars[1:2]], d[, vars[3:4]],
              coords = d[, c("lon", "lat")], bw = 20)
  kinryuka_cache_dir()

  expect_equal(sort(ls(envir = globalenv(), all.names = TRUE)), before)
})

test_that("the shipped application contains no global assignment or fixed path", {
  app <- system.file("app", "app.R", package = "kinryuka")
  skip_if(!nzchar(app) || !file.exists(app), "application file not installed")

  src <- readLines(app, warn = FALSE)
  code <- src[!grepl("^\\s*#", src)]

  expect_false(any(grepl("\\.GlobalEnv|globalenv\\(\\)", code)))
  expect_false(any(grepl("<<-", code)))
  expect_false(any(grepl("setwd\\(|getwd\\(\\)", code)))
  expect_false(any(grepl("path\\.expand\\(\\s*[\"']~", code)))
  expect_false(any(grepl("file\\.path\\(\\s*[\"']~", code)))
})

test_that("llm_advice sends nothing and reports why when no key is present", {
  res <- llm_advice("a prompt", api_key = "")

  expect_false(res$ok)
  expect_true(is.na(res$text))
  expect_match(res$message, "No API key")
})
