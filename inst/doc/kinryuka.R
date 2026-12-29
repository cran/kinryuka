## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
library(kinryuka)

## ----data---------------------------------------------------------------------
districts <- simulate_ikp(n = 200, seed = 2024)
indicators <- c("rice_yield", "road_density", "poverty_rate",
                "clean_water", "stunting", "market_access")
str(districts[, c("district", "ikp", indicators)])

## ----aliases------------------------------------------------------------------
districts$non_poor_rate <- 100 - districts$poverty_rate

alias <- detect_exact_aliases(
  districts,
  c("poverty_rate", "non_poor_rate", indicators)
)
alias$keep
alias$report

## ----vif----------------------------------------------------------------------
compute_vif(districts, indicators)

## ----pcr----------------------------------------------------------------------
fit <- run_pcr_ridge(districts, y = "ikp", x = indicators)
fit$k_best
round(fit$r_squared_pcr, 3)
fit$coefficients

## ----pc1----------------------------------------------------------------------
access <- pc1_index(
  districts[, c("road_density", "market_access", "clean_water")],
  orient_with = districts$ikp
)
round(access$var_explained, 3)
round(access$weights, 3)

## ----clusters-----------------------------------------------------------------
districts$tercile <- cut(districts$poverty_rate, 3,
                         labels = c("low", "mid", "high"))
fact <- cluster_factuality(districts, y = "ikp",
                           groups = c("island", "tercile"))
fact$tests

## ----gwcca--------------------------------------------------------------------
local_cor <- gwcca_local(
  x = districts[, c("rice_yield", "road_density")],
  y = districts[, c("poverty_rate", "stunting")],
  coords = districts[, c("lon", "lat")],
  bw = 40
)
summary(local_cor$cancor1)

## ----global-check-------------------------------------------------------------
global <- stats::cancor(
  scale(as.matrix(districts[, c("rice_yield", "road_density")])),
  scale(as.matrix(districts[, c("poverty_rate", "stunting")]))
)$cor[1]

wide <- gwcca_local(
  x = districts[, c("rice_yield", "road_density")],
  y = districts[, c("poverty_rate", "stunting")],
  coords = districts[, c("lon", "lat")],
  bw = 1e7, kernel = "gaussian", adaptive = FALSE
)

round(c(global = global, local_mean = mean(wide$cancor1)), 4)

