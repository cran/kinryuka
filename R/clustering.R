#' Adjusted Rand Index between two partitions
#'
#' Computes the Adjusted Rand Index of Hubert and Arabie (1985), the Rand
#' Index corrected for the agreement expected by chance. The index is 1 for
#' identical partitions, approximately 0 for partitions no more similar than
#' two random ones, and can be negative when agreement is below chance.
#'
#' @param a,b Vectors of the same length giving two groupings of the same
#'   units. They are coerced by \code{\link{table}}, so factors, characters
#'   and integers are all accepted and the two partitions need not have the
#'   same number of groups.
#'
#' @return A single numeric value.
#'
#' @references
#' Hubert, L. and Arabie, P. (1985). Comparing partitions.
#' \emph{Journal of Classification}, 2, 193--218.
#' \doi{10.1007/BF01908075}
#'
#' @examples
#' a <- c(1, 1, 1, 2, 2, 2, 3, 3, 3)
#' adjusted_rand_index(a, a)
#' adjusted_rand_index(a, c(1, 1, 2, 2, 2, 3, 3, 3, 3))
#'
#' @export
adjusted_rand_index <- function(a, b) {
  if (length(a) != length(b)) {
    stop("`a` and `b` must have the same length.", call. = FALSE)
  }
  tab <- table(a, b)
  comb2 <- function(x) x * (x - 1) / 2
  s_ij <- sum(comb2(tab))
  s_a <- sum(comb2(rowSums(tab)))
  s_b <- sum(comb2(colSums(tab)))
  n2 <- comb2(sum(tab))
  expected <- s_a * s_b / n2
  denom <- 0.5 * (s_a + s_b) - expected
  if (denom == 0) return(NA_real_)
  (s_ij - expected) / denom
}

#' Test whether a grouping actually separates the outcome
#'
#' Administrative or conceptual groupings of districts are often reported as
#' if they were homogeneous classes. This function asks how much of the
#' variation in an outcome each candidate grouping really accounts for, and
#' how closely it reproduces a purely data-driven partition of the same
#' outcome.
#'
#' For every grouping it reports eta-squared, the between-group share of the
#' outcome's total sum of squares; a Kruskal-Wallis rank sum test, which does
#' not assume normality or equal variances; and the Adjusted Rand Index
#' against a k-means partition of the outcome itself. A grouping with a small
#' eta-squared and an Adjusted Rand Index near zero carries little information
#' about the outcome, however intuitive it looks.
#'
#' @param data A data frame.
#' @param y Character, name of the numeric outcome column.
#' @param groups Character vector naming the grouping columns to evaluate.
#' @param k Integer, number of k-means clusters formed on \code{y} as the
#'   data-driven reference partition. Default 3.
#' @param seed Integer passed to \code{\link{set.seed}} before k-means, or
#'   \code{NULL} to leave the random number stream untouched. Default 1.
#'
#' @return A list with components:
#'   \item{tests}{One row per grouping, with the number of groups,
#'     \code{eta_squared}, the Kruskal-Wallis statistic and p-value, and
#'     \code{ari_vs_kmeans}.}
#'   \item{summary}{One row per group within each grouping, with size, mean,
#'     standard deviation and median of the outcome.}
#'   \item{kmeans}{Size and outcome range of each reference cluster.}
#'   \item{cluster}{Character vector of reference cluster labels, ordered
#'     from the highest to the lowest cluster mean, aligned with the complete
#'     cases used.}
#'
#' @examples
#' d <- simulate_ikp(n = 150, seed = 11)
#' d$tercile <- cut(d$poverty_rate, 3, labels = c("low", "mid", "high"))
#' res <- cluster_factuality(d, y = "ikp", groups = c("island", "tercile"))
#' res$tests
#'
#' @export
cluster_factuality <- function(data, y, groups, k = 3, seed = 1) {
  data <- as.data.frame(data)
  if (!y %in% names(data)) {
    stop("`y` must name a column of `data`.", call. = FALSE)
  }
  groups <- unique(groups[groups %in% names(data)])
  if (!length(groups)) {
    stop("`groups` must name at least one column of `data`.", call. = FALSE)
  }

  d0 <- data[!is.na(data[[y]]), , drop = FALSE]
  if (nrow(d0) < k + 1L) {
    stop("Not enough complete observations of `y` for `k` clusters.", call. = FALSE)
  }

  if (!is.null(seed)) set.seed(seed)
  km <- kmeans(d0[[y]], centers = k, nstart = 25)
  ord <- order(km$centers[, 1], decreasing = TRUE)
  labels <- paste0("C", seq_len(k))[match(km$cluster, ord)]

  grand <- mean(d0[[y]])
  sst <- sum((d0[[y]] - grand)^2)

  tests <- do.call(rbind, lapply(groups, function(g) {
    grp <- as.factor(d0[[g]])
    ssb <- sum(tapply(d0[[y]], grp, function(v) length(v) * (mean(v) - grand)^2))
    kw <- kruskal.test(d0[[y]], grp)
    data.frame(
      grouping = g,
      n_groups = nlevels(droplevels(grp)),
      eta_squared = round(ssb / sst, 3),
      kruskal_h = round(unname(kw$statistic), 1),
      p_value = signif(kw$p.value, 3),
      ari_vs_kmeans = round(adjusted_rand_index(grp, labels), 3),
      stringsAsFactors = FALSE
    )
  }))

  summary_tbl <- do.call(rbind, lapply(groups, function(g) {
    parts <- split(d0[[y]], as.factor(d0[[g]]))
    do.call(rbind, lapply(names(parts), function(nm) {
      v <- parts[[nm]]
      data.frame(
        grouping = g,
        group = nm,
        n = length(v),
        mean = round(mean(v), 2),
        sd = round(sd(v), 2),
        median = round(median(v), 2),
        stringsAsFactors = FALSE
      )
    }))
  }))

  km_tbl <- do.call(rbind, lapply(split(d0[[y]], labels), function(v) {
    data.frame(n = length(v), min = round(min(v), 2),
               max = round(max(v), 2), mean = round(mean(v), 2))
  }))
  km_tbl <- data.frame(cluster = rownames(km_tbl), km_tbl, stringsAsFactors = FALSE)

  row.names(tests) <- NULL
  row.names(summary_tbl) <- NULL
  row.names(km_tbl) <- NULL

  list(tests = tests, summary = summary_tbl, kmeans = km_tbl, cluster = labels)
}
