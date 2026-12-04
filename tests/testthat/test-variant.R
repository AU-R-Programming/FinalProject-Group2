
# Reproducible data for Diversity-SPIDER tests.

make_variant_data <- function() {
  set.seed(321)

  X <- matrix(rnorm(120 * 8), nrow = 120, ncol = 8)
  colnames(X) <- paste0("X", seq_len(ncol(X)))

  y <- 2 * X[, 1] - 1.5 * X[, 2] + X[, 3] + rnorm(120)

  list(y = y, X = X)
}

jaccard_sim <- function(a, b) {
  length(intersect(a, b)) / length(union(a, b))
}


test_that("spider_diversity returns a valid spider object", {

  dat <- make_variant_data()

  result <- spider_diversity(
    dat$y, dat$X,
    p_max = 3, q = 0.75, in_jaccard = 0.5, m = 100, seed = 123
  )

  expect_s3_class(result, "spider")
  expect_equal(result$meta$in_jaccard, 0.5)

  for (d in seq_along(result$group)) {
    n <- nrow(result$group[[d]])

    expect_length(result$criteria[[d]], n)
    expect_length(result$too_similar[[d]], n)

    expect_equal(
      result$excluded_group[[d]],
      result$group[[d]][result$too_similar[[d]], , drop = FALSE]
    )
  }
})


test_that("in_jaccard = 1 reproduces the baseline", {

  dat <- make_variant_data()

  base <- spider(
    dat$y, dat$X, p_max = 3, q = 0.75, m = 40, seed = 7
  )
  variant <- spider_diversity(
    dat$y, dat$X, p_max = 3, q = 0.75, in_jaccard = 1, m = 40, seed = 7
  )

  expect_equal(variant$id_screening, base$id_screening)
  expect_equal(variant$group, base$group)
  expect_equal(variant$criteria, base$criteria)
  expect_equal(variant$selected_group, base$selected_group)
  expect_equal(variant$thresholds, base$thresholds)
  expect_false(any(unlist(variant$too_similar)))
})


test_that("kept candidates are pairwise below the tolerance", {

  dat <- make_variant_data()

  for (tol in c(0.3, 0.5, 0.7)) {

    result <- spider_diversity(
      dat$y, dat$X, p_max = 4, q = 0.75, in_jaccard = tol, m = 100
    )

    for (d in seq_along(result$group)) {
      kept <- result$group[[d]][!result$too_similar[[d]], , drop = FALSE]

      if (nrow(kept) > 1) {
        pairs <- utils::combn(nrow(kept), 2)
        sims <- apply(pairs, 2, function(p) {
          jaccard_sim(kept[p[1], ], kept[p[2], ])
        })
        expect_true(all(sims < tol))
      }
    }
  }
})


test_that("every excluded candidate is too similar to a kept one", {

  dat <- make_variant_data()

  result <- spider_diversity(
    dat$y, dat$X, p_max = 3, q = 0.75, in_jaccard = 0.5, m = 100
  )

  for (d in seq_along(result$group)) {
    g <- result$group[[d]]
    excluded <- which(result$too_similar[[d]])
    kept <- which(!result$too_similar[[d]])

    for (i in excluded) {
      earlier <- kept[kept < i]
      sims <- vapply(earlier, function(k) jaccard_sim(g[i, ], g[k, ]), 0)
      expect_true(any(sims >= 0.5))
    }
  }
})


test_that("retention is applied to the kept candidates only", {

  dat <- make_variant_data()

  result <- spider_diversity(
    dat$y, dat$X, p_max = 3, q = 0.75, in_jaccard = 0.5, m = 100
  )

  for (d in seq_along(result$group)) {
    kept <- !result$too_similar[[d]]
    scores <- result$criteria[[d]]

    cutoff <- stats::quantile(
      scores[kept], probs = 0.75, type = 1, names = FALSE
    )
    expect_equal(result$thresholds[d], cutoff)

    selected <- result$selected_group[[d]]
    expect_true(all(kept[selected]))
    expect_true(all(scores[selected] <= cutoff))
    expect_equal(sort(selected), which(kept & scores <= cutoff))
  }
})


test_that("the variant grows only screened predictors", {

  dat <- make_variant_data()

  result <- spider_diversity(
    dat$y, dat$X, p_max = 3, q = 0.5, in_jaccard = 0.5, m = 100
  )

  for (d in seq_along(result$group)[-1]) {
    expect_true(all(result$group[[d]] %in% result$id_screening))
  }
})


test_that("spider_diversity is reproducible with a fixed seed", {

  dat <- make_variant_data()

  run <- function() {
    spider_diversity(
      dat$y, dat$X, p_max = 3, q = 0.75, in_jaccard = 0.5, m = 20, seed = 99
    )
  }

  expect_equal(run()$group, run()$group)
})


test_that("invalid in_jaccard values are rejected", {

  dat <- make_variant_data()

  for (bad in list(-0.1, 1.5, NA_real_, c(0.2, 0.3), "0.5")) {
    expect_error(
      spider_diversity(
        dat$y, dat$X, p_max = 3, q = 0.75, in_jaccard = bad
      )
    )
  }
})
