
# Input validation and edge-case tests.

make_edge_data <- function() {
  
  set.seed(789)
  
  X <- matrix(
    rnorm(80 * 5),
    nrow = 80,
    ncol = 5
  )
  
  colnames(X) <- paste0("X", seq_len(ncol(X)))
  
  y <- 2 * X[, 1] + rnorm(80)
  
  list(y = y, X = X)
}


test_that("invalid p_max values produce informative errors", {
  
  dat <- make_edge_data()
  
  expect_error(
    spider(dat$y, dat$X, p_max = -1, q = 0.8),
    "p_max"
  )
  
  expect_error(
    spider(dat$y, dat$X, p_max = 100, q = 0.8),
    "p_max"
  )
  
  expect_error(
    spider(dat$y, dat$X, p_max = NA_real_, q = 0.8),
    "p_max"
  )
  
  expect_error(
    spider(dat$y, dat$X, p_max = "invalid", q = 0.8),
    "p_max"
  )
})


test_that("invalid q values produce informative errors", {
  
  dat <- make_edge_data()
  
  for (bad_q in c(-0.1, 1.1, NA_real_, Inf)) {
    
    expect_error(
      spider(dat$y, dat$X, p_max = 3, q = bad_q),
      "q"
    )
  }
})


test_that("invalid candidate caps produce informative errors", {
  
  dat <- make_edge_data()
  
  for (bad_m in c(0, -1, 2.5, NA_real_, Inf)) {
    
    expect_error(
      spider(
        dat$y, dat$X,
        p_max = 3,
        q = 0.8,
        m = bad_m
      ),
      "m"
    )
  }
})


test_that("incompatible response and predictor dimensions are rejected", {
  
  dat <- make_edge_data()
  
  expect_error(
    spider(
      dat$y[-1], dat$X,
      p_max = 3,
      q = 0.8
    ),
    "observations|length|rows|dimension"
  )
})


test_that("invalid predictor and response types are rejected", {
  
  dat <- make_edge_data()
  
  expect_error(
    spider(
      as.character(dat$y), dat$X,
      p_max = 3,
      q = 0.8
    ),
    "y|numeric"
  )
  
  expect_error(
    spider(
      dat$y, as.data.frame(dat$X),
      p_max = 3,
      q = 0.8
    ),
    "X|matrix"
  )
})


test_that("a single candidate retains its matrix dimensions", {
  
  dat <- make_edge_data()
  
  result <- spider(
    dat$y, dat$X,
    p_max = 2,
    q = 0.8,
    m = 1,
    seed = 123
  )
  
  expect_gte(length(result$group), 2)
  
  expect_true(is.matrix(result$group[[2]]))
  
  expect_equal(
    dim(result$group[[2]]),
    c(1, 2)
  )
  
  expect_equal(length(result$criteria[[2]]), 1)
})


test_that("tied criterion values are retained at the threshold", {
  
  dat <- make_edge_data()
  
  constant_criterion <- function(fit) {
    100
  }
  
  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.5,
    m = 100,
    eval_func = constant_criterion
  )
  
  expect_equal(
    sort(as.integer(result$id_screening)),
    seq_len(ncol(dat$X))
  )
  
  for (d in seq_along(result$group)) {
    
    expect_true(all(result$criteria[[d]] == 100))
    
    expect_equal(
      length(result$selected_group[[d]]),
      nrow(result$group[[d]])
    )
  }
})


test_that("search stops cleanly when no expansion is possible", {
  
  dat <- make_edge_data()
  
  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.01,
    m = 100,
    quantile_type = 1
  )
  
  expect_s3_class(result, "spider")
  
  expect_equal(length(result$id_screening), 1)
  
  expect_equal(result$meta$completed_depth, 1)
  
  expect_equal(length(result$group), 1)
  
  expect_true(
    length(result$meta$stopping_reason) > 0
  )
  
  expect_true(
    all(nzchar(result$meta$stopping_reason))
  )
})


test_that("nonfinite candidate scores do not corrupt alignment", {
  
  dat <- make_edge_data()
  
  custom_criterion <- function(fit) {
    
    if (length(stats::coef(fit)) > 2) {
      return(Inf)
    }
    
    stats::AIC(fit)
  }
  
  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.8,
    m = 100,
    eval_func = custom_criterion
  )
  
  expect_s3_class(result, "spider")
  
  for (d in seq_along(result$group)) {
    
    expect_equal(
      nrow(result$group[[d]]),
      length(result$criteria[[d]])
    )
    
    selected <- result$selected_group[[d]]
    
    expect_true(
      all(is.finite(result$criteria[[d]][selected]))
    )
  }
})


test_that("failed candidate evaluations do not corrupt alignment", {
  
  dat <- make_edge_data()
  
  failing_criterion <- function(fit) {
    
    if (length(stats::coef(fit)) > 2) {
      stop("Intentional candidate evaluation failure")
    }
    
    stats::AIC(fit)
  }
  
  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.8,
    m = 100,
    eval_func = failing_criterion
  )
  
  expect_s3_class(result, "spider")
  
  for (d in seq_along(result$group)) {
    
    expect_equal(
      nrow(result$group[[d]]),
      length(result$criteria[[d]])
    )
    
    expect_true(
      all(is.finite(
        result$criteria[[d]][result$selected_group[[d]]]
      ))
    )
  }
})


test_that("decimal p_max does not trigger an undefined warning handler", {
  
  dat <- make_edge_data()
  
  # Regression test for the bug reproduced on December 2.
  # Assumes the documented policy is to round p_max down.
  
  result <- spider(
    dat$y, dat$X,
    p_max = 2.5,
    q = 0.8,
    seed = 123
  )
  
  expect_s3_class(result, "spider")
  
  expect_lte(result$meta$completed_depth, 2)
  
  expect_true(
    any(grepl(
      "p_max",
      result$meta$warnings,
      fixed = TRUE
    ))
  )
})
