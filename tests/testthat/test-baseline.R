
# Reproducible data for baseline algorithm tests.

make_baseline_data <- function() {
  set.seed(123)
  
  X <- matrix(rnorm(100 * 8), nrow = 100, ncol = 8)
  colnames(X) <- paste0("X", seq_len(ncol(X)))
  
  y <- 3 * X[, 1] - 2 * X[, 2] + rnorm(100)
  
  list(y = y, X = X)
}


test_that("spider returns the required S3 object", {
  
  dat <- make_baseline_data()
  
  result <- spider(
    y = dat$y,
    X = dat$X,
    p_max = 3,
    q = 0.75,
    m = 100,
    seed = 123
  )
  
  expect_s3_class(result, "spider")
  
  required <- c(
    "group",
    "criteria",
    "selected_group",
    "id_screening",
    "thresholds",
    "meta"
  )
  
  expect_true(all(required %in% names(result)))
  
  expect_type(result$group, "list")
  expect_type(result$criteria, "list")
  expect_type(result$selected_group, "list")
  expect_type(result$meta, "list")
  
  expect_true(is.numeric(result$thresholds))
})


test_that("all singleton models are evaluated", {
  
  dat <- make_baseline_data()
  
  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.75,
    m = 100
  )
  
  expect_true(is.matrix(result$group[[1]]))
  
  expect_equal(
    nrow(result$group[[1]]),
    ncol(dat$X)
  )
  
  expect_equal(ncol(result$group[[1]]), 1)
  
  expect_equal(
    sort(as.integer(result$group[[1]][, 1])),
    seq_len(ncol(dat$X))
  )
  
  expect_equal(
    length(result$criteria[[1]]),
    ncol(dat$X)
  )
})


test_that("singleton screening uses the empirical quantile", {
  
  dat <- make_baseline_data()
  
  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.75,
    m = 100,
    quantile_type = 1
  )
  
  scores <- result$criteria[[1]]
  
  cutoff <- stats::quantile(
    scores,
    probs = 0.75,
    type = 1,
    names = FALSE
  )
  
  expected <- result$group[[1]][
    scores <= cutoff, 1
  ]
  
  expect_equal(
    sort(as.integer(result$id_screening)),
    sort(as.integer(expected))
  )
})


test_that("stored criterion values match independently fitted models", {
  
  dat <- make_baseline_data()
  
  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.75,
    m = 100,
    eval_func = stats::AIC
  )
  
  for (d in seq_along(result$group)) {
    
    models <- result$group[[d]]
    
    expected <- vapply(
      seq_len(nrow(models)),
      function(i) {
        
        vars <- models[i, ]
        
        model_data <- data.frame(
          y = dat$y,
          dat$X[, vars, drop = FALSE]
        )
        
        stats::AIC(
          stats::lm(y ~ ., data = model_data)
        )
      },
      numeric(1)
    )
    
    expect_equal(
      as.numeric(result$criteria[[d]]),
      expected,
      tolerance = 1e-8
    )
  }
})


test_that("candidate cap is respected after singleton screening", {
  
  dat <- make_baseline_data()
  
  result <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.9,
    m = 3,
    seed = 123
  )
  
  expect_gte(length(result$group), 2)
  
  expect_equal(
    nrow(result$group[[1]]),
    ncol(dat$X)
  )
  
  expect_equal(nrow(result$group[[2]]), 3)
  
  for (d in seq_along(result$group)[-1]) {
    expect_lte(nrow(result$group[[d]]), 3)
  }
})


test_that("search does not exceed the requested maximum dimension", {
  
  dat <- make_baseline_data()
  
  result <- spider(
    dat$y, dat$X,
    p_max = 2,
    q = 0.75,
    m = 100
  )
  
  expect_lte(length(result$group), 2)
  
  expect_lte(result$meta$completed_depth, 2)
})
