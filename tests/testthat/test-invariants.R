
# Structural and mathematical invariants of SPIDER.

make_invariant_data <- function() {
  
  set.seed(456)
  
  X <- matrix(
    rnorm(120 * 10),
    nrow = 120,
    ncol = 10
  )
  
  colnames(X) <- paste0("X", seq_len(ncol(X)))
  
  y <- 2 * X[, 1] - X[, 2] +
    X[, 3] + rnorm(120)
  
  list(y = y, X = X)
}


make_invariant_fit <- function() {
  
  dat <- make_invariant_data()
  
  spider(
    dat$y, dat$X,
    p_max = 4,
    q = 0.8,
    m = 100,
    seed = 123,
    quantile_type = 1
  )
}


test_that("candidate matrices preserve their dimensions", {
  
  result <- make_invariant_fit()
  
  for (d in seq_along(result$group)) {
    
    expect_true(is.matrix(result$group[[d]]))
    
    expect_equal(
      ncol(result$group[[d]]),
      d
    )
  }
})


test_that("criterion values align with candidate rows", {
  
  result <- make_invariant_fit()
  
  expect_equal(
    length(result$criteria),
    length(result$group)
  )
  
  for (d in seq_along(result$group)) {
    
    expect_equal(
      length(result$criteria[[d]]),
      nrow(result$group[[d]])
    )
  }
})


test_that("predictor positions are strictly increasing", {
  
  result <- make_invariant_fit()
  
  for (d in seq_along(result$group)) {
    
    models <- result$group[[d]]
    
    for (i in seq_len(nrow(models))) {
      
      expect_true(
        all(diff(models[i, ]) > 0)
      )
    }
  }
})


test_that("candidate models contain no duplicate subsets", {
  
  result <- make_invariant_fit()
  
  for (d in seq_along(result$group)) {
    
    models <- result$group[[d]]
    
    keys <- apply(
      models,
      1,
      function(row) {
        paste(sort(row), collapse = ",")
      }
    )
    
    expect_equal(anyDuplicated(keys), 0L)
  }
})


test_that("selected row indices are valid", {
  
  result <- make_invariant_fit()
  
  for (d in seq_along(result$group)) {
    
    selected <- result$selected_group[[d]]
    n <- nrow(result$group[[d]])
    
    expect_true(is.numeric(selected))
    expect_null(dim(selected))
    
    expect_true(
      all(selected == floor(selected))
    )
    
    expect_true(
      all(selected >= 1 & selected <= n)
    )
    
    expect_equal(anyDuplicated(selected), 0L)
  }
})


test_that("retained models satisfy empirical quantile thresholds", {
  
  result <- make_invariant_fit()
  
  for (d in seq_along(result$group)) {
    
    scores <- result$criteria[[d]]
    selected <- result$selected_group[[d]]
    
    cutoff <- stats::quantile(
      scores,
      probs = 0.8,
      type = 1,
      names = FALSE
    )
    
    expect_equal(
      as.numeric(result$thresholds[[d]]),
      cutoff
    )
    
    expect_true(
      all(scores[selected] <= cutoff)
    )
    
    expect_equal(
      sort(as.integer(selected)),
      which(scores <= cutoff)
    )
  }
})


test_that("every expanded model has a retained parent", {
  
  result <- make_invariant_fit()
  
  for (d in seq_along(result$group)[-1]) {
    
    candidates <- result$group[[d]]
    
    parents <- result$group[[d - 1]][
      result$selected_group[[d - 1]],
      ,
      drop = FALSE
    ]
    
    for (i in seq_len(nrow(candidates))) {
      
      candidate <- candidates[i, ]
      
      valid_parent <- vapply(
        seq_len(nrow(parents)),
        function(j) {
          all(parents[j, ] %in% candidate)
        },
        logical(1)
      )
      
      expect_true(any(valid_parent))
    }
  }
})


test_that("expanded models use only screened predictors", {
  
  result <- make_invariant_fit()
  
  for (d in seq_along(result$group)[-1]) {
    
    expect_true(
      all(result$group[[d]] %in% result$id_screening)
    )
  }
})


test_that("identical seeds reproduce the same search", {
  
  dat <- make_invariant_data()
  
  first <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.8,
    m = 4,
    seed = 123
  )
  
  second <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.8,
    m = 4,
    seed = 123
  )
  
  expect_identical(first$group, second$group)
  
  expect_equal(first$criteria, second$criteria)
  
  expect_identical(
    first$selected_group,
    second$selected_group
  )
  
  expect_equal(first$thresholds, second$thresholds)
})


test_that("different seeds do not affect an uncapped search", {
  
  dat <- make_invariant_data()
  
  first <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.8,
    m = 10000,
    seed = 123
  )
  
  second <- spider(
    dat$y, dat$X,
    p_max = 3,
    q = 0.8,
    m = 10000,
    seed = 456
  )
  
  expect_identical(first$group, second$group)
  
  expect_equal(first$criteria, second$criteria)
  
  expect_identical(
    first$selected_group,
    second$selected_group
  )
})


test_that("different seeds affect capped candidate sampling", {
  
  dat <- make_invariant_data()
  
  fits <- lapply(
    1:10,
    function(s) {
      spider(
        dat$y, dat$X,
        p_max = 2,
        q = 0.8,
        m = 3,
        seed = s
      )
    }
  )
  
  for (fit in fits) {
    
    expect_equal(
      fit$group[[1]],
      fits[[1]]$group[[1]]
    )
    
    expect_equal(
      fit$criteria[[1]],
      fits[[1]]$criteria[[1]]
    )
    
    expect_equal(
      fit$id_screening,
      fits[[1]]$id_screening
    )
    
    expect_equal(nrow(fit$group[[2]]), 3)
  }
  
  signatures <- vapply(
    fits,
    function(fit) {
      
      keys <- apply(
        fit$group[[2]],
        1,
        paste,
        collapse = ","
      )
      
      paste(sort(keys), collapse = ";")
    },
    character(1)
  )
  
  expect_gt(length(unique(signatures)), 1)
})
