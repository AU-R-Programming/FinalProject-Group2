
# Construct a controlled SPIDER object for independent testing.
# These tests do not depend on the baseline search algorithm.

make_mock_spider <- function() {

  structure(
    list(
      group = list(
        matrix(1:4, ncol = 1),
        matrix(
          c(1L, 2L,
            1L, 3L,
            2L, 3L),
          ncol = 2,
          byrow = TRUE
        ),
        matrix(c(1L, 2L, 3L), nrow = 1)
      ),

      criteria = list(
        c(150, 155, 160, 170),
        c(140, 145, 150),
        135
      ),

      selected_group = list(
        c(1L, 2L, 3L),
        c(1L, 2L),
        1L
      ),

      id_screening = c(1L, 2L, 3L),

      thresholds = c(160, 145, 135),

      meta = list(
        family = "gaussian",
        p_max = 3,
        q = 0.75,
        seed = 123,
        completed_depth = 3,
        stopping_reason = "Maximum dimension reached",
        warnings = character(0)
      )
    ),
    class = "spider"
  )
}


test_that("print.spider displays correct search information", {

  x <- make_mock_spider()

  expect_output(print(x), "SPIDER Model Search")
  expect_output(print(x), "Completed dimensions: 3")
  expect_output(print(x), "Screened predictors: 3")
  expect_output(print(x), "Evaluated models: 8")
  expect_output(print(x), "Retained models: 6")

  output <- capture.output(result <- withVisible(print(x)))

  expect_identical(result$value, x)
  expect_false(result$visible)
})


test_that("summary.spider returns correct dimension statistics", {

  x <- make_mock_spider()
  result <- summary(x)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 3)

  expect_equal(result$dimension, 1:3)
  expect_equal(result$evaluated, c(4, 3, 1))
  expect_equal(result$retained, c(3, 2, 1))
  expect_equal(result$best_criterion, c(150, 140, 135))
  expect_equal(result$threshold, c(160, 145, 135))
})


test_that("summary handles nonfinite criterion values", {

  x <- make_mock_spider()

  x$criteria[[1]] <- c(150, Inf, NA_real_, 170)

  result <- summary(x)

  expect_equal(result$best_criterion[1], 150)

  x$criteria[[1]] <- rep(Inf, 4)

  result <- summary(x)

  expect_true(is.na(result$best_criterion[1]))
})


test_that("plot.spider produces a valid bar plot", {

  x <- make_mock_spider()

  plot_file <- tempfile(fileext = ".pdf")

  grDevices::pdf(plot_file)

  tryCatch(
    {
      positions <- plot(x)

      expect_true(is.matrix(positions))
      expect_equal(dim(positions), c(2, 3))
    },
    finally = {
      grDevices::dev.off()
      unlink(plot_file)
    }
  )
})


test_that("extract_models returns the required tidy structure", {

  x <- make_mock_spider()
  result <- extract_models(x)

  expect_s3_class(result, "data.frame")

  expect_equal(dim(result), c(8, 5))

  expect_named(
    result,
    c(
      "dimension",
      "predictors",
      "criterion",
      "selected",
      "model_key"
    )
  )

  expect_true(is.list(result$predictors))
  expect_true(is.logical(result$selected))
  expect_true(is.numeric(result$criterion))

  expect_equal(
    lengths(result$predictors),
    result$dimension
  )
})


test_that("extract_models preserves criteria and selection status", {

  x <- make_mock_spider()
  result <- extract_models(x)

  expect_equal(
    result$criterion,
    c(150, 155, 160, 170, 140, 145, 150, 135)
  )

  expect_equal(
    result$selected,
    c(TRUE, TRUE, TRUE, FALSE,
      TRUE, TRUE, FALSE, TRUE)
  )

  expect_equal(sum(result$selected), 6)
  expect_equal(sum(!result$selected), 2)

  expect_equal(min(result$criterion), 135)
})


test_that("extract_models creates canonical model keys", {

  x <- make_mock_spider()
  result <- extract_models(x)

  expect_equal(
    result$model_key,
    c("1", "2", "3", "4",
      "1,2", "1,3", "2,3", "1,2,3")
  )

  expect_equal(anyDuplicated(result$model_key), 0L)

  expect_identical(
    result$predictors[[8]],
    c(1L, 2L, 3L)
  )
})


test_that("extract_models handles a single-row candidate matrix", {

  x <- make_mock_spider()
  result <- extract_models(x)

  final_models <- result[result$dimension == 3, ]

  expect_equal(nrow(final_models), 1)
  expect_equal(final_models$model_key, "1,2,3")
  expect_equal(final_models$criterion, 135)
  expect_true(final_models$selected)
})


test_that("extract_models rejects objects of the wrong class", {

  expect_error(
    extract_models(list()),
    "class 'spider'"
  )

  expect_error(
    extract_models(NULL),
    "class 'spider'"
  )
})


test_that("extract_models detects misaligned criterion values", {

  x <- make_mock_spider()

  x$criteria[[2]] <- c(140, 145)

  expect_error(
    extract_models(x),
    "not aligned"
  )
})


test_that("extract_models detects invalid candidate matrices", {

  x <- make_mock_spider()

  x$group[[2]] <- c(1L, 2L)

  expect_error(
    extract_models(x),
    "Invalid candidate-model matrix"
  )
})
