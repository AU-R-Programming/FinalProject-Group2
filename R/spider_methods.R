#' Print a SPIDER model search
#'
#' Displays a concise overview of a fitted SPIDER object.
#'
#' @param x An object of class "spider".
#' @param ... Additional arguments.
#' @return The original SPIDER object, invisibly.
#' @examples
#' fit <- structure(
#'   list(
#'     group = list(matrix(1:3, ncol = 1)),
#'     criteria = list(c(100, 105, 110)),
#'     selected_group = list(c(1L, 2L)),
#'     id_screening = c(1L, 2L),
#'     thresholds = 105,
#'     meta = list(completed_depth = 1L)
#'   ),
#'   class = "spider"
#' )
#' print(fit)
#' @export
print.spider <- function(x, ...) {
  
  evaluated <- vapply(x$group, nrow, integer(1))
  retained <- lengths(x$selected_group)
  
  cat("SPIDER Model Search\n")
  cat("---------------------------\n")
  cat("Completed dimensions:", length(x$group), "\n")
  cat("Screened predictors:", length(x$id_screening), "\n")
  cat("Evaluated models:", sum(evaluated), "\n")
  cat("Retained models:", sum(retained), "\n")
  
  invisible(x)
}


#' Summarize a SPIDER model search
#'
#' Summarizes evaluated models, retained models, criterion
#' values, and retention thresholds by model dimension.
#'
#' @param object An object of class "spider".
#' @param ... Additional arguments.
#' @return A data frame containing search statistics by dimension.
#' @examples
#' fit <- structure(
#'   list(
#'     group = list(matrix(1:3, ncol = 1)),
#'     criteria = list(c(100, 105, 110)),
#'     selected_group = list(c(1L, 2L)),
#'     id_screening = c(1L, 2L),
#'     thresholds = 105,
#'     meta = list(completed_depth = 1L)
#'   ),
#'   class = "spider"
#' )
#' summary(fit)
#' @export
summary.spider <- function(object, ...) {
  
  dimensions <- seq_along(object$group)
  
  best_criterion <- vapply(
    object$criteria,
    function(values) {
      valid <- values[is.finite(values)]
      
      if (length(valid) == 0L) {
        return(NA_real_)
      }
      
      min(valid)
    },
    numeric(1)
  )
  
  data.frame(
    dimension = dimensions,
    evaluated = vapply(object$group, nrow, integer(1)),
    retained = lengths(object$selected_group),
    best_criterion = best_criterion,
    threshold = as.numeric(object$thresholds),
    row.names = NULL
  )
}


#' Plot a SPIDER model search
#'
#' Visualizes the number of evaluated and retained models
#' at each completed model dimension.
#'
#' @param x An object of class "spider".
#' @param ... Additional arguments passed to graphics::barplot().
#' @return The bar positions, invisibly.
#' @examples
#' fit <- structure(
#'   list(
#'     group = list(matrix(1:3, ncol = 1)),
#'     criteria = list(c(100, 105, 110)),
#'     selected_group = list(c(1L, 2L)),
#'     id_screening = c(1L, 2L),
#'     thresholds = 105,
#'     meta = list(completed_depth = 1L)
#'   ),
#'   class = "spider"
#' )
#' plot(fit)
#' @export
plot.spider <- function(x, ...) {
  
  results <- summary(x)
  
  if (nrow(results) == 0L) {
    stop("No completed model dimensions are available to plot.")
  }
  
  counts <- rbind(
    Evaluated = results$evaluated,
    Retained = results$retained
  )
  
  positions <- graphics::barplot(
    counts,
    beside = TRUE,
    names.arg = results$dimension,
    col = c("steelblue", "darkorange"),
    xlab = "Model dimension",
    ylab = "Number of models",
    main = "SPIDER Model Search",
    legend.text = TRUE,
    args.legend = list(
      x = "topright",
      bty = "n"
    ),
    ...
  )
  
  invisible(positions)
}