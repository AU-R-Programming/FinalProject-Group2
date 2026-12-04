
#' Extract evaluated models from a SPIDER object
#'
#' Converts a SPIDER model search into a tidy data frame
#' containing one row per evaluated candidate model.
#'
#' @param x An object of class "spider".
#'
#' @return A data frame with the following columns:
#' \describe{
#'   \item{dimension}{Number of predictors in the model.}
#'   \item{predictors}{List-column of integer predictor positions.}
#'   \item{criterion}{Model evaluation criterion.}
#'   \item{selected}{Whether the model was retained.}
#'   \item{model_key}{Canonical comma-separated predictor key.}
#' }
#'
#'#' @examples
#' \dontrun{
#' X <- as.matrix(mtcars[, 2:8])
#' y <- mtcars$mpg
#'
#' fit <- spider(y, X, p_max = 3, q = 0.5, seed = 123)
#' models <- extract_models(fit)
#' head(models)
#' }
#' 
#' @export
extract_models <- function(x) {
  
  if (!inherits(x, "spider")) {
    stop("x must be an object of class 'spider'.")
  }
  
  results <- data.frame(
    dimension = integer(0),
    predictors = I(list()),
    criterion = numeric(0),
    selected = logical(0),
    model_key = character(0)
  )
  
  for (d in seq_along(x$group)) {
    
    models <- x$group[[d]]
    scores <- x$criteria[[d]]
    retained <- x$selected_group[[d]]
    
    if (!is.matrix(models) || ncol(models) != d) {
      stop("Invalid candidate-model matrix at dimension ", d, ".")
    }
    
    if (length(scores) != nrow(models)) {
      stop("Criteria and model rows are not aligned at dimension ", d, ".")
    }
    
    if (nrow(models) == 0L) {
      next
    }
    
    predictor_sets <- lapply(
      seq_len(nrow(models)),
      function(i) {
        sort(as.integer(models[i, ]))
      }
    )
    
    model_keys <- vapply(
      predictor_sets,
      function(predictors) {
        paste(predictors, collapse = ",")
      },
      character(1)
    )
    
    dimension_results <- data.frame(
      dimension = rep.int(d, nrow(models)),
      predictors = I(predictor_sets),
      criterion = as.numeric(scores),
      selected = seq_len(nrow(models)) %in% retained,
      model_key = model_keys,
      stringsAsFactors = FALSE
    )
    
    results <- rbind(results, dimension_results)
  }
  
  rownames(results) <- NULL
  
  results
}
