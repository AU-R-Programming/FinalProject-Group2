#Base Function
spider <- function(
    y,
    X,
    p_max,
    q,
    m = NULL,
    family = "gaussian",
    eval_func = AIC,
    seed = 123,
    quantile_type = 1
) {
  
  add_warnings_list <- character()
  errors_list <- character()
  add_add_warning <- function(message) {
    add_warnings_list <<- c(add_warnings_list, message)
  }
  
  add_error <- function(message) {
    errors_list <<- c(errors_list, message)
  }
  
  if (!is.numeric(y) || !is.vector(y)) {
    add_error("'y' must be a numeric vector")
  }
  
  if (!is.matrix(X) || !is.numeric(X)) {
    add_error("'X' must be a numeric matrix")
  }
  
  if (length(y) != nrow(X)) {
    add_error("'y' must have the same number of observations as rows in X")
  }
  
  if (nrow(X) == 0 || ncol(X) < 2) {
    add_error("'X' must have observations and at least two columns")
  }
  
  if (length(p_max) != 1 || !is.numeric(p_max) ||
      is.na(p_max) || !is.finite(p_max)) {
    add_error("'p_max' must be a finite numeric value")
  }
  
  if (p_max != floor(p_max)) {
    p_max <- floor(p_max)
    add_warning("Decimal removed from argument 'p_max'")
  }
  
  if (p_max < 2 || p_max > ncol(X)) {
    add_error("'p_max' must be between 2 and ncol(X)")
  }
  
  if (!is.numeric(q) || length(q) != 1 ||
      is.na(q) || !is.finite(q) || q <= 0 || q >= 1) {
    add_error("'q' must be a number between 0 and 1")
  }
  
  if (is.null(m)) {
    m <- 1000
  }
  
  if (!is.numeric(m) || length(m) != 1 ||
      is.na(m) || !is.finite(m) ||
      m < 1 || floor(m) != m) {
    add_error("'m' must be a positive integer")
  }
  
  if (!is.function(eval_func)) {
    add_error("'eval_func' must be a function")
  }
  
  if (!is.numeric(seed) || length(seed) != 1 ||
      is.na(seed) || !is.finite(seed)) {
    add_error("'seed' must be a finite number")
  }
  
  if (!is.numeric(quantile_type) ||
      length(quantile_type) != 1 ||
      is.na(quantile_type) ||
      quantile_type != floor(quantile_type) ||
      quantile_type < 1 || quantile_type > 9) {
    add_error("'quantile_type' must be an integer between 1 and 9")
  }
  
  
  complete <- complete.cases(y, X) &
    is.finite(y) &
    apply(X, 1, function(x) all(is.finite(x)))
  
  if (any(!complete)) {
    add_warning("Rows containing missing or non-finite values removed")
  }
  
  y <- y[complete]
  X <- X[complete, , drop = FALSE]
  
  if (length(y) == 0) {
    add_error("No complete observations available")
  }
  
  if (is.null(colnames(X))) {
    colnames(X) <- paste0("X", seq_len(ncol(X)))
  }
  
  if (anyDuplicated(colnames(X))) {
    add_error("Column names of X must be unique")
  }
  
  if (length(unique(y)) < 2) {
    add_error("'y' must contain at least two distinct values")
  }
  
  # Set random seed for reproducibility if needed
  set.seed(seed)
  

  
  fit_model <- function(vars) {
    
    data <- data.frame(
      y = y,
      X[, vars, drop = FALSE],
      check.names = FALSE
    )
    
    tryCatch(
      
      withCallingHandlers({
        
        if (identical(family, "gaussian")) {
          fit <- lm(y ~ ., data = data)
        } else {
          
          fam <- if (is.character(family)) {
            switch(
              family,
              binomial = binomial(),
              poisson = poisson(),
              Gamma = Gamma(),
              stop("Unsupported family")
            )
          } else {
            family
          }
          
          fit <- glm(y ~ ., data = data, family = fam)
        }
        
        score <- eval_func(fit)
        
        if (length(score) != 1 ||
            !is.numeric(score) ||
            !is.finite(score)) {
          stop("'eval_func' must return one finite numeric value")
        }
        
        list(
          model = vars,
          score = as.numeric(score)
        )
        
      },
      
      warning = function(w) {
        
        add_warning(
          paste0(
            "Model: ", paste(vars, collapse = " + "),
            " | ", conditionMessage(w)
          )
        )
        
        invokeRestart("muffleWarning")
      }),
      
      error = function(e) {
        
        add_error(
          paste0(
            "Model: ", paste(vars, collapse = " + "),
            " | ", conditionMessage(e)
          )
        )
        
        NULL
      }
    )
  }
  

  
  singleton <- vector("list", ncol(X))
  group <- vector("list", p_max)
  
  for (i in seq_len(ncol(X))) {
    
    singleton[[i]] <- fit_model(colnames(X)[i])
    
  }
  
  singleton_scores <- vapply(
    singleton,
    function(x) x$score,
    numeric(1)
  )
  
  names(singleton_scores) <- colnames(X)
  

  ord <- order(singleton_scores)
  
  nretained <- max(
    1,
    round(q * ncol(X))
  )
  
  selected <- ord[seq_len(nretained)]
  
  singleton <- singleton[selected]
  
  singleton_scores <- singleton_scores[selected]
  
  retained_vars <- colnames(X)[selected]
  
  # Initial candidate models
  model_new <- lapply(
    retained_vars,
    function(x) x
  )
  
  names(model_new) <- retained_vars
  

  
  selected_group <- vector("list", p_max)
  
  
  selected_group[[1]] <- model_new
  

  
  n <- length(model_new)
  
  d <- 2
  
  criteria <- numeric()
  threshold <- numeric()
  threshold[1] <- names(singleton_scores)[1]
  
  stopping_reason <- character()
  
  while (d <= p_max && length(model_new) > 0) {
    
    new_models <- list()
    
    new_scores <- numeric()
    
    iterations <- 0
    
    
    
    for (i in retained_vars) {
      
      for (j in seq_along(model_new)) {
        
        # Stop if maximum number of models is reached
        if (n >= m) {
          break
        }
        
        current_vars <- model_new[[j]]
        
        # Avoid duplicate predictors
        if (i %in% current_vars) {
          next
        }
        
        candidate <- c(current_vars, i)
        
        # Evaluate candidate model
        result <- tryCatch(
          fit_model(candidate),
          error = function(e) NULL
        )
        
        if (is.null(result)) {
          next
        }
        
        iterations <- iterations + 1
        
        new_models[[iterations]] <- candidate
        
        new_scores[iterations] <- result$score
        
        criteria[iterations] <- result$score
        
        n <- n + 1
      }
      
      if (n >= m) {
        stopping_reason <- "The maximum allowed number of models was reached"
        break
      }
    }
    
    # Stop if no valid models were generated
    if (length(new_models) == 0) {
      break
    }
    
    
    ord <- order(new_scores)
    
    new_models <- new_models[ord]
    
    new_scores <- new_scores[ord]
    
    nretained <- max(
      1,
      round(q * length(new_models))
    )
    
    nretained <- min(
      nretained,
      length(new_models)
    )
    
    model_new <- new_models[seq_len(nretained)]
    
    # Store models of current dimension
    selected_group[[d]] <- matrix(match(unlist(model_new),colnames(X)),ncol = d, byrow = T)
    #unselected groups included
    group[[d]] <- matrix(match(unlist(new_models), colnames(X)), ncol = d, byrow = T)
    
    #Works exclusively for decreasing measures like AIC
    threshold[d] <- new_models[1]
    d <- d + 1
  }
  #Presentation is in matrix form
  selected_group[[1]] <- matrix(match(unlist(model_new), colnames(X))[1:max(1, round(q * ncol(X)))],ncol = 1, byrow = T)
  group[[1]] <- which(colnames(X) %in% colnames(X))
  
  names(selected_group) <- paste0(
    "dimension_",
    seq_len(p_max)
  )
  
  
 #spider object
  id_screening <- match(names(singleton_scores),colnames(X))
  names(singleton_scores) <- NULL
  
  meta <- list(Y = y, X = X, Family = family, Criterion_Label = deparse(substitute(eval_func)) ,quantile_type = q, seed_rule = seed,
               completed_depth = d -1, stopping_reason = stopping_reason, warnings = add_warnings_list, errors = errors_list)
  
  if(length(model_new) <= 0){
    stopping_reason <- "All possible models have been created"
  }
  
  if(d > p_max){
    stopping_reason <- "The maximum dimensions have been reached"
  }
  spider <- list(id_screening = id_screening, group = group, selected_group = selected_group,
                 criteria = c(singleton_scores, criteria), threshold = threshold, meta = meta)
  class(spider) <- "spider"
  #return(spider)
  
  return(spider)
}


#

