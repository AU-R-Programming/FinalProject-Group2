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
  
  
  if (!is.numeric(y) || !is.vector(y)) {
    stop("'y' must be a numeric vector")
  }
  
  if (!is.matrix(X) || !is.numeric(X)) {
    stop("'X' must be a numeric matrix")
  }
  
  if (length(y) != nrow(X)) {
    stop("'y' must have the same number of observations as rows in X")
  }
  
  if (nrow(X) == 0 || ncol(X) < 2) {
    stop("'X' must have observations and at least two columns")
  }
  
  if (length(p_max) != 1 || !is.numeric(p_max) ||
      is.na(p_max) || !is.finite(p_max)) {
    stop("'p_max' must be a finite numeric value")
  }
  
  if (p_max != floor(p_max)) {
    p_max <- floor(p_max)
    warning("Decimal removed from argument 'p_max'")
  }
  
  if (p_max < 2 || p_max > ncol(X)) {
    stop("'p_max' must be between 2 and ncol(X)")
  }
  
  if (!is.numeric(q) || length(q) != 1 ||
      is.na(q) || !is.finite(q) || q <= 0 || q >= 1) {
    stop("'q' must be a number between 0 and 1")
  }
  
  if (is.null(m)) {
    m <- 1000
  }
  
  if (!is.numeric(m) || length(m) != 1 ||
      is.na(m) || !is.finite(m) ||
      m < 1 || floor(m) != m) {
    stop("'m' must be a positive integer")
  }
  
  if (!is.function(eval_func)) {
    stop("'eval_func' must be a function")
  }
  
  if (!is.numeric(seed) || length(seed) != 1 ||
      is.na(seed) || !is.finite(seed)) {
    stop("'seed' must be a finite number")
  }
  
  if (!is.numeric(quantile_type) ||
      length(quantile_type) != 1 ||
      is.na(quantile_type) ||
      quantile_type != floor(quantile_type) ||
      quantile_type < 1 || quantile_type > 9) {
    stop("'quantile_type' must be an integer between 1 and 9")
  }
  
  
  complete <- complete.cases(y, X) &
    is.finite(y) &
    apply(X, 1, function(x) all(is.finite(x)))
  
  if (any(!complete)) {
    warning("Rows containing missing or non-finite values removed")
  }
  
  y <- y[complete]
  X <- X[complete, , drop = FALSE]
  
  if (length(y) == 0) {
    stop("No complete observations available")
  }
  
  if (is.null(colnames(X))) {
    colnames(X) <- paste0("X", seq_len(ncol(X)))
  }
  
  if (anyDuplicated(colnames(X))) {
    stop("Column names of X must be unique")
  }
  
  if (length(unique(y)) < 2) {
    stop("'y' must contain at least two distinct values")
  }
  
  # Set random seed for reproducibility if needed
  set.seed(seed)
  

  
  fit_model <- function(vars) {
    
    data <- data.frame(
      y = y,
      X[, vars, drop = FALSE],
      check.names = FALSE
    )
    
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
  }
  

  
  singleton <- vector("list", ncol(X))
  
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
  

  
  groups <- vector("list", p_max)
  
  groups[[1]] <- model_new
  

  
  n <- length(model_new)
  
  d <- 2
  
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
        
        n <- n + 1
      }
      
      if (n >= m) {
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
    groups[[d]] <- model_new
    
    d <- d + 1
  }
  
  
  names(groups) <- paste0(
    "dimension_",
    seq_len(p_max)
  )
  
  return(groups)
}

y <- mtcars$mpg
x <- as.matrix(mtcars[2:8])

spider(y,x,2,0.5)
