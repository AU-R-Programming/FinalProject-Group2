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
  warnings_list <- character()
  errors_list <- character()
  
  add_warning <- function(message) {
    warnings_list <<- c(warnings_list, message)
  }
  
  add_error <- function(message) {
    errors_list <<- c(errors_list, message)
  }
  
  # --- Input validation ---
  if (!is.numeric(y) || !is.vector(y)) {
    add_error("'y' must be a numeric vector")
  }
  
  if (!is.matrix(X) || !is.numeric(X)) {
    add_error("'X' must be a numeric matrix")
  }
  
  if (is.matrix(X) && length(y) != nrow(X)) {
    add_error("'y' must have the same number of observations as rows in X")
  }
  
  if (is.matrix(X) && (nrow(X) == 0 || ncol(X) < 2)) {
    add_error("'X' must have observations and at least two columns")
  }
  
  if (length(p_max) != 1 || !is.numeric(p_max) ||
      is.na(p_max) || !is.finite(p_max)) {
    add_error("'p_max' must be a finite numeric value")
  } else if (p_max != floor(p_max)) {
    p_max <- floor(p_max)
    add_warning("Decimal removed from argument 'p_max'")
  }
  
  if (length(p_max) == 1 && is.numeric(p_max) && is.finite(p_max) && is.matrix(X)) {
    if (p_max < 2 || p_max > ncol(X)) {
      add_error("'p_max' must be between 2 and ncol(X)")
    }
  }
  
  if (!is.numeric(q) || length(q) != 1 ||
      is.na(q) || !is.finite(q) || q <= 0 || q >= 1) {
    add_error("'q' must be a number between 0 and 1")
  }
  
  if (is.null(m)) {
    m <- 1000L
  } else if (!is.numeric(m) || length(m) != 1 ||
             is.na(m) || !is.finite(m) ||
             m < 1 || floor(m) != m) {
    add_error("'m' must be a positive integer")
  } else {
    m <- as.integer(m)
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
  } else {
    quantile_type <- as.integer(quantile_type)
  }
  
  if (length(errors_list) > 0) {
    stop(paste(errors_list, collapse = "\n"), call. = FALSE)
  }
  
  # --- Data cleaning ---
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
  
  if (length(errors_list) > 0) {
    stop(paste(errors_list, collapse = "\n"), call. = FALSE)
  }
  
  set.seed(seed)
  
  # --- Helper to fit and score a predictor index vector ---
  fit_model_by_idx <- function(col_indices) {
    vars <- colnames(X)[col_indices]
    data <- data.frame(
      y = y,
      X[, col_indices, drop = FALSE],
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
        
        as.numeric(score)
      },
      warning = function(w) {
        add_warning(
          paste0("Model: ", paste(vars, collapse = " + "), " | ", conditionMessage(w))
        )
        invokeRestart("muffleWarning")
      }),
      error = function(e) {
        add_error(
          paste0("Model: ", paste(vars, collapse = " + "), " | ", conditionMessage(e))
        )
        NA_real_
      }
    )
  }
  
  clean_stop <- function(reason) {
    stopping_reason <<- reason
    completed_depth <- length(group)
    if (completed_depth > 0L) {
      dim_names <- paste0("dimension_", seq_len(completed_depth))
      names(group) <- dim_names
      names(selected_group) <- dim_names
      names(criteria) <- dim_names
    }
    meta <- list(
      Y = y,
      X = X,
      Family = family,
      Criterion_Label = deparse(substitute(eval_func)),
      quantile = q,
      quantile_type = quantile_type,
      candidate_cap = m,
      seed_rule = seed,
      completed_depth = completed_depth,
      stopping_reason = stopping_reason,
      warnings = warnings_list,
      errors = errors_list
    )
    out <- list(
      id_screening = if (length(group) >= 1L) as.vector(group[[1]]) else integer(),
      group = group,
      selected_group = selected_group,
      criteria = criteria,
      thresholds = as.numeric(thresholds),
      meta = meta
    )
    class(out) <- "spider"
    return(out)
  }
  
  # --- Dimension 1: all singletons ---
  p_total <- ncol(X)
  all_singleton_idx <- seq_len(p_total)
  singleton_scores <- vapply(all_singleton_idx, fit_model_by_idx, numeric(1))
  
  group <- list()
  selected_group <- list()
  criteria <- list()
  thresholds <- numeric()
  stopping_reason <- NULL
  
  if (all(is.na(singleton_scores))) {
    return(clean_stop("Stopped cleanly: all singleton candidate models failed"))
  }
  
  valid_1 <- !is.na(singleton_scores)
  group_1 <- matrix(as.integer(all_singleton_idx[valid_1]), ncol = 1L)
  group[[1]] <- group_1
  criteria[[1]] <- as.numeric(singleton_scores[valid_1])
  
  thresh_1 <- as.numeric(
    quantile(criteria[[1]], probs = q, type = quantile_type, names = FALSE)
  )
  thresholds[1] <- thresh_1
  
  retained_rows_1 <- which(criteria[[1]] <= thresh_1)
  if (length(retained_rows_1) == 0) {
    retained_rows_1 <- which.min(criteria[[1]])
  }
  
  sel_1 <- group_1[retained_rows_1, , drop = FALSE]
  storage.mode(sel_1) <- "integer"
  selected_group[[1]] <- sel_1
  
  # Keep the expansion pool from shrinking by retaining all valid singletons
  parent_models <- lapply(seq_len(nrow(sel_1)), function(r) as.integer(sel_1[r, ]))
  expansion_pool <- as.integer(group_1[, 1L])
  
  d <- 2L
  
  # --- Higher dimensions: 2 .. p_max ---
  while (d <= p_max && length(parent_models) > 0) {
    candidates_list <- list()
    
    for (p_idx in seq_along(parent_models)) {
      base_cols <- parent_models[[p_idx]]
      for (add_col in expansion_pool) {
        if (!(add_col %in% base_cols)) {
          cand <- sort(as.integer(c(base_cols, add_col)))
          candidates_list[[length(candidates_list) + 1L]] <- cand
        }
      }
    }
    
    if (length(candidates_list) == 0) {
      stopping_reason <- "No additional candidate models could be formed"
      break
    }
    
    cand_keys <- vapply(candidates_list, paste, character(1), collapse = ",")
    unique_order <- order(cand_keys)
    candidates_list <- candidates_list[unique_order]
    cand_keys <- cand_keys[unique_order]
    
    keep_unique <- !duplicated(cand_keys)
    candidates_list <- candidates_list[keep_unique]
    
    if (length(candidates_list) > m) {
      sampled_idx <- sort(sample.int(length(candidates_list), size = m, replace = FALSE))
      candidates_list <- candidates_list[sampled_idx]
      stopping_reason <- paste0("Candidate cap m reached at dimension ", d)
    }
    
    dim_scores <- vapply(candidates_list, fit_model_by_idx, numeric(1))
    valid_mask <- !is.na(dim_scores)
    
    if (!any(valid_mask)) {
      return(clean_stop(paste0("Stopped cleanly: all candidate models failed at dimension ", d)))
    }
    
    candidates_list <- candidates_list[valid_mask]
    dim_scores <- dim_scores[valid_mask]
    
    cand_matrix <- do.call(rbind, candidates_list)
    storage.mode(cand_matrix) <- "integer"
    
    group[[d]] <- cand_matrix
    criteria[[d]] <- as.numeric(dim_scores)
    
    thresh_d <- as.numeric(
      quantile(criteria[[d]], probs = q, type = quantile_type, names = FALSE)
    )
    thresholds[d] <- thresh_d
    
    retained_rows_d <- which(criteria[[d]] <= thresh_d)
    if (length(retained_rows_d) == 0) {
      retained_rows_d <- which.min(criteria[[d]])
    }
    
    sel_d <- cand_matrix[retained_rows_d, , drop = FALSE]
    storage.mode(sel_d) <- "integer"
    selected_group[[d]] <- sel_d
    
    parent_models <- lapply(seq_len(nrow(sel_d)), function(r) as.integer(sel_d[r, ]))
    expansion_pool <- sort(unique(c(expansion_pool, unlist(parent_models))))
    
    d <- d + 1L
  }
  
  # Convert selected_group entries into matching row indices of group for each dimension
  selected_group_indices <- vector("list", length(group))
  for (idx in seq_along(group)) {
    g_mat <- group[[idx]]
    s_mat <- selected_group[[idx]]
    g_keys <- apply(g_mat, 1L, paste, collapse = ",")
    s_keys <- apply(s_mat, 1L, paste, collapse = ",")
    selected_group_indices[[idx]] <- as.integer(match(s_keys, g_keys))
  }
  
  completed_depth <- length(group)
  dim_names <- paste0("dimension_", seq_len(completed_depth))
  names(group) <- dim_names
  names(selected_group_indices) <- dim_names
  names(criteria) <- dim_names
  
  if (is.null(stopping_reason)) {
    if (completed_depth >= p_max) {
      stopping_reason <- "The maximum dimensions have been reached"
    } else {
      stopping_reason <- "No further models could be expanded"
    }
  }
  
  meta <- list(
    Y = y,
    X = X,
    Family = family,
    Criterion_Label = deparse(substitute(eval_func)),
    quantile = q,
    quantile_type = quantile_type,
    candidate_cap = m,
    seed_rule = seed,
    completed_depth = completed_depth,
    stopping_reason = stopping_reason,
    warnings = warnings_list,
    errors = errors_list
  )
  
  spider <- list(
    id_screening = as.vector(group[[1]]),
    group = group,
    selected_group = selected_group_indices,
    criteria = criteria,
    thresholds = as.numeric(thresholds),
    meta = meta
  )
  class(spider) <- "spider"
  
  spider
}

#Variant
spider_diversity <- function(
    y,
    X,
    p_max,
    q,
    in_jaccard,
    m = NULL,
    family = "gaussian",
    eval_func = AIC,
    seed = 123,
    quantile_type = 1
) {
  warnings_list <- character()
  errors_list <- character()
  
  add_warning <- function(message) {
    warnings_list <<- c(warnings_list, message)
  }
  
  add_error <- function(message) {
    errors_list <<- c(errors_list, message)
  }
  
  # --- Input validation ---
  if (!is.numeric(in_jaccard) || length(in_jaccard) != 1L ||
      is.na(in_jaccard) || !is.finite(in_jaccard) ||
      in_jaccard < 0 || in_jaccard > 1) {
    add_error("'in_jaccard' must be a single numeric value between 0 and 1")
  }
  
  if (!is.numeric(y) || !is.vector(y)) {
    add_error("'y' must be a numeric vector")
  }
  
  if (!is.matrix(X) || !is.numeric(X)) {
    add_error("'X' must be a numeric matrix")
  }
  
  if (is.matrix(X) && length(y) != nrow(X)) {
    add_error("'y' must have the same number of observations as rows in X")
  }
  
  if (is.matrix(X) && (nrow(X) == 0 || ncol(X) < 2)) {
    add_error("'X' must have observations and at least two columns")
  }
  
  if (length(p_max) != 1 || !is.numeric(p_max) ||
      is.na(p_max) || !is.finite(p_max)) {
    add_error("'p_max' must be a finite numeric value")
  } else if (p_max != floor(p_max)) {
    p_max <- floor(p_max)
    add_warning("Decimal removed from argument 'p_max'")
  }
  
  if (length(p_max) == 1 && is.numeric(p_max) && is.finite(p_max) && is.matrix(X)) {
    if (p_max < 2 || p_max > ncol(X)) {
      add_error("'p_max' must be between 2 and ncol(X)")
    }
  }
  
  if (!is.numeric(q) || length(q) != 1 ||
      is.na(q) || !is.finite(q) || q <= 0 || q >= 1) {
    add_error("'q' must be a number between 0 and 1")
  }
  
  if (is.null(m)) {
    m <- 1000L
  } else if (!is.numeric(m) || length(m) != 1 ||
             is.na(m) || !is.finite(m) ||
             m < 1 || floor(m) != m) {
    add_error("'m' must be a positive integer")
  } else {
    m <- as.integer(m)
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
  } else {
    quantile_type <- as.integer(quantile_type)
  }
  
  if (length(errors_list) > 0) {
    stop(paste(errors_list, collapse = "\n"), call. = FALSE)
  }
  
  # --- Data cleaning ---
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
  
  if (length(errors_list) > 0) {
    stop(paste(errors_list, collapse = "\n"), call. = FALSE)
  }
  
  set.seed(seed)
  
  # --- Helper to fit and score a predictor index vector ---
  fit_model_by_idx <- function(col_indices) {
    vars <- colnames(X)[col_indices]
    data <- data.frame(
      y = y,
      X[, col_indices, drop = FALSE],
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
        
        as.numeric(score)
      },
      warning = function(w) {
        add_warning(
          paste0("Model: ", paste(vars, collapse = " + "), " | ", conditionMessage(w))
        )
        invokeRestart("muffleWarning")
      }),
      error = function(e) {
        add_error(
          paste0("Model: ", paste(vars, collapse = " + "), " | ", conditionMessage(e))
        )
        NA_real_
      }
    )
  }
  
  # --- Jaccard similarity helper ---
  jaccard <- function(a, b) {
    intersection <- length(intersect(a, b))
    union_len <- length(a) + length(b) - intersection
    if (union_len == 0L) return(0)
    intersection / union_len
  }
  
  # --- Filter candidates by Jaccard similarity before score selection ---
  filter_by_jaccard <- function(cand_mat, dim_cols) {
    n_rows <- nrow(cand_mat)
    sim_flags <- logical(n_rows)
    kept_rows <- integer()
    
    if (n_rows >= 1L) {
      kept_rows <- 1L
      if (n_rows > 1L) {
        for (i in 2:n_rows) {
          cand_row <- cand_mat[i, ]
          is_redundant <- FALSE
          
          for (k in kept_rows) {
            if (jaccard(cand_row, cand_mat[k, ]) >= in_jaccard) {
              is_redundant <- TRUE
              break
            }
          }
          
          if (is_redundant) {
            sim_flags[i] <- TRUE
          } else {
            kept_rows <- c(kept_rows, i)
          }
        }
      }
    }
    
    excl_mat <- cand_mat[sim_flags, , drop = FALSE]
    storage.mode(excl_mat) <- "integer"
    dim(excl_mat) <- c(sum(sim_flags), dim_cols)
    storage.mode(excl_mat) <- "integer"
    
    kept_mat <- cand_mat[kept_rows, , drop = FALSE]
    storage.mode(kept_mat) <- "integer"
    
    list(
      kept_rows = kept_rows,
      kept_mat = kept_mat,
      excluded_mat = excl_mat,
      too_similar = sim_flags
    )
  }
  
  group <- list()
  selected_mats <- list()
  excluded_group <- list()
  too_similar <- list()
  criteria <- list()
  thresholds <- numeric()
  stopping_reason <- NULL
  
  clean_stop <- function(reason) {
    stopping_reason <<- reason
    completed_depth <- length(group)
    if (completed_depth > 0L) {
      dim_names <- paste0("dimension_", seq_len(completed_depth))
      names(group) <- dim_names
      names(excluded_group) <- dim_names
      names(too_similar) <- dim_names
      names(criteria) <- dim_names
    }
    
    selected_group_indices <- vector("list", completed_depth)
    if (completed_depth > 0L) {
      for (idx in seq_len(completed_depth)) {
        g_mat <- group[[idx]]
        s_mat <- selected_mats[[idx]]
        g_keys <- apply(g_mat, 1L, paste, collapse = ",")
        s_keys <- if (nrow(s_mat) > 0L) apply(s_mat, 1L, paste, collapse = ",") else character()
        selected_group_indices[[idx]] <- as.integer(match(s_keys, g_keys))
      }
      names(selected_group_indices) <- paste0("dimension_", seq_len(completed_depth))
    }
    
    meta <- list(
      Y = y,
      X = X,
      Family = family,
      Criterion_Label = deparse(substitute(eval_func)),
      quantile = q,
      quantile_type = quantile_type,
      in_jaccard = in_jaccard,
      candidate_cap = m,
      seed_rule = seed,
      completed_depth = completed_depth,
      stopping_reason = stopping_reason,
      warnings = warnings_list,
      errors = errors_list
    )
    
    out <- list(
      id_screening = if (length(group) >= 1L) as.vector(group[[1]]) else integer(),
      group = group,
      selected_group = selected_group_indices,
      excluded_group = excluded_group,
      too_similar = too_similar,
      criteria = criteria,
      thresholds = as.numeric(thresholds),
      meta = meta
    )
    class(out) <- "spider"
    return(out)
  }
  
  # --- Dimension 1: all singletons ---
  p_total <- ncol(X)
  all_singleton_idx <- seq_len(p_total)
  singleton_scores <- vapply(all_singleton_idx, fit_model_by_idx, numeric(1))
  
  if (all(is.na(singleton_scores))) {
    return(clean_stop("Stopped cleanly: all singleton candidate models failed"))
  }
  
  valid_1 <- !is.na(singleton_scores)
  group_1 <- matrix(as.integer(all_singleton_idx[valid_1]), ncol = 1L)
  scores_1 <- as.numeric(singleton_scores[valid_1])
  
  group[[1]] <- group_1
  criteria[[1]] <- scores_1
  
  # Jaccard filter before score selection
  jac_1 <- filter_by_jaccard(group_1, dim_cols = 1L)
  excluded_group[[1]] <- jac_1$excluded_mat
  too_similar[[1]] <- jac_1$too_similar
  
  jac_kept_mat_1 <- jac_1$kept_mat
  jac_kept_scores_1 <- scores_1[jac_1$kept_rows]
  
  # Score selection on the Jaccard-selected groups
  thresh_1 <- as.numeric(
    quantile(jac_kept_scores_1, probs = q, type = quantile_type, names = FALSE)
  )
  thresholds[1] <- thresh_1
  
  retained_idx_1 <- which(jac_kept_scores_1 <= thresh_1)
  if (length(retained_idx_1) == 0L) {
    retained_idx_1 <- which.min(jac_kept_scores_1)
  }
  
  sel_1 <- jac_kept_mat_1[retained_idx_1, , drop = FALSE]
  storage.mode(sel_1) <- "integer"
  selected_mats[[1]] <- sel_1
  
  # Non-shrinking expansion pool across dimensions
  parent_models <- lapply(seq_len(nrow(sel_1)), function(r) as.integer(sel_1[r, ]))
  expansion_pool <- as.integer(group_1[, 1L])
  
  d <- 2L
  
  # --- Higher dimensions: 2 .. p_max ---
  while (d <= p_max && length(parent_models) > 0L) {
    candidates_list <- list()
    
    for (p_idx in seq_along(parent_models)) {
      base_cols <- parent_models[[p_idx]]
      for (add_col in expansion_pool) {
        if (!(add_col %in% base_cols)) {
          cand <- sort(as.integer(c(base_cols, add_col)))
          candidates_list[[length(candidates_list) + 1L]] <- cand
        }
      }
    }
    
    if (length(candidates_list) == 0L) {
      stopping_reason <- "No additional candidate models could be formed"
      break
    }
    
    cand_keys <- vapply(candidates_list, paste, character(1), collapse = ",")
    unique_order <- order(cand_keys)
    candidates_list <- candidates_list[unique_order]
    cand_keys <- cand_keys[unique_order]
    
    keep_unique <- !duplicated(cand_keys)
    candidates_list <- candidates_list[keep_unique]
    
    if (length(candidates_list) > m) {
      sampled_idx <- sort(sample.int(length(candidates_list), size = m, replace = FALSE))
      candidates_list <- candidates_list[sampled_idx]
      stopping_reason <- paste0("Candidate cap m reached at dimension ", d)
    }
    
    dim_scores <- vapply(candidates_list, fit_model_by_idx, numeric(1))
    valid_mask <- !is.na(dim_scores)
    
    if (!any(valid_mask)) {
      return(clean_stop(paste0("Stopped cleanly: all candidate models failed at dimension ", d)))
    }
    
    candidates_list <- candidates_list[valid_mask]
    dim_scores <- as.numeric(dim_scores[valid_mask])
    
    cand_matrix <- do.call(rbind, candidates_list)
    storage.mode(cand_matrix) <- "integer"
    
    group[[d]] <- cand_matrix
    criteria[[d]] <- dim_scores
    
    # Jaccard filter before score selection
    jac_d <- filter_by_jaccard(cand_matrix, dim_cols = d)
    excluded_group[[d]] <- jac_d$excluded_mat
    too_similar[[d]] <- jac_d$too_similar
    
    jac_kept_mat_d <- jac_d$kept_mat
    jac_kept_scores_d <- dim_scores[jac_d$kept_rows]
    
    # Score selection on the Jaccard-selected groups
    thresh_d <- as.numeric(
      quantile(jac_kept_scores_d, probs = q, type = quantile_type, names = FALSE)
    )
    thresholds[d] <- thresh_d
    
    retained_idx_d <- which(jac_kept_scores_d <= thresh_d)
    if (length(retained_idx_d) == 0L) {
      retained_idx_d <- which.min(jac_kept_scores_d)
    }
    
    sel_d <- jac_kept_mat_d[retained_idx_d, , drop = FALSE]
    storage.mode(sel_d) <- "integer"
    selected_mats[[d]] <- sel_d
    
    parent_models <- lapply(seq_len(nrow(sel_d)), function(r) as.integer(sel_d[r, ]))
    expansion_pool <- sort(unique(c(expansion_pool, unlist(parent_models))))
    
    d <- d + 1L
  }
  
  completed_depth <- length(group)
  dim_names <- paste0("dimension_", seq_len(completed_depth))
  names(group) <- dim_names
  names(excluded_group) <- dim_names
  names(too_similar) <- dim_names
  names(criteria) <- dim_names
  
  # Convert final selected models into matching row indices of group[[idx]]
  selected_group_indices <- vector("list", completed_depth)
  for (idx in seq_len(completed_depth)) {
    g_mat <- group[[idx]]
    s_mat <- selected_mats[[idx]]
    g_keys <- apply(g_mat, 1L, paste, collapse = ",")
    s_keys <- if (nrow(s_mat) > 0L) apply(s_mat, 1L, paste, collapse = ",") else character()
    selected_group_indices[[idx]] <- as.integer(match(s_keys, g_keys))
  }
  names(selected_group_indices) <- dim_names
  
  if (is.null(stopping_reason)) {
    if (completed_depth >= p_max) {
      stopping_reason <- "The maximum dimensions have been reached"
    } else {
      stopping_reason <- "No further models could be expanded"
    }
  }
  
  meta <- list(
    Y = y,
    X = X,
    Family = family,
    Criterion_Label = deparse(substitute(eval_func)),
    quantile = q,
    quantile_type = quantile_type,
    in_jaccard = in_jaccard,
    candidate_cap = m,
    seed_rule = seed,
    completed_depth = completed_depth,
    stopping_reason = stopping_reason,
    warnings = warnings_list,
    errors = errors_list
  )
  
  spider <- list(
    id_screening = as.vector(group[[1]]),
    group = group,
    selected_group = selected_group_indices,
    excluded_group = excluded_group,
    criteria = criteria,
    thresholds = as.numeric(thresholds),
    meta = meta
  )
  class(spider) <- "spider"
  
  spider
}



