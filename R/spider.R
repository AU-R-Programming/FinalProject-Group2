#' SPIDER model search
#'
#' Searches sparse regression models dimension by dimension. Every
#' single-predictor model is fitted first, and the predictors whose
#' criterion is at or below the empirical `q`-quantile are retained as the
#' screened set. Retained models of dimension `d` are then grown by adding
#' one screened predictor at a time. Candidates are put in canonical
#' (sorted) order and deduplicated; if more than `m` remain, `m` of them are
#' drawn uniformly at random. Models whose criterion is at or below the
#' `q`-quantile of their dimension are retained as parents.
#'
#' @section Retention and ties:
#' Retention uses `criterion <= threshold`, so models tied with the
#' threshold are all retained. The threshold is
#' `stats::quantile(scores, probs = q, type = quantile_type)`.
#'
#' @section Failed and non-finite fits:
#' A candidate whose fit fails, or whose criterion is not one finite number,
#' is dropped from `group` and `criteria`, and its message is recorded in
#' `meta$errors`. Warnings raised while fitting are recorded in
#' `meta$warnings`.
#'
#' @section Stopping:
#' The search stops when `p_max` is reached, when no new candidate can be
#' formed from the screened predictors, or when every candidate at a
#' dimension fails. The reason is stored in `meta$stopping_reason`.
#'
#' @param y Numeric response vector.
#' @param X Numeric predictor matrix with at least two columns. Columns
#'   without names are named `X1`, `X2`, and so on.
#' @param p_max Largest model dimension to search, between 2 and
#'   `ncol(X)`. A decimal value is rounded down with a warning.
#' @param q Quantile in (0, 1) used for screening and retention.
#' @param m Maximum number of candidates evaluated per dimension. Defaults
#'   to 1000.
#' @param family `"gaussian"` (fitted with [stats::lm()]), `"binomial"`,
#'   `"poisson"`, `"Gamma"`, or a family object (fitted with [stats::glm()]).
#' @param eval_func Function that takes a fitted model and returns one
#'   number, where lower is better. Defaults to [stats::AIC()].
#' @param seed Seed set before the search; it controls the sampling of
#'   candidates when the cap `m` binds.
#' @param quantile_type Integer from 1 to 9 passed to [stats::quantile()].
#'
#' @return An object of class `"spider"`, a list with:
#' \describe{
#'   \item{id_screening}{Column indices of the screened predictors.}
#'   \item{group}{Per dimension, an integer matrix of evaluated models;
#'     each row holds sorted column indices.}
#'   \item{selected_group}{Per dimension, the row indices of `group` that
#'     were retained.}
#'   \item{criteria}{Per dimension, criterion values aligned with the rows
#'     of `group`.}
#'   \item{thresholds}{Retention threshold for each dimension.}
#'   \item{meta}{Settings and diagnostics: data, family, criterion label,
#'     quantile, quantile type, candidate cap, capped dimensions, seed,
#'     completed depth, stopping reason, warnings and errors.}
#' }
#'
#' @seealso [spider_diversity()], [extract_models()]
#'
#' @examples
#' X <- as.matrix(mtcars[, 2:8])
#' result <- spider(mtcars$mpg, X, p_max = 3, q = 0.5, m = 100, seed = 123)
#' print(result)
#' head(extract_models(result))
#'
#' @export
spider <- function(
    y,
    X,
    p_max,
    q,
    m = NULL,
    family = "gaussian",
    eval_func = stats::AIC,
    seed = 123,
    quantile_type = 1
) {
  warnings_list <- character()
  errors_list <- character()
  criterion_label <- paste(deparse(substitute(eval_func)), collapse = "")
  id_screening <- integer()
  capped_dimensions <- integer()
  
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
  complete <- stats::complete.cases(y, X) &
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
  
  stopping_reason <- NULL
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
          fit <- stats::lm(y ~ ., data = data)
        } else {
          fam <- if (is.character(family)) {
            switch(
              family,
              binomial = stats::binomial(),
              poisson = stats::poisson(),
              Gamma = stats::Gamma(),
              stop("Unsupported family")
            )
          } else {
            family
          }
          fit <- stats::glm(y ~ ., data = data, family = fam)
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
      Criterion_Label = criterion_label,
      quantile = q,
      quantile_type = quantile_type,
      candidate_cap = m,
      capped_dimensions = capped_dimensions,
      seed_rule = seed,
      completed_depth = completed_depth,
      stopping_reason = reason,
      warnings = warnings_list,
      errors = errors_list
    )
    out <- list(
      id_screening = id_screening,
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
  
  if (all(is.na(singleton_scores))) {
    return(clean_stop("Stopped cleanly: all singleton candidate models failed"))
  }
  
  valid_1 <- !is.na(singleton_scores)
  group_1 <- matrix(as.integer(all_singleton_idx[valid_1]), ncol = 1L)
  group[[1]] <- group_1
  criteria[[1]] <- as.numeric(singleton_scores[valid_1])
  
  thresh_1 <- as.numeric(
    stats::quantile(criteria[[1]], probs = q, type = quantile_type, names = FALSE)
  )
  thresholds[1] <- thresh_1
  
  retained_rows_1 <- which(criteria[[1]] <= thresh_1)
  if (length(retained_rows_1) == 0) {
    retained_rows_1 <- which.min(criteria[[1]])
  }
  
<<<<<<< Updated upstream
=======
<<<<<<< HEAD:SPIDER_source.R
  sel_1 <- group_1[retained_rows_1, , drop = FALSE]
  storage.mode(sel_1) <- "integer"
  selected_group[[1]] <- sel_1
  
  parent_models <- lapply(seq_len(nrow(sel_1)), function(r) as.integer(sel_1[r, ]))
  expansion_pool <- as.integer(group_1[, 1L])
=======
>>>>>>> Stashed changes
  selected_group[[1]] <- as.integer(retained_rows_1)

  # Screening: the retained singletons form a fixed expansion pool
  id_screening <- sort(as.integer(group_1[retained_rows_1, 1L]))
  parent_models <- as.list(id_screening)
  expansion_pool <- id_screening
<<<<<<< Updated upstream
=======
>>>>>>> 0b15e11e6a5a8f5faa4314af9e99377fbb5c10a1:R/spider.R
>>>>>>> Stashed changes
  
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
<<<<<<< Updated upstream
      capped_dimensions <- c(capped_dimensions, d)
=======
<<<<<<< HEAD:SPIDER_source.R
      add_warning(paste0("Candidate cap m reached at dimension ", d))
=======
      capped_dimensions <- c(capped_dimensions, d)
>>>>>>> 0b15e11e6a5a8f5faa4314af9e99377fbb5c10a1:R/spider.R
>>>>>>> Stashed changes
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
      stats::quantile(criteria[[d]], probs = q, type = quantile_type, names = FALSE)
    )
    thresholds[d] <- thresh_d
    
    retained_rows_d <- which(criteria[[d]] <= thresh_d)
    if (length(retained_rows_d) == 0) {
      retained_rows_d <- which.min(criteria[[d]])
    }
    
    selected_group[[d]] <- as.integer(retained_rows_d)

    parent_models <- lapply(retained_rows_d, function(r) as.integer(cand_matrix[r, ]))
    
    d <- d + 1L
  }
  
<<<<<<< Updated upstream
=======
<<<<<<< HEAD:SPIDER_source.R
  selected_group_indices <- vector("list", length(group))
  for (idx in seq_along(group)) {
    g_mat <- group[[idx]]
    s_mat <- selected_group[[idx]]
    g_keys <- apply(g_mat, 1L, paste, collapse = ",")
    s_keys <- apply(s_mat, 1L, paste, collapse = ",")
    selected_group_indices[[idx]] <- as.integer(match(s_keys, g_keys))
  }
  
=======
>>>>>>> 0b15e11e6a5a8f5faa4314af9e99377fbb5c10a1:R/spider.R
>>>>>>> Stashed changes
  completed_depth <- length(group)
  dim_names <- paste0("dimension_", seq_len(completed_depth))
  names(group) <- dim_names
  names(selected_group) <- dim_names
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
    Criterion_Label = criterion_label,
    quantile = q,
    quantile_type = quantile_type,
    candidate_cap = m,
    capped_dimensions = capped_dimensions,
    seed_rule = seed,
    completed_depth = completed_depth,
    stopping_reason = stopping_reason,
    warnings = warnings_list,
    errors = errors_list
  )
  
  spider <- list(
    id_screening = id_screening,
    group = group,
    selected_group = selected_group,
    criteria = criteria,
    thresholds = as.numeric(thresholds),
    meta = meta
  )
  class(spider) <- "spider"
  
  spider
}

<<<<<<< Updated upstream
=======
<<<<<<< HEAD:SPIDER_source.R
# Variant
=======
>>>>>>> Stashed changes
#' Diversity-SPIDER model search
#'
#' A variant of [spider()] that removes near-duplicate models before
#' retention. At each dimension, the evaluated candidates are scanned in
#' canonical order; a candidate is excluded when its Jaccard similarity to
#' any candidate already kept is at least `in_jaccard`. The `q`-quantile
#' threshold and retention are then applied to the kept candidates only, so
#' the parents that are grown are less alike than in the baseline.
#'
#' With `in_jaccard = 1`, only identical predictor sets would be excluded,
#' and since candidates are deduplicated the result matches [spider()].
#' With `in_jaccard = 0`, every candidate after the first is excluded.
#'
#' Screening, candidate generation, the cap `m`, failed fits and stopping
#' follow [spider()].
#'
#' @inheritParams spider
#' @param in_jaccard Jaccard similarity tolerance in \[0, 1\].
#'
#' @return An object of class `"spider"` with the same elements as
#'   [spider()], where `selected_group` indexes the rows of `group`, plus:
#' \describe{
#'   \item{excluded_group}{Per dimension, the models excluded as too
#'     similar.}
#'   \item{too_similar}{Per dimension, a logical vector aligned with the
#'     rows of `group`, `TRUE` for excluded models.}
#' }
#' `meta$in_jaccard` stores the tolerance.
#'
#' @seealso [spider()]
#'
#' @examples
#' X <- as.matrix(mtcars[, 2:8])
#' result <- spider_diversity(mtcars$mpg, X, p_max = 3, q = 0.5,
#'                            in_jaccard = 0.5, m = 100, seed = 123)
#' print(result)
#'
#' @export
<<<<<<< Updated upstream
=======
>>>>>>> 0b15e11e6a5a8f5faa4314af9e99377fbb5c10a1:R/spider.R
>>>>>>> Stashed changes
spider_diversity <- function(
    y,
    X,
    p_max,
    q,
    in_jaccard,
    m = NULL,
    family = "gaussian",
    eval_func = stats::AIC,
    seed = 123,
    quantile_type = 1
) {
  warnings_list <- character()
  errors_list <- character()
  criterion_label <- paste(deparse(substitute(eval_func)), collapse = "")
  id_screening <- integer()
  capped_dimensions <- integer()
  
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
  complete <- stats::complete.cases(y, X) &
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
          fit <- stats::lm(y ~ ., data = data)
        } else {
          fam <- if (is.character(family)) {
            switch(
              family,
              binomial = stats::binomial(),
              poisson = stats::poisson(),
              Gamma = stats::Gamma(),
              stop("Unsupported family")
            )
          } else {
            family
          }
          fit <- stats::glm(y ~ ., data = data, family = fam)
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
      Criterion_Label = criterion_label,
      quantile = q,
      quantile_type = quantile_type,
      in_jaccard = in_jaccard,
      candidate_cap = m,
      capped_dimensions = capped_dimensions,
      seed_rule = seed,
      completed_depth = completed_depth,
      stopping_reason = reason,
      warnings = warnings_list,
      errors = errors_list
    )
    
    out <- list(
      id_screening = id_screening,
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
  
  jac_1 <- filter_by_jaccard(group_1, dim_cols = 1L)
  excluded_group[[1]] <- jac_1$excluded_mat
  too_similar[[1]] <- jac_1$too_similar
  
  jac_kept_mat_1 <- jac_1$kept_mat
  jac_kept_scores_1 <- scores_1[jac_1$kept_rows]
  
  thresh_1 <- as.numeric(
    stats::quantile(jac_kept_scores_1, probs = q, type = quantile_type, names = FALSE)
  )
  thresholds[1] <- thresh_1
  
  retained_idx_1 <- which(jac_kept_scores_1 <= thresh_1)
  if (length(retained_idx_1) == 0L) {
    retained_idx_1 <- which.min(jac_kept_scores_1)
  }
  
  sel_1 <- jac_kept_mat_1[retained_idx_1, , drop = FALSE]
  storage.mode(sel_1) <- "integer"
  selected_mats[[1]] <- sel_1
  
<<<<<<< Updated upstream
=======
<<<<<<< HEAD:SPIDER_source.R
  parent_models <- lapply(seq_len(nrow(sel_1)), function(r) as.integer(sel_1[r, ]))
  expansion_pool <- as.integer(group_1[, 1L])
=======
>>>>>>> Stashed changes
  # Screening: the retained singletons form a fixed expansion pool
  id_screening <- sort(as.integer(sel_1[, 1L]))
  parent_models <- as.list(id_screening)
  expansion_pool <- id_screening
<<<<<<< Updated upstream
=======
>>>>>>> 0b15e11e6a5a8f5faa4314af9e99377fbb5c10a1:R/spider.R
>>>>>>> Stashed changes
  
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
<<<<<<< Updated upstream
      capped_dimensions <- c(capped_dimensions, d)
=======
<<<<<<< HEAD:SPIDER_source.R
      add_warning(paste0("Candidate cap m reached at dimension ", d))
=======
      capped_dimensions <- c(capped_dimensions, d)
>>>>>>> 0b15e11e6a5a8f5faa4314af9e99377fbb5c10a1:R/spider.R
>>>>>>> Stashed changes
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
    
    jac_d <- filter_by_jaccard(cand_matrix, dim_cols = d)
    excluded_group[[d]] <- jac_d$excluded_mat
    too_similar[[d]] <- jac_d$too_similar
    
    jac_kept_mat_d <- jac_d$kept_mat
    jac_kept_scores_d <- dim_scores[jac_d$kept_rows]
    
    thresh_d <- as.numeric(
      stats::quantile(jac_kept_scores_d, probs = q, type = quantile_type, names = FALSE)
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
    
    d <- d + 1L
  }
  
  completed_depth <- length(group)
  dim_names <- paste0("dimension_", seq_len(completed_depth))
  names(group) <- dim_names
  names(excluded_group) <- dim_names
  names(too_similar) <- dim_names
  names(criteria) <- dim_names
  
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
    Criterion_Label = criterion_label,
    quantile = q,
    quantile_type = quantile_type,
    in_jaccard = in_jaccard,
    candidate_cap = m,
    capped_dimensions = capped_dimensions,
    seed_rule = seed,
    completed_depth = completed_depth,
    stopping_reason = stopping_reason,
    warnings = warnings_list,
    errors = errors_list
  )
  
  spider <- list(
    id_screening = id_screening,
    group = group,
    selected_group = selected_group_indices,
    excluded_group = excluded_group,
    too_similar = too_similar,
    criteria = criteria,
    thresholds = as.numeric(thresholds),
    meta = meta
  )
  class(spider) <- "spider"
  
  spider
}

