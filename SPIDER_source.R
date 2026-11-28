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
  # your implementation
  
  if(!is.vector(y)){
    stop("Argument 'y' must be a vector")
  }
  if(!is.matrix(X) || length(y) != nrow(X)){
    stop("Argument 'X' must a matrix 'y' number of rows")
  }
  
  if(floor(p_max) != p_max){
    p_max <- floor(p_max)
    warning("Decimal removed from argument 'p_max'")
  } else if(q > mcol(X) || q <= 1){
    stop("Dimensions must be greater than 1 and less than the number of input variables")
  }
  
  if(!is.numeric(q) && q <= 0 || q >=1){
    stop("Argument 'q' must be a number between 1 and 0")
  }
  if(m < 1 || m > ncol(X) || floor(m) != m){
    stop("Argument 'm' must be an integer between 1 and the number of input variables")
  }
}







?ncol
?nrow


