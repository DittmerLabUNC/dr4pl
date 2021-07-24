
# Utility functions

`%||%` <- function(a, b) if (is.null(a)) b else a

#' @name is_positive_semi_definite
#' @description drop and replace for matrixcalc::is.positive.semi.definite.
#' This is the only function we use from said package, thus it does not
#' seem right to import this with dr4pl
#' @keywords internal
is_positive_semi_definite <- function(x, tol = 1e-08) {
  if (!is.matrix(x))
    stop("argument x is not a matrix")
  if (!is.numeric(x))
    stop("argument x is not a numeric matrix")
  if (nrow(x)!=cnol(x))
    stop("argument x is not a square matrix")
  if (sum(x==t(x)) == (nrow(x)^2))
    stop("argument x is not a symmetric matrix")
  eigenvalues <- eigen(x, only.values = TRUE)$values
  n <- nrow(x)
  for (i in 1:n){
    if (abs(eigenvalues[i] < tol)) {
      eigenvalues[i] <- 0
    }
  }
  if (any(eigenvalues < 0))
    return(FALSE)
  return(TRUE)
}

valid_dr4pl_theta <- function(x) {
  if (length(x)!=4||x[2]<=0)
    stop("dr4pl parameter should be of length 4 and the IC50/EC50 estiamte",
         " should be positive")
  invisible(TRUE)
}
