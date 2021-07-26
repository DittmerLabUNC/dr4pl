
# Utility functions

`%||%` <- function(a, b) if (is.null(a)) b else a

`%theta%` <- function(a,b) if(is.null(a)) b else new_dr4pl_theta(a)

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
  if (nrow(x)!=ncol(x))
    stop("argument x is not a square matrix")
  if (!sum(x==t(x)) == (nrow(x)^2))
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

valid_dr4pl_param <- function(x) {
  abortifnot(length(x)==4,
             "dr4pl theta should be of length 4.")
  if (!inherits(x, "dr4pl_log10_theta"))
    abortifnot(x[2]>0,
               paste0("dr4pl theta[2] should be greater than 0."))
  abortifnot(x[1]>x[4],
             paste0("dr4pl theta[1] should be greater than theta[4],",
                    " see `?dr4pl::dr4pl` for more details"))
  invisible(TRUE)
}


abortifnot <- function(expr, msg = NULL) {
  msg <- msg %||% paste0("expression `", deparse(substitute(expr)),"` was not TRUE")
  if(!expr)
    stop(msg, call. = F)
}
