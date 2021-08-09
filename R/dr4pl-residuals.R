
#' @title Compute dr4pl residuals.
#'
#' @rdname residuals-dr4pl
#' @param object A dr4pl or dr4pl_param object.
#' @param theta a different theta object
#'
#' @return Vector of residuals.
#' @export
residuals.dr4pl <- function(object, theta = NULL) {
  theta <- theta %theta% coef(object)
  residuals(theta, object$data$Dose, object$data$Response)
}

#' @rdname residuals-dr4pl
#' @param x Dose values
#' @param y Response values
#' @export
residuals.dr4pl_param <- function(object, x, y) {
  return(y - MeanResponse(object, x))
}

