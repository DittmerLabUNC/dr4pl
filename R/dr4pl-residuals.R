
#' @title Compute dr4pl residuals.
#'
#' @rdname residuals.dr4pl
#' @param object A dr4pl object.
#'
#' @return Vector of residuals.
#' @export
residuals.dr4pl <- function(object) {
  theta <- theta %theta% coef(object)
  residuals(theta, object$data$Dose, object$data$Response)
}

residuals.dr4pl_param <- function(object, x, y) {
  return(y - MeanResponse(object, x))
}

