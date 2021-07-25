

#' Compute an estimated mean response.
#'
#' @name MeanResponse
#'
#' @param dr4pl dr4pl object
#' @param theta Parameters of the 4PL model.
#' @param z domain values for 4PL model. z
#'  is a convention to represent z(x) = 10^x,
#'  where x is the dose level and z is the
#'  real value.
#'
#' @return Predicted response values.
#'
#' @export
MeanResponse <- function(...) UseMethod("MeanResponse")

#' @rdname MeanResponse
#'
#' @export
MeanResponse.dr4pl <- function(dr4pl, theta = NULL) {

  theta <- theta %theta% coef(x)
  MeanResponse(theta, dr4pl$data$Dose)
}

#' @rdname MeanResponse
#'
#' @export
MeanResponse.numeric <- function(theta, z) {
  theta <- new_dr4pl_theta(theta)
  f <- theta[1] + (theta[4] - theta[1])/(1 + (z/theta[2])^theta[3])

  return(f)
}
#' @rdname MeanResponse
#'
#' @export
MeanResponse.dr4pl_theta <- function(theta, z) {
  #z representing z(x) = 10^x,
  #where x is dose level
  #and z is dose value
  f <- theta[1] + (theta[4] - theta[1])/(1 + (z/theta[2])^theta[3])

  return(f)
}

#' @rdname MeanResponse
#'
#' @export
MeanResponse.dr4pl_log10 <- function(theta, z) {
  #x representing z(x) = 10^x
  #where x is dose level
  #and z is dose value
  f <- theta[1] + (theta[4] - theta[1])/
    (1 + 10^(theta[3]*(log10(z) - theta[2])))

  return(f)
}
