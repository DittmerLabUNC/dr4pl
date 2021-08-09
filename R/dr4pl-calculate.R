
#' @importFrom generics calculate
#' @export
generics::calculate

#' @title dr4pl-calculate
#' @description calculate various useful statistics.
#' @param object an object of class `dr4pl`
#' @param theta an object of class `dr4pl_param`
#' @param ... extra arguments to be passed to [vcov.dr4pl]
#' @export
calculate.dr4pl <- function(object, theta = NULL, level = 0.95, ...) {
  theta <- theta %theta% ParmToLog(coef(object))
  x <- object$data$Dose
  y <- object$data$Response
  calculate.dr4pl_param(theta, x, y, level = level, n = object$sample.size, ...)
}



calculate.dr4pl_param <- function(object, x, y, n, p = 4, level = 0.95, ...) {
  #Based on Saber Wiley section 5.1
  # Using 1/2H or Jacobean to Covariance matrix
  # this matrix, along with the sqrt of the error sum of square
  # can approximate the confidence intervals
  vcov.mat <- vcov(object, x, y, ...)
  resid <- residuals(object, x, y)
  ESS <- sqrt(sum(resid^2)/(n-p))
  q.t <- qt(1 - (1 - level)/2, df = n - p)
  std.err <- ESS*sqrt(diag(vcov.mat))
  ci.table <- cbind(object - q.t*std.err, object + q.t*std.err)
  
  colnames(ci.table) <- c(paste(100*(1 - level)/2, "%"),
                          paste(100*(1 - (1 - level)/2), "%"))
  
  row.names(ci.table) <- param_names(object)
  
  res <- list(
    est = object,
    vcov = vcov.mat,
    resid = resid,
    ESS = ESS,
    std.err = std.err,
    ci.table = ci.table
  )
  return(res)
}