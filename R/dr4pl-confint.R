
#' @title Fit a 4 parameter logistic (4PL) model to dose-response data.
#'
#' @description Compute the approximate confidence intervals of the parameters of a
#' 4PL model based on the asymptotic normality of least squares estimators.
#'
#' @name confint.dr4pl
#'
#' @param object An object of the dr4pl class
#' @param parm Parameters of a 4PL model
#' @param level Confidence level
#' @param ... Other parameters to be passed to vcov
#'
#' @return A matrix of the confidence intervals in which each row represents a
#' parameter and each column represents the lower and upper bounds of the
#' confidence intervals of the corresponding parameters.
#'
#' @details This function computes the approximate confidence intervals of the
#' true parameters of a 4PL model based on the asymptotic normality of the least
#' squares estimators in nonlinear regression. The Hessian matrix is used to
#' obtain the second order approximation to the sum-of-squares loss function.
#' Please refer to Subsection 5.2.2 of Seber and Wild (1989).
#'
#' @examples
#' obj.dr4pl <- dr4pl(Response ~ Dose, data = sample_data_1)  # Fit a 4PL model to data
#'
#' ## Use the data 'sample_data_1' to obtain confidence intervals.
#' confint(obj.dr4pl)  # 95% confidence intervals
#' confint(obj.dr4pl, level = 0.99)  # 99% confidence intervals
#'
#' theta <- FindInitialParms(x = sample_data_1$Dose, y = sample_data_1$Response)
#'
#' # Use the same data 'sample_data_1' but different parameter estimates to obtain
#' # confidence intervals.
#' confint(obj.dr4pl, parm = theta)
#'
#' @references
#' \insertRef{Seber1989}{dr4pl}
#'
#' @export
confint.dr4pl <- function(object, theta = ParmToLog(coef(object)), level = 0.95, ...) {

  x <- object$data$Dose
  y <- object$data$Response
  valid_dr4pl_param(theta)
  calc_confint(theta, x, y, level = level, n = object$sample.size, ...)
}



calc_confint <- function(object, x, y, n, p = 4, level = 0.95, ...) UseMethod('calc_confint')

calc_confint.dr4pl_theta <- function(object, x, y, n, p = 4, level = 0.95, ...) {
  #Based on Saber Wiley section 5.1
  # Using 1/2H or Jacobean to Covariance matrix
  # this matrix, along with the sqrt of the error sum of square
  # can approximate the confidence intervals
  vcov.mat <- vcov(object, x, y, ...)

  ESS <- sqrt(sum(residuals(object, x, y)^2)/(n-p))
  q.t <- qt(1 - (1 - level)/2, df = n - 4)
  std.err <- ESS*sqrt(diag(vcov.mat))  # Standard error
  ci.table <- cbind(object - q.t*std.err, object + q.t*std.err)

  colnames(ci.table) <- c(paste(100*(1 - level)/2, "%"),
                          paste(100*(1 - (1 - level)/2), "%"))

  row.names(ci.table) <- param_names(object)

  return(ci.table)

}

calc_confint.dr4pl_log10 <- function(object, x, y, n, p=4, level = 0.95, ...){
  #Based on Saber Wiley section 5.1
  # Using 1/2H or Jacobean to Covariance matrix
  # this matrix, along with the sqrt of the error sum of square
  # can approximate the confidence intervals
  vcov.mat <- vcov(object, x, y, ...)

  ESS <- sqrt(sum(residuals(object, x, y)^2)/(n-p))
  q.t <- qt(1 - (1 - level)/2, df = n - 4)
  std.err <- ESS*sqrt(diag(vcov.mat))  # Standard error
  ci.table <- cbind(object - q.t*std.err, object + q.t*std.err)

  colnames(ci.table) <- c(paste(100*(1 - level)/2, "%"),
                          paste(100*(1 - (1 - level)/2), "%"))

  row.names(ci.table) <- param_names(object)

  return(ci.table)
}
