
# Utility functions

# utility rehash of if null do take other value.
`%||%` <- function(lhs, rhs) if (is.null(lhs)) rhs else lhs

# if lhs is null, take rhs, if not null, coerce lhs to a dr4pl_theta with rhs as reference.
`%theta%` <- function(lhs, rhs) if(is.null(lhs)) rhs else as_dr4pl_param(lhs, allow.NA = T)

# # simple magrittr pipe rehash
# `%>%` <- function(lhs, rhs) {
#   lhs <- substitute(lhs)
#   rhs <- substitute(rhs)
#   new_call <- substitute(r(l), list(r = rhs[[1]], l = lhs))
#   new_call[names(rhs[-1])] <- rhs[-1]
#   eval(new_call, envir = parent.frame())
# }
# You may see:
# theta <- theta %theta% coef(object) %>% ParmToLog()
#as a one-liner. Essentially, if theta is null, use
# coef(object) and then convert to ParmToLog()
# if theta is not null, attempt to replace
# theta values in coef(object) and then convert
# to ParmToLog()

replace_theta <- function(x, replace) {
  repl_nm <- deparse(substitute(replace))
  if (is_named(x) && is_named(replace)){
    x_nms <- names(x)
    r_nms <- names(replace)
    abortifnot(
      all(r_nms%in%x_nms),
      paste0(
        "Cannot replace named argument ",paste0('`',setdiff(r_nms, x_nms),'`', collapse = ", "),
        " with any of the following names:\n",
        "\t", paste0("`",x_nms,"`", collapse = ", "),
        "\nDo you have a typo?"
      )
    )
    lgl <- x_nms %in% r_nms[!r_nms %in% names(replace)[is.na(replace)]] 
    return(replace(x, lgl, replace[x_nms[lgl]]))
  } else if (length(replace)==4) {
    return(replace)
  } else if (!is.null(replace)){
    warning(paste0(repl_nm, " is niether length 4 or named. Using defaults:\n", print_output(x)), call. = F)
  }
  return(x)
}

# @title check positive semi definite matrix
# @name is_positive_semi_definite
# @description drop and replace for matrixcalc::is.positive.semi.definite.
# This is the only function we use from said package, thus it does not
# seem right to import this with dr4pl
# @keywords internal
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


abortifnot <- function(expr, msg = NULL) {
  msg <- msg %||% paste0("expression `", deparse(substitute(expr)),"` was not TRUE")
  if(!expr)
    stop(msg, call. = F)
}

print_output <- function(x, ...) {
  out <- capture.output(print(x, ...))
  paste0(out, collapse = "\n")
}

check_feasible_constraints <- function(theta, mat, vec) {
  res <- mat%*%theta<vec
  if(any(res)) {
    stop(
      "Initial parameter values are not in the interior of the feasible region.\n",
      "Estimated Parameters:\n",
      print_output(theta),
      "\nFailed Constraints:\n",
      stop_constr_msg(theta, mat[res,, drop = F], vec[res]), call. = F
    )
  }
}

stop_constr_msg <- function(theta, mat, vec){
  mat <- split(mat, seq_len(nrow(mat)))
  out <- mapply(constr_error_msg, theta = list(theta), mat = mat, vec = vec)
  paste0(out, "\n")
}
constr_error_msg <- function(theta, mat, vec){
  index <- mat!=0
  mat_vals <- mat[index]
  signs <- sign(mat_vals)*sign(theta[index])
  scalar <- ifelse(abs(mat_vals)==1, "", paste0(abs(mat_vals),"*"))
  msg_vals <- paste0(scalar,abs(theta[index]))
  msg_vals <- weave_signs(msg_vals, signs)
  wi <- which(index)
  theta_msg <- paste("theta",wi, sep = "_")
  if(any(wi==2)){
    theta_msg[wi==2] <- paste0("log10(",theta_msg[wi==2],")")
  }
  theta_msg <- paste0(scalar, theta_msg)
  theta_msg <- weave_signs(theta_msg, sign(mat_vals))


  paste(theta_msg, "=", msg_vals, " >= ", vec)

}

weave_signs <- function(x, signs) {
  n <- length(x)
  if(n>1){
    x[2:n] <- paste(ifelse(signs[2:n]>=0,"+","-"), x[2:n])
  }

  x[1] <- paste0(ifelse(signs[1]>=0,"","- "), x[1])
  paste(x ,collapse = " ")
}

# constr_error_msg(c(50000, 10, -1, 500), c(1,0,0,-1), 40)
#
#
# stop_constr_msg(c(50000, 10, -1, 500), matrix(rbind(c(2, 0, 0, -1),
#                                                       c(0, 1, 0, 0),
#                                                       c(0, -2, 0, 0),
#                                                       c(0, 0, 1, 0),
#                                                       c(0, 0, -1, 0)),
#                                                 nrow = 5,
#                                                 ncol = 4), c(0, 40, -40, -10, 10))  %>%
#   stop()

# #' @title P_hat
# #' @param obj a dr4pl object
# P_hat <- function(obj, log10 = T) {
#   parm <- if(log10) ParmToLog(coef(obj)) else LogToParm(coef(obj))
#   print(parm)
#   F. <- DerivativeF(parm, obj$data$Dose)
#   F. %*% MASS::ginv(t(F.)%*%F.) %*% t(F.)
#   # C_hat <- vcov.dr4pl(obj, coef(obj), use.Hessian = F)
#   # F.%*%C_hat%*%t(F.)
# }
# 
# #' @title dr4pl-cooks.distance
# #' @param model a dr4pl object
# cooks.distance.dr4pl <- function(model, ...) {
#   hatVal <- diag(P_hat(model))
#   resid <- residuals(model)
#   mse <- sum((resid^2)^2)/(model$sample.size - 4)
#   (residuals(model)^2) * (hatVal/((1-hatVal)^2)/(4 * mse))
# }
