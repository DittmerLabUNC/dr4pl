


is_named <- function(x) !is.null(attr(x, 'names'))

replace_theta <- function(x, replace) {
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
    return(replace(x, x_nms %in% r_nms, replace[r_nms %in% x_nms]))
  } else if (length(replace)==4) {
    return(replace)
  }
  return(x)
}

dr4pl_constr_ptype <- function(value = NA_real_) {
  structure(c(theta_1 = value,
              theta_2 = value,
              theta_3 = value,
              theta_4 = value))
}

dr4pl_constr <- function(lowerl = NULL, upperl = NULL) {
  
  structure(
    list(
      upperl = replace_theta(dr4pl_constr_ptype(Inf), upperl),
      lowerl = replace_theta(dr4pl_constr_ptype(-Inf), lowerl)
    ),
    class = "dr4pl_constraints"
  )
}

print.dr4pl_constraints <- function(x, ...){
  out <- data.frame(lowerl = x$lowerl,
                    upperl = x$upperl)
}


make_dr4pl_constraints <- function(constr, trend = "auto") {
  
  constr.mat <- matrix(c(1, 0, 0, -1), nrow = 1, ncol = 4)
  constr.vec <- 0
  upperl <- constr$upperl
  lowerl <- constr$lowerl
  # Impose a constraint on the slope parameter based on the function argument
  # "trend".
  if(trend == "decreasing") {
    
    constr.mat <- rbind(constr.mat, matrix(c(0, 0, -1, 0), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, 0)
  } else if(trend == "increasing") {
    
    constr.mat <- rbind(constr.mat, matrix(c(0, 0, 1, 0), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, 0)
  }
  
  #Impose constraints on upper limit and or lower limit
  #"upperl" and "lowerl"
  if(any(upperl<lowerl)) {
    stop("upperl must be greater than lowerl\n",
         paste(capture.output(print(const[upperl<lowerl,])), collapse = "\n"))
  }
  if(!is.infinite(upperl[1])){
    constr.mat <- rbind(constr.mat, matrix(c(-1, 0, 0, 0), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, -1*upperl[1])
  }
  if(!is.infinite(upperl[2])){
    constr.mat <- rbind(constr.mat, matrix(c(0, -1, 0, 0), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, -1*log10(upperl[2]))
  }
  if(!is.infinite(upperl[3])){
    constr.mat <- rbind(constr.mat, matrix(c(0, 0, -1, 0), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, -1*upperl[3])
  }
  if(!is.infinite(upperl[4])){
    constr.mat <- rbind(constr.mat, matrix(c(0, 0, 0, -1), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, -1*upperl[4])
  }
  
  if(!is.infinite(lowerl[1])){
    constr.mat <- rbind(constr.mat, matrix(c(1, 0, 0, 0), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, lowerl[1])
  }
  if(!is.infinite(lowerl[2])){
    constr.mat <- rbind(constr.mat, matrix(c(0, 1, 0, 0), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, log10(lowerl[2]))
  }
  if(!is.infinite(lowerl[3])){
    constr.mat <- rbind(constr.mat, matrix(c(0, 0, 1, 0), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, lowerl[3])
  }
  if(!is.infinite(lowerl[4])){
    constr.mat <- rbind(constr.mat, matrix(c(0, 0, 0, 1), nrow = 1, ncol = 4))
    constr.vec <- c(constr.vec, lowerl[4])
  }
  
  res <- list(
    constr.mat = constr.mat,
    constr.vec = constr.vec
  )
  return(res)
 
}
