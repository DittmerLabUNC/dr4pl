


new_dr4pl_theta <- function(x) {
  valid_dr4pl_theta(x)
  structure(name_theta(x), class = c("dr4pl_theta", "dr4pl_param"))
}

ParmToLog <- function(x) UseMethod('ParmToLog')
ParmToLog.dr4pl_theta <- function(x){
  x[2] <- log10(x[2])
  class(x) <- replace(class(x), class(x)=="dr4pl_theta", "dr4pl_log10")
  name_theta(x)
}
ParmToLog.dr4pl_log10 <- function(x) {
  warning("Called ParmToLog when theta is already Log")
  x
}

LogToParm <- function(x) UseMethod("LogToParm")
LogToParm.dr4pl_theta <- function(x) {
  warning("called LogToParm when theta is already Parm.")
  x
}

LogToParm.dr4pl_log10 <- function(x) {
  x[2] <- 10^(x[2])
  class(x) <- replace(class(x), class(x)=="dr4pl_log10", "dr4pl_theta")
  name_theta(x)
}

name_theta <- function(theta) UseMethod('name_theta')
name_theta.dr4pl_theta <- function(theta) {
  if(theta[3]<=0) {
    names(theta) <- c("UpperLimit", "IC50", "Slope", "LowerLimit")
  } else {
    names(theta) <- c("UpperLimit", "EC50", "Slope", "LowerLimit")
  }
  theta
}
name_theta.numeric <- name_theta.dr4pl_theta
name_theta.dr4pl_log10 <- function(theta) {
  if(theta[3]<=0) {
    names(theta) <- c("UpperLimit", "Log(IC50)", "Slope", "LowerLimit")
  } else {
    names(theta) <- c("UpperLimit", "Log(EC50)", "Slope", "LowerLimit")
  }
  theta
}


print.dr4pl_param <- function(x){
  txt <- mapply(FUN = function(nam, val){
    format(c(nam, as.character(val)), justify = "right")
  }, nam = names(x), val = x)
  txt <- apply(txt, 1,paste, collapse = "\t")
  txt <- paste(txt, collapse = "\n")
  cat(txt, "\n")
  invisible(x)
}
