
#' @importFrom generics augment
#' @export
generics::augment

#' @title Augment data with dr4pl
#' @name dr4pl-augment
#' @param x dr4pl object
#' @param data new data to use
#' @export
augment.dr4pl <- function(x,
                          data = NULL,
                          ...) {

  data <- data %||% x$data
  mapping <- parse_dr4pl_mapping(x$call)
  .dose <- eval(mapping$Dose, data)
  .resp <- eval(mapping$Response, data)
  .fitted <- MeanResponse(coef(x), x = .dose)
  .resid <- residuals(coef(x), x = .dose, y = .resp)
  #.cooks <- cooks.distance(x)
  data[['.fitted']] <- .fitted
  data[['.resid']] <- .resid
 # data[['.cooksd']] <- .cooks
  if(require(tibble, quietly = T)){
    return(as_tibble(data))
  } else {
    return(data)
  }

}


parse_dr4pl_mapping <- function(call){
 # browser()
  args <- call_args(call)
  args <- switch(names(args)[1],
         formula = mapping_parser("parse_formula", args),
         data = mapping_parser("parse_data", args),
         mapping_parser("parse_default", args))
  arg_parse(args)
}

mapping_parser <- function(.class, args) {
  structure(args, class = .class)
}

arg_parse <- function(args) UseMethod('arg_parse')
arg_parse.parse_formula <- function(args) {
  list(
    Response = args[[1]][[2]],
    Dose = args[[1]][[3]]
  )
}
arg_parse.parse_data <- function(args) {
  list(
    Response = args$response,
    Dose = args$dose
  )
}

call_args <- function(call){
  args <- as.list(call[-1])
  stats::setNames(args, nm = names(args))
}
