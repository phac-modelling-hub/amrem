#' Create an `amrem` model object.
#'
#' @param prms List. Model parameters.
#' @param name String. Name of the model.
#' @param check.prms Logical. Check parameters (default = TRUE).
#'
#' @returns List
#' @export
#'
#' @examples  1+1 #TODO
#' 
create <- function(prms, name = "no_name", check.prms = TRUE) {
  
  if(check.prms) check_prms_create(prms)
  if(! is.character(name)) 
    stop('Argument `name` must be a character string.')
  
  prms = process_prms_i0(prms)
  
  return( list(
    name = name, 
    prms = prms
  ))
}



#' Converts `i0.prop` into incidence matrix `i0`
#'
#' @param prms List of model parameters
#'
#' @returns List of model parameters
#' @keywords internal
#'
translate_i0prop_to_i0 <- function(prms) {
  
  if(any(prms[['i0.prop']] <= 0 | prms[['i0.prop']] >= 1)) 
    stop('Parameter `i0.prop` must be a numeric value between 0 and 1.')
  
  L     = length(prms[['g']][[1]][[1]])
  nag   = length(prms[['N']])
  value = round(prms[['i0.prop']] * prms[['N']], 0)
  i0    = matrix(value, nrow = L, ncol = nag, byrow = TRUE)
  
  prms[['i0']] = i0
  return(prms)
}


translate_i0exp_to_i0 <- function(prms) {
  
  if(any(prms[['i0.exp']] <= 0)) 
    stop('Parameter `i0.exp` must be positive. (i0 = 10^(-i0.exp)).')
  
  L     = length(prms[['g']][[1]][[1]])
  nag   = length(prms[['N']])
  value = round(10^(-prms[['i0.exp']]) * prms[['N']], 0)
  i0    = matrix(value, nrow = L, ncol = nag, byrow = TRUE)
  
  prms[['i0']] = i0
  return(prms)
}


#' Process model parameters for initial incidence `i0`, `i0.prop`, or `i0.exp`.
#'
#' @param prms List of model parameters.
#
#' @returns List of model parameters with `i0` matrix if `i0`, `i0.prop`, or `i0.exp` is present.
#'
#' @keywords internal
#'
process_prms_i0 <- function(prms) {
  
  has.i0      = 'i0' %in% names(prms)
  has.i0.prop = 'i0.prop' %in% names(prms)
  has.i0.exp  = 'i0.exp' %in% names(prms)
  
  if(has.i0 + has.i0.prop + has.i0.exp > 1) 
    stop('Parameters `i0`, `i0.prop`, and `i0.exp` are mutually exclusive. Please provide only one of them.')

  if(has.i0){
    message('Parameter `i0` is present. Checking values.')
  }
  if(has.i0.prop){
    message('Parameter `i0.prop` is present. Converting to `i0` matrix.')
  }
  if(has.i0.exp){
    message('Parameter `i0.exp` is present. Converting to `i0` matrix.')
  }
  prms = check_prms_i0(prms)

  return(prms)
}

