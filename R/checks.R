
#' Check model parameters before object creation
#'
#' @param prms List of model parameters
#'
#' @returns Nothing
#' 
check_prms_create <- function(prms) {
  
  prms = check_prms_S0(prms)
  
  # Check if critical parameters are present
  required.names = c('N', 
                     'S0',
                     'alpha', 
                     'R',
                     'g')
  
  sapply(required.names, FUN = check_prms_name, prms=prms) 
  
  if(! all(prms[['N']] > 1)) stop('Population size (N) must be larger than 1')
  if(! is.numeric(prms[['alpha']])) stop('Parameter `alpha` must be a number.')
  
  g = prms[['g']]
  if(! is.list(g) ) 
    stop('Must input a list of list for generation interval distribution.')
  if(! is.list(g[[1]]) ) 
    stop('Must input a list of list for generation interval distribution.')
  
  g.lengths = unlist(lapply(g, function(inner) sapply(inner, length)))
  if(! all(g.lengths == g.lengths[1]))
    stop('All generation interval ditrib must have the same length (support).')
  L = g.lengths[1]
 
  # Checks for "i0" and "i0.prop" parameters
  check_prms_create_i0(prms)
  
  # Checks related to fecal shedding
  has.fec = 'fec' %in% names(prms)
  has.fec.scale = 'fec.scale' %in% names(prms)
  if(has.fec & !has.fec.scale){
    stop('Parameter `fec` is present but `fec.scale` is missing. ',
         'Please specify `fec.scale` to scale the fecal shedding distribution.')
  }


  # TODO: continue checks... 
}


#' Check initial infected individuals parameters
#' @param prms List of model parameters
#' @returns Nothing
#' @keywords internal
#'
check_prms_create_i0 <- function(prms) {
  has.i0      = 'i0' %in% names(prms)
  has.i0.prop = 'i0.prop' %in% names(prms)
  has.i0.exp  = 'i0.exp' %in% names(prms)

  if(has.i0 + has.i0.prop + has.i0.exp > 1){
    stop('Model parameters inconsistency: ',
         'choose to specify either `i0`, `i0.prop`, or `i0.exp` but not more than one.')
  }

  if(has.i0 + has.i0.prop + has.i0.exp == 0){
    stop('Model parameters inconsistency: ',
         'must specify either `i0`, `i0.prop`, or `i0.exp`.')
  }

  if(has.i0){
    L = length(prms[['g']][[1]][[1]])
    nag = length(prms[['N']])

    chk = is.matrix(prms$i0)
    if(!chk) stop('Parameter `i0` must be a matrix.')
    
    if( nrow(prms$i0) != L)
      stop('Parameter `i0` must be a matrix with ', L, ' rows (the length of the generation interval).',
         ' (currently nrow(i0)=', nrow(prms$i0),')')
    
    if( ncol(prms$i0) != nag)
      stop('Parameter `i0` must be a matrix with ', nag, ' columns (the number of age groups).',
         ' (currently ncol(i0)=', ncol(prms$i0),')')
  }

  if(has.i0.prop){
    chk = is.numeric(prms$i0.prop)
    if(!chk) stop('Parameter `i0.prop` must be a numeric value between 0 and 1.')
    if(any(prms$i0.prop <= 0 | prms$i0.prop >= 1)) 
      stop('Parameter `i0.prop` must be a numeric value between 0 and 1.')
  }

  if(has.i0.exp){
    chk = is.numeric(prms$i0.exp)
    if(!chk) stop('Parameter `i0.exp` must be a numeric value.')
    if(any(prms$i0.exp <= 0)) 
      stop('Parameter `i0.exp` must be a positive numeric value.')
  }
}


#' Check if a parameter name is present. 
#'
#' @param x Name of parameter
#' @param prms List of parameters.
#'
#' @keywords internal
#'
check_prms_name <- function(x, prms) {
  if(! x %in% names(prms)) 
    stop('Parameter `', x, '` is missing from parameter list.')
}


#' Check the parameters for `simulate()` is valid.
#'
#' @param prms List of model parameters.
#'
#' @returns NULL if valid, an error if invalid.
#' @keywords internal
#'
check_prms_simulate <- function(prms) {
  
  # Check if all parameters are present
  required.names = c('N', 
                     'date.start',
                     'horizon',
                     'S0', 
                     'alpha', 
                     'R',
                     'g', 
                     'fec',
                     'odds.testpos'
                     )
  
  sapply(required.names, FUN = check_prms_name, prms=prms) 
  
  prms = check_prms_i0(prms)
  
  # Check types are valid
  stopifnot(class(prms[['N']]) == 'numeric')
  stopifnot(length(prms[['N']]) > 0)
  stopifnot(is.matrix(prms[['R']]))
  stopifnot(class(prms[['date.start']]) == 'Date')
  
  # Check consistency with number of age groups
  chk.nag = 
    all(length(prms[['N']]) == length(prms[['S0']]),
        length(prms[['N']]) == nrow(prms[['R']]),
        length(prms[['N']]) == nrow(prms[['odds.testpos']]),
        length(prms[['N']]) == ncol(prms[['i0']]))
  
  if(!chk.nag){
    stop(
      'Inconsistent dimensions associated with number of age groups.\n',
      'All dimensions below must be equal:\n',
      paste0(
        'dim N  : ', length(prms[['N']]), '\n',
        'nrow R : ', nrow(prms[['R']]), '\n',
        'ncol i0: ', ncol(prms[['i0']]), '\n',
        'dim S0 : ', length(prms[['S0']]), '\n'
      )
    )
  }
  if(is.matrix(prms[['R']])){
    if(ncol(prms[['R']]) != nrow(prms[['R']]))
      stop('Input parameter `R` for `simulate()` must be a square matrix.')
  }
  invisible(NULL)
}


#' Check if the parameters of `dist_create_matrix()` are valid.
#'
#' @param means matrix of means
#' @param vars matrix of variances
#' @param maxs matrix of maximums
#'
#' @keywords internal
#'
check_prms_dist_matrix <- function(means, vars, maxs) {
  
  stopifnot(all(dim(means) == dim(vars)))
  stopifnot(all(dim(means) == dim(maxs)))
 
  stopifnot(all(vars > 0))
  stopifnot(all(maxs > 0))

}


#' Ensure parameter `S0` is consistent
#' when `S0.prop` is specified (instead of `S0` directly).
#'
#' @param prms List of model parameters
#'
#' @returns List of (potentially modified) model parameters.
#'
check_prms_S0 <- function(prms) {
  
  has.S0      = 'S0' %in% names(prms)
  has.S0.prop = 'S0.prop' %in% names(prms)

  if(has.S0 & has.S0.prop){
    stop('Model parameters inconsistency: ',
         'choose to specify either `S0` or `S0.prop` but not both.')
  }
    
  if(has.S0.prop & !has.S0){
    
    if(length(prms[['S0.prop']]) > 1){
      if( length(prms[['S0.prop']]) != length(prms[['N']])){
        stop('Vector size for `S0.prop` (length=',length(prms[['S0.prop']]),
             ') must be either 1 ',
             'or the same length as the population size vector `N` (length=',
             length(prms[['N']]),').')
      }
    }
    
    prms[['S0']] = prms[['N']] * prms[['S0.prop']]
  }
  
  return(prms)
}



#' Check i0 specifically as it can be
#' specified as either a proportion `i0.prop`
#' or as an incidence matrix `i0`.
#' 
#' @param prms List of model parameters
#'
#' @returns List of (potentially modified) model parameters.
#'
check_prms_i0 <- function(prms) {
  if('i0.prop' %in% names(prms)) 
    prms = translate_i0prop_to_i0(prms)
  
  if('i0.exp' %in% names(prms)) 
    prms = translate_i0exp_to_i0(prms)

  if(!'i0' %in% names(prms))
    stop('Model parameter `i0`, `i0.prop`, or `i0.exp` missing.')
  
  return(prms)
}

#' Check the first element of character vector are letters.
#'
#' @param x 
#'
#' @keywords internal
#' 
check_first_letter <- function(x) {
  # x = c('unif', 1,2)
  return(grepl('^[A-Za-z]', x[1]))
}



#' Check the argument parameters for fit().
#'
#' @param prms.fit List of parameters
#' @param nag Integer. Number of age groups.
#'
#' @keywords internal
#'
check_prms_fit <- function(prms.fit, nag) {
  
  nam = names(prms.fit)
  
  check_prms_name(x = 'data.used.fit', prms = prms.fit)
  check_prms_name(x = 'n.priors', prms = prms.fit)
  check_prms_name(x = 'p.accept', prms = prms.fit)
  check_prms_name(x = 'n.cores', prms = prms.fit)
  check_prms_name(x = 'priors.dist', prms = prms.fit)
  check_prms_name(x = 'ranked.err', prms = prms.fit)
  
  pd = prms.fit[['priors.dist']]
  
  if(0){
    pd = list(
      R = list(
        r1c1 = c('unif', 0.1, 0.3),
        r2c1 = c('unif', 0.5, 0.9),
        # r1c2 = c(1233, 1.1, 1.5),
        r1c2 = c('unif', 1.1, 1.5),
        r2c2 = c('unif', 1.6, 2.1)
      ),
      odds.testpos = list(c('unif', 0.9, 100)),
      h.prop = list(
        c('unif', 0.2, 0.3),
        # c('unif', 0.2, 0.3),
        c('unif', 0.0, 0.1)
      )
    )
  }
  
  
  # The prior distributions are either
  #  - dim = 1: in that case all elements of the parameter
  #    have the same prior distribution
  #  - dim = nag: distribution specified for each element of the vector prm
  #  - dim = nag^2: distribution specified for each element of the matrix prm
  #
  ok = sapply(pd, length) %in% nag^c(0,1,2)
  if(any(!ok)){
    prob = paste(names(pd)[!ok], collapse = ', ')
    stop(paste0('The number of prior distributions for parameter(s) `',
                prob, '` is incorrect.\n',
                '(number should be either 1, ',nag,' or ',nag^2,').'))
  }
  
  # Check the list elements all have a distribution name as first sub-element.
  for(i in seq_along(pd)){
    y = sapply(pd[[i]], check_first_letter)
    if(any(!y)){
      stop('Prior distribution(s) for `', names(pd)[i], '` misspecified.')
    }
  }

}

#' Check the integrity of the data to fit.
#'
#' @param data List of dataframe.
#'
#' @returns An error if the data integrity checks fail.
#'
check_data_fit <- function(data) {
  
  # Check if data is a list of dataframes
  if(!is.list(data)) 
    stop('Data to fit must be a list of dataframes. (one element per data source)')
  if(!all(sapply(data, is.data.frame))) 
    stop('Data to fit must be a list of dataframes only.')
  
  # Check if all dataframes have the same columns
  col.names = lapply(data, colnames)
  if(!all(sapply(col.names, function(x) identical(x, col.names[[1]])))){
    stop('All dataframes in the list must have the same columns.')
  }
  
  # Check if the date column is present and is of class Date
  if(!'date' %in% colnames(data[[1]])) stop('Data to fit must have a `date` column.')
  if(!all(sapply(data, function(df) inherits(df$date, 'Date')))){
    stop('The `date` column in all dataframes must be of class Date.')
  }  
}


#' Check dates consistency between data to fit and model parameters
#'
#' @param data List of data as expected by function \code{amrem::fit()}.
#' @param obj List defining an \code{amrem} object.
#'
#' @returns An error if relevant.
#' @keywords internal
#'  
#'
check_data_fit_date <- function(data, obj) {
  
  x = do.call(rbind, data)
  
  date.last.data = max(x$date)
  date.last.sim  = obj$prms$date.start + obj$prms$horizon
  
  if(date.last.sim < date.last.data){
    msg = paste0('Model horizon is too short (',
                obj$prms$horizon,' days). ',
                'Increase it to at least ',
                obj$prms$horizon + difftime(date.last.data, 
                                            date.last.sim, 
                                            units = 'day'), 
                ' days to match the data to fit.')
    stop(msg)
  }
  
  date.first.data = min(x$date)
  date.first.sim  = obj$prms$date.start
  
  if(date.first.data < date.first.sim){
    msg = paste0('Model start date is too late (',
                 date.first.sim,'). ',
                 'It should be earlier than ',date.first.data, 
                 ' to match the data to fit.')
    stop(msg)
  }
}
