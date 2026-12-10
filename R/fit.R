
#' Helper function for prior vectors
#'
#' @param varname String. Variable name.
#' @param nag Integer. Number of age groups.
#' @param priors.dist List defining prior distributions.
#' @param n.priors Integer. Number of prior samples.
#'
#' @keywords internal
#' 
helper_priors_vec <- function(varname, nag, priors.dist, n.priors) {
  p = priors.dist[[varname]][[1]]
  dist = paste0('r', p[[1]])
  param = p[2:length(p)] |> 
    as.numeric() |> 
    as.list()
  
  # Using array for computing speed
  vals = do.call(what = dist, args = c(n = n.priors * nag, param))
  res = array(data = vals, dim = c(nag, n.priors)) 
  return(res)
}


#' Helper function for prior vectors when prior defined as vector. 
#'
#' @param varname String. Variable name.
#' @param nag Integer. Number of age groups.
#' @param priors.dist List defining prior distributions.
#' @param n.priors Integer. Number of prior samples.
#'
#' @keywords internal
#' 
helper_priors_vec2 <- function(varname, nag, priors.dist, n.priors) {
  
  p = priors.dist[[varname]]
  
  if(length(p) != nag){
    stop( 'The priors specification for `',varname,
          '` must have as many distributions as number of age groups.',
          ' (',nag, ' instead of ',length(p),')')
  }
  vals = list()
  for(i in 1:nag){
    dist = paste0('r', p[[i]][[1]])
    param = p[[i]][2:length(p[[i]])] |> 
      as.numeric() |> 
      as.list()
    vals[[i]] = do.call(what = dist, 
                        args = c(n = n.priors * nag, param))
  }
  
  # Using array for computing speed
  res = do.call(rbind, vals)
  return(res)
}



#' Helper function for prior matrices.
#'
#' @param varname String. Variable name.
#' @param nag Integer. Number of age groups.
#' @param priors.dist List defining prior distributions.
#' @param n.priors Integer. Number of prior samples.
#'
#' @keywords internal
#' 
helper_priors_mat <- function(varname, nag, priors.dist, n.priors) {
  p = priors.dist[[varname]][[1]]
  
  dist = paste0('r', p[1])
  param = p[2:length(p)] |> 
    as.numeric() |> 
    as.list()
  
  # Using array for computing speed
  vals = do.call(what = dist, args = c(n = n.priors * nag^2, param))
  res = array(data = vals, dim = c(nag, nag, n.priors))  # 3D array: 2×2×n
  return(res)
}


#' Helper function to generate priors
#' for a parameter defined a matrix format
#'
#' @param varname String. Name of the variable.
#' @param nag Integer. Number of age groups.
#' @param priors.dist List defining the prior 
#' distribution for each matrix element.
#' @param n.priors Integer. Number of prior samples.
#'
#' @returns Array of prior values.
#' @keywords internal
#'
helper_priors_mat2 <- function(varname, nag, priors.dist, n.priors) {
  # varname = 'R'  
  
  vals = list()
  
  # Build the priors of the matrix, 
  # element by element
  for(i in 1:nag){
    vals[[i]] = list()
    for(j in 1:nag){
      z = paste0('r',i,'c',j)
      prior_ij = priors.dist[[varname]][[z]]
      prior_ij
      
      dist = paste0('r', prior_ij[[1]])
      param = prior_ij[2:length(prior_ij)] |> 
        as.numeric() |> 
        as.list()
      
      vals[[i]][[j]] = do.call(what = dist, 
                               args = c(n = n.priors, param))
      
    }
  }
  # vals
  
  # Using array for computing speed
  # 3D array: nag × nag × npriors
  res = helper_list_to_array(vals)
  return(res)
}


#' Helper to convert a list into an array
#'
#' @param x List
#'
#' @returns Array
#' @keywords internal
#'
helper_list_to_array <- function(x) {
  M <- length(x)
  N <- length(x[[1]][[1]])
  
  # Convert each row list (over j) to an N x M matrix, then stack over i
  row_mats <- lapply(x, function(row) simplify2array(row))  # each is N x M
  A_tmp <- simplify2array(row_mats)                         # N x M x M (dims: elements, j, i)
  A <- aperm(A_tmp, c(3, 2, 1))                             # M x M x N
  return(A)
}

#' Helper function for type of data fit
#'
#' @param v String. Name of variable.
#' @param nam String vector. Names of all variables.
#' @param x List.
#'
#' @keywords internal
#' 
helper_fit_data_type <- function(v,nam,x) {
  x[[v]] = FALSE
  if(any(grepl(v,nam))) x[[v]] = TRUE
  return(x)
}


is_param_matrix <- function(x) {
  res = FALSE
  if(x %in% get_param_matrix_type()) 
    res = TRUE
  return(res)
}



is_param_vect <- function(x) {
  res = FALSE
  if(x %in% get_param_vector_type()) 
    res = TRUE
  return(res)
}

#' Generate priors
#'
#' @param priors.dist List defining the priors.
#' @param nag Integer. Number of age groups.
#'
#' @returns List of priors arrays.
#' @keywords internal
#' 
generate_priors <- function(priors.dist, n.priors, nag) {
  
  if(0){ # DEBUG
    nag = 2
    n.priors = 100
    priors.dist = list(
      R = list(
        r1c1 = c('unif', 0.1, 0.3),
        r2c1 = c('unif', 0.5, 0.9),
        r1c2 = c('unif', 1.1, 1.5),
        r2c2 = c('unif', 1.6, 2.1)
      ),
      odds.testpos = list(c('unif', 0.9, 100)),
      h.prop = list(
        c('unif', 0.2, 0.3),
        c('unif', 0.0, 0.1)
      )
    ) 
  }
  
  nmp = names(priors.dist)
  
  res = list()
  
  for(x in nmp){
    
    message('generating priors for ',x)
    
    npx = length(priors.dist[[x]])
    
    if(!is_param_vect(x) & !is_param_matrix(x)) 
      stop('Prior variable `',x,'` of unknown type (vector or matrix?).')
    
    if(is_param_matrix(x)){
      if(npx == 1){
        res[[x]] = helper_priors_mat(
          varname     = x, 
          nag         = nag, 
          priors.dist = priors.dist,
          n.priors    = n.priors)
      }
      if(npx == nag^2 & nag > 1){
        res[[x]] = helper_priors_mat2(
          varname     = x, 
          nag         = nag, 
          priors.dist = priors.dist,
          n.priors    = n.priors)
      }
    }
    
    if(is_param_vect(x)){
        
        if(npx == 1){
          res[[x]] = helper_priors_vec(
            varname     = x, 
            nag         = nag, 
            priors.dist = priors.dist,
            n.priors    = n.priors)
        }
        if(npx == nag){
          res[[x]] = helper_priors_vec2(
            varname     = x, 
            nag         = nag, 
            priors.dist = priors.dist,
            n.priors    = n.priors)
      }
    }
  }

  return(res)
}


#' Helper function to extract posterior distribution
#'
#' @keywords internal
#' 
extract_post <- function(i, x) {
  d = dim(x)
  res = NULL
  if(length(d)==2) res = x[,i]
  if(length(d)==3) res = x[,,i]
  return(res)
}


#' Simulation used in fit algorithm 
#' to calculate error from data
#'
#' @param i Integer. Index
#' @param obj List. Model object.
#' @param priors Dataframe of priors.
#'
#' @returns Dataframe of prior indices and errors.
#' @keywords internal
#'
simulate_fit_unit <- function(i, obj, priors) {
  
  # Retrieve priors values
  priors.names = names(priors)
  for(nam in priors.names){
    if(!is.matrix(obj$prms[[nam]])) obj$prms[[nam]] = priors[[nam]][,i]
    if( is.matrix(obj$prms[[nam]])) obj$prms[[nam]] = as.matrix(priors[[nam]][,,i])
  }
  
  # Simulate with ith prior value
  sim = amrem::simulate(obj)
  sim$idx = i 
  
  if(0){ # DEBUG
    ggplot(sim, aes(x=date, y = testpos_1)) + geom_line()
  }
  
  return(sim)
}


#' Type of data fitted.
#'
#' @param data Dataframe of observed data.
#'
#' @returns Named logical vector. Element is TRUE if data type is fitted.
#' @keywords internal
#'
fit_data_type <- function(data, requested) {
  x = list()
  nam = names(data)
  u = c('testpos', 'hospadm', 'ww')
  x = sapply(u, helper_fit_data_type, nam, x, USE.NAMES = FALSE)
  # x
  # requested
  stopifnot(all(requested %in% names(x)))
  out = x[requested]
  return(out)
}



#' Normalize element values of a vector to [0,1] using its min and max values.
#'
#' @param x Numeric vector.
#' @returns Normalized vector.
#' @export
#'
normalize_minmax <- function(x) {
  minx = min(x)
  maxx = max(x)
  #TODO: deal with case min = max
  return( (x-minx)/(maxx-minx) )
}

#' Error function. 
#'
#' @param target Target value to fit.
#' @param value Actual value simulated.
#'
#' @keywords internal
#' 
error_fct <- function(target, value) {
  err = (target - value)^2
  # Errors are normalized in order to be compared 
  # across different fitted variables that may be 
  # different orders of magnitude apart (eg positivity and hosp count)
  err.n = normalize_minmax(err)
  return(err.n)
}

#' Calculate the fitting error
#'
#' @param data.type 
#' @param data 
#' @param dfsim 
#' @param nag 
#'
#' @returns Dataframe of errors, corresponding prior indices and variable name fitted.
#' @keywords internal
#'
calc_fit_errors <- function(data.type, data, dfsim, nag) {
  if(0) {
    data.type = 'hospadm'
    data.type = 'testpos'
    data.type = 'ww'
  }
  
  nam.data = get_data_names(data.type, nag)
  nam.sim  = get_sim_varnames(data.type, nag)
  
  tmp = list()
  for(i in 1:nag){
    # print(i)
    data.i = data[[nam.data[i] ]]
    
    # Make the left_join faster by trimming the data
    data.i$date = as.Date(data.i$date)
    dfsim.i = dfsim[dfsim$date %in% data.i$date,]
    
    thejoin = dplyr::left_join(data.i, dfsim.i, by = 'date') 
    
    target = thejoin$value
    value  = thejoin[[ nam.sim[i] ]]

    err = error_fct(target = target, value  = value)
    
    tmp[[i]] = data.frame(
      time      = thejoin$date,
      idx       = thejoin$idx,
      error     = err,
      residual  = target - value,
      target    = target,
      data.name = nam.data[i]
    )
  }
  res = do.call(rbind, tmp)
  return(res)
}

#' Fit a model object to data.
#'
#' @param obj List Model object as returned by \code{amrem::create()}.
#' @param prms.fit List Parameters related to the fitting algorithm. 
#' @param data List Data to fit the model to. 
#'
#' @returns A list containing multiple fit outputs...
#' @export
#'
#' @examples foo = fit()
#' 
fit <- function(obj, prms.fit, data) {
  
  # Extract number of age groups
  nag = length(obj$prms$N)
  
  # Check consistency of fit parameters
  check_prms_fit(prms.fit, nag)
  check_data_fit(data)
  check_data_fit_date(data, obj)
  
  print_model_prms(obj$prms)
  
  # Generate prior samples
  n.priors = prms.fit$n.priors
  priors = generate_priors(
    priors.dist = prms.fit$priors.dist,
    n.priors    = n.priors,
    nag         = nag)

  requested = prms.fit$data.used.fit
  fit.data.type = fit_data_type(data, requested)
  
  # Simulate epidemic for each prior
  n.cores = prms.fit$n.cores
  
  message('\nFitting specifications:',
          '\n n.priors: ', prms.fit$n.priors,
          '\n p.accept: ', prms.fit$p.accept,
          '\n n.accept: ', prms.fit$p.accept * prms.fit$n.priors,
          '\n n.cores : ', n.cores
  )
  message('Data type(s) used to fit: ',
          paste(names(fit.data.type)[as.logical(fit.data.type)], 
                collapse = ', '))
  
  nf = paste(names(prms.fit), collapse = '; ')
  message(nf)
  
  snowfall::sfInit(parallel = n.cores > 1, cpus = n.cores)
  snowfall::sfExportAll()
  
  z = snowfall::sfLapply(
    x      = 1:n.priors, 
    fun    = simulate_fit_unit, 
    obj    = obj, 
    priors = priors)
  
  snowfall::sfStop()
  
  dfsim = dplyr::bind_rows(z) 
  
  # Calculate errors
  errs = lapply(
    X     = prms.fit$data.used.fit,
    FUN   = calc_fit_errors, 
    data  = data, 
    dfsim = dfsim, 
    nag   = nag) |> 
    dplyr::bind_rows()
  
  # The total error can sum either:
  #  - simply the sum of errors from all data sources
  #  - sum the *rank* of the errors from all data sources
  # The rank-based sum should be less sensitive to 
  # potential very large errors that could impact 
  # the balance of errors between data sources.
  ranked.err = prms.fit$ranked.err 

  if(!ranked.err){
    errs2 = errs |> 
      dplyr::group_by(idx) |>
      dplyr::summarise(z = sqrt( sum(error) ), 
                       .groups = 'drop')
  }
  if(ranked.err){
    tmperr = errs |> 
      dplyr::group_by(idx, data.name) |>
      dplyr::summarize(s = sum(error), .groups = 'drop') |>
      dplyr::group_by(data.name) |>
      dplyr::mutate(rank = dplyr::dense_rank(s)) 
    
    errs2 = tmperr |> 
      dplyr::group_by(idx) |>
      dplyr::summarise(z = sqrt( sum(rank) ), 
                       .groups = 'drop')
  }
  
  # Total errors, sorted.
   errs.sorted = errs2 |> 
    # Renormalize over [0;1] for convenience
    dplyr::mutate(err.total = (z - min(z))/(max(z) - min(z))  ) |>
    dplyr::arrange(err.total)

  # Select the best priors as posteriors,
  # based on the total error:
  n.post = round(prms.fit$p.accept * n.priors)
  idx.post = errs.sorted$idx[1:n.post]
  
  if(0){ # DEBUG
    plot(errs.sorted$err.total, log='xy', las=1, typ='s', main = 'ABC errors') 
    grid()
    abline(v=n.post, col = 'blue', lwd=3)
  }
  
  # Extract posterior distribution, trajectories, and errors
  post = list()
  for(a in names(priors)){
    post[[a]] = lapply(idx.post, extract_post, x = priors[[a]])
  }
  
  simpost = dfsim |> 
    dplyr::filter(idx %in% idx.post)
 
  errs$is.post = (errs$idx %in% idx.post)
  
  check.errs.post = (length(unique(errs$idx[errs$is.post])) ==  n.post)
  if(!check.errs.post) stop('Posterior errors filter failed.')

  if(0){ # DEBUG
    simpost |> 
      ggplot(aes(x=date)) +
      geom_point(data = data$hospadm_2, aes(x=date, y=value))+
      geom_line(aes(y=hospadm_2, group = idx)) 
  }

  res = list(
    obj      = obj,
    post     = post,
    priors   = priors,
    prms.fit = prms.fit, 
    data     = data,
    simtraj  = dfsim,   # all simulated trajectories (:priors)
    simpost  = simpost, # posterior trajectories only
    errors   = errs,
    errorsTotal = errs.sorted
  )
  
  return(res)
}


if(0){ # --- Application example ----
  
  devtools::load_all()
  
  model.prms = example_model_prms()
  date.obs = model.prms$date.start + 12*c(1:10)
  data = example_simulated_data(model.prms = model.prms, 
                                date.obs = date.obs)
  
  
  model.prms$R
  model.prms$h.prop
  model.prms$odds.testpos
  
  # Parameters for the fitting algorithm
  prms.fit = list(
    data.used.fit = c('testpos', 'hospadm'),
    n.priors      = 3e3,
    p.accept      = 1e-2,
    ranked.err    = TRUE,
    priors.dist = list(
      R = list(
        r1c1 = c('unif', 0.90, 2.0),
        r2c1 = c('unif', 0.05, 0.7),
        r1c2 = c('unif', 0.05, 0.7),
        r2c2 = c('unif', 0.80, 1.6)
      ), 
      # fec.scale = list(c('unif', 0.01, 1)),
      odds.testpos = list(
        c('unif', 0.7, 2),
        c('unif', 15, 30)),
      h.prop       = list(
        c('unif', 0.0, 0.05)
      )),
    n.cores = 1
  )
  
  
  # Starting point model to feed fit
  obj = amrem::create(model.prms)
  
  system.time({
    fitobj = fit(obj, 
                 prms.fit = prms.fit, 
                 data = data)  
  })  
  
  ci = 0.90
  g.fit.traj = plot_fit_traj(fitobj = fitobj, ci = ci)
  g.fit.traj
  
  gfp = plot_fit_post(fitobj = fitobj, ci = ci,
                      true.values = model.prms)
  
  g.fit.post = patchwork::wrap_plots(gfp)
  
  tmp2d = plot_fit_post_2d(fitobj)
  g.fit.2d = patchwork::wrap_plots(tmp2d)
  
  gerr = plot_fit_errors(fitobj)
  g.fit.err = patchwork::wrap_plots(gerr)
  
  fname = paste0('tmp-',reem::timestamp_short(), '.pdf')
  pdf(fname, width=24, height = 15)
  plot(g.fit.traj)
  plot(g.fit.post)
  plot(g.fit.2d)
  plot(g.fit.err)
  dev.off()
  
}


if(0){ # --- Application 5 age groups ----
  
  devtools::load_all()
  
  model.prms = example_model_prms_ag()
  date.obs = model.prms$date.start + 12*c(1:10)
  data = example_simulated_data2(model.prms = model.prms, 
                                date.obs = date.obs)
  
  
  model.prms$R
  model.prms$h.prop
  model.prms$odds.testpos
  
  # Parameters for the fitting algorithm
  prms.fit = list(
    data.used.fit = c('testpos', 'hospadm'),
    n.priors      = 5e3,
    p.accept      = 1e-2,
    priors.dist = list(
      R = list(c('unif', 0.10, 2.0)),
      odds.testpos = list(c('unif', 0.1, 15)),
      h.prop       = list(c('unif', 0.0, 0.05))),
    n.cores = 1
  )
  
  
  # Starting point model to feed fit
  obj = amrem::create(model.prms)
  
  system.time({
    fitobj = fit(obj, 
                 prms.fit = prms.fit, 
                 data = data)  
  })  
  
  ci = 0.90
  g.fit.traj = plot_fit_traj(fitobj = fitobj, ci = ci)
  # g.fit.traj
  
  gfp = plot_fit_post(fitobj = fitobj, ci = ci,
                      true.values = model.prms)
  
  g.fit.post = patchwork::wrap_plots(gfp)
  
  # tmp2d = plot_fit_post_2d(fitobj)
  # g.fit.2d = patchwork::wrap_plots(tmp2d)
  
  gerr = plot_fit_errors(fitobj)
  g.fit.err = patchwork::wrap_plots(gerr)
  
  fname = paste0('tmp-',reem::timestamp_short(), '.pdf')
  pdf(fname, width=24, height = 15)
  plot(g.fit.traj)
  plot(g.fit.post)
  # plot(g.fit.2d)
  plot(g.fit.err)
  dev.off()
  
}

if(0){
  # Fri Apr 17 15:14:43 2026 ------------------------------
  # see K/work
  
}
