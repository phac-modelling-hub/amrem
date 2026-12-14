

test_that("one single age group works",{
  
  # Don't change parameters values
  # some tests depends on them... 
  N   = 1e5
  r0  = 1.3
  A   = 1
  ng  = 7
  
  gi.means = matrix(c(4), ncol=A, byrow = TRUE)
  gi.vars  = matrix(c(1), ncol=A)
  gi.maxs  = matrix(rep(ng, times = A*A), ncol=A)
  
  gi = amrem::dist_create_matrix(means = gi.means, 
                                 vars = gi.vars, 
                                 maxs = gi.maxs)
  L = length(gi[[1]][[1]])
  
  prms = list(
    N = N,
    S0 = N,
    date.start = as.Date('2026-01-01'),
    horizon = 500,
    alpha = 0.1,
    # Contact matrix R0
    R = r0 * matrix(1.0),
    odds.testpos = c(5),
    h.prop = c(0.01, 0.02),
    h.delay = amrem::dist_create(mean = 5, var = 2, max = 10),
    fec =  amrem::dist_create(mean = 4, var = 2, max = 10),
    fec.scale = 1.0 ,
    g = gi,
    i0 = cbind(1:L)
  )
  
  obj = create(prms)
  sim = simulate(obj = obj)

  expect_true( max(sim$inc_1) > N/500)
  expect_true( max(sim$testpos_1) > 0.10)
  expect_true( max(sim$hospadm_1) > 1)
  expect_true( max(sim$ww_1) > 0)
  
  
  if(0){
  sim |> pivot_longer(cols = -time) |>
    ggplot(aes(x=time, y = value))  + 
    geom_point()+
    facet_wrap(~name, scales = 'free')
  }
})


test_that("Match the final size formula in a simple case", {
  
  
  # Theoretical final size formula for simple SIR model.
  # No analytical formula, must solve:
  # 1 - x = exp(-R0.x)
  finalsize <- function(r0) {
    x = seq(0.01,1, by = 0.01)
    y = abs(exp(-r0 * x) + x - 1)
    ii = which.min(y)
    x[ii]
  }
  
  # Parameters mirror a simple SIR model
  # with a single age group.
  

  N = c(1e5, 1e5)
  r0 = 1.3
  A = length(N)  # number of age groups
  ng = 7
  
  gi.means = matrix(c(4,4,
                      4,4), 
                    ncol=A, byrow = TRUE)
  gi.vars  = matrix(c(1,1,1,1), ncol=A)
  gi.maxs  = matrix(rep(ng, times = A*A), ncol=A)
  
  gi = amrem::dist_create_matrix(means = gi.means, 
                                 vars = gi.vars, 
                                 maxs = gi.maxs)
  L = length(gi[[1]][[1]])
  
  prms = list(
    N = N,
    S0 = N,
    date.start = as.Date.character('2026-01-01'),
    horizon = 500,
    alpha = 0,
    # Contact matrix R0
    R = r0 * rbind(
      c(1.0, 0.0),
      c(0.0, 1.0)),
     fec = c(0, 1, 1, 3, 9, 5, 2, 1),
     fec.scale = 1.0,
    odds.testpos = c(2,3),
    g = gi,
    i0 = cbind(1:L, N[2]/N[1]*(1:L))
  )

  obj = create(prms)
  sim = simulate(obj = obj, ww = F, hosp = F, testpos = F)  
  sim$Sall = sim$S_1 + sim$S_2
  
  fsize.sim  = 1 - sim$Sall[prms$horizon] / sum(N)
  fsize.theo = finalsize(r0)
  
  expect_equal(fsize.sim, expected = fsize.theo, tolerance = 0.1)  
  
  # now with a higher R0
  prms2 = prms
  mult = 2.0
  prms2$R = prms$R * mult
  
  obj2 = create(prms = prms2)
  sim = simulate(obj2, ww = F, hosp = F, testpos = F)  
  sim$Sall = sim$S_1 + sim$S_2
  
  fsize.sim  = 1 - sim$Sall[prms2$horizon] / sum(N)
  fsize.theo = finalsize(mult * r0)
  
  expect_equal(fsize.sim, expected = fsize.theo, tolerance = 0.1)  
  
})


test_that('simulation pre-checks',{
  
  prms0 = example_model_prms()
  
  prms = prms0
  prms$date.start <- NULL
  obj = create(prms)
  expect_error(simulate(obj))
  
})

test_that('i0.prop specifications',{
  
  prms0 = example_model_prms()
  
  prms = prms0
  prms$i0 <- NULL
  prms[['i0.prop']] <- 1e-4
  obj = create(prms)
  i0 = obj$prms[['i0']]
  
  nag = get_nag(obj)

# Check translation `i0.prop` to `i0` is correct
  for(j in 1:nag){
    expect_equal(i0[1,j], round(prms$N[j] * prms$i0.prop))
    expect_all_equal(i0[,nag], expected = i0[1,nag])
  }
  
  sim = simulate(obj)

  # Check that the first `L` rows of the incidence 
  # match the initial conditions
for(j in 1:nag){
  expect_equal(
    object = sim[[paste0('inc_',j)]][1:nrow(i0)], 
    expected = i0[1:nrow(i0),j])
  }

})

test_that('i0.exp specifications',{
  
  prms0 = example_model_prms()
  
  prms = prms0
  prms$i0 <- NULL
  prms[['i0.exp']] <- 4  #  1e-4
  obj = create(prms)
  i0 = obj$prms[['i0']]
  
  nag = get_nag(obj)

# Check translation `i0.exp` to `i0` is correct
  for(j in 1:nag){
    expect_equal(i0[1,j], round(prms$N[j] * 10^(-prms$i0.exp)))
    expect_all_equal(i0[,nag], expected = i0[1,nag])
  }
  
  sim = simulate(obj)

  # Check that the first `L` rows of the incidence 
  # match the initial conditions
for(j in 1:nag){
  expect_equal(
    object = sim[[paste0('inc_',j)]][1:nrow(i0)], 
    expected = i0[1:nrow(i0),j])
  }

})