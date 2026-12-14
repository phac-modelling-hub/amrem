test_that("All i0 specifications", {
  
  prms = example_model_prms_ag()
  ng = length(prms$g[[1]][[1]])
    
  # With `i0` specified
  expect_no_error(obj <- create(prms))
  
  # nothing specified, should throw error
  prms$i0 <- NULL
  expect_error(obj <- create(prms))

  # With `i0.prop` specified
  prms$i0.prop <- 1e-4
  expect_no_error(obj <- create(prms))
  i0.to.check = obj$prms$i0
  i0.target = round(obj$prms$N * prms$i0.prop, 0)

  for(k in 1:ng){
    expect_equal(i0.to.check[k,], i0.target)
  }
  
  # With `i0.exp` specified
  prms$i0.prop <- NULL
  prms$i0      <- NULL
  prms$i0.exp  <- 3
  expect_no_error(obj <- create(prms))
  i0.to.check = obj$prms$i0
  i0.target = round(obj$prms$N * 10^(-prms$i0.exp), 0)

  for(k in 1:ng){
    expect_equal(i0.to.check[k,], i0.target)
  }


})
