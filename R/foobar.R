
###
###  File for testing and debugging
###

if(FALSE){
  
  library(tidyr)
  library(dplyr)
  library(ggplot2) ; theme_set(theme_bw())
  library(lubridate)
  library(stringr)
  library(patchwork)
 
  
  if(0){
    devtools::document()
    devtools::load_all(recompile = TRUE)
    devtools::test()
    # devtools::build(vignette = FALSE)
    devtools::install()  # Use load_all() for dev work to avoid Rtools PATH issues 

    install.packages(
      "../amrem_0.11.6.tar.gz", 
      repos = NULL, 
      type = "source", 
       INSTALL_opts = c("--no-multiarch"))
  }

  library(amrem)
  # devtools::load_all()
  message('amrem version: ', packageVersion('amrem'))

  set.seed(12345) 
  
  
  # ---- One Age Group ----
  
 
  # --- Data
  
  data.long = readRDS('ab-rsv.rds') |> 
    mutate(age_group = 'all')
  
  dictionary = data.frame(
    amrem = c('testpos', 'hospadm'),
    name = c('positivity', 'hosp')
   )
      
  data = digest_long_data(data = data.long, dictionary = dictionary)
  
  if(0){
    ww = readRDS('ww.rds')
    ww.rsv.ab = ww |> 
      filter(between(date, ymd('2025-07-01'), ymd('2026-06-01')),  
             pathogen == 'rsv-all', 
             grepl('Calgary', site_name)) |> 
      group_by(date) |> 
      summarise(value = mean(concadj.mle, na.rm = TRUE)) |>
      filter(!is.nan(value))
    data[['ww_1']] = ww.rsv.ab
  }
  g.data = amrem::plot_data_list(data)
  
  # --- Model parameters 
  
  model.prms = example_model_prms_ag(
    N = 5e6, 
    S0.prop = 0.75,
    h.prop = 0.007, 
    odds.testpos = 20)
  
  model.prms$date.start = ymd('2025-07-01')
  model.prms$horizon = 360
  
  # Starting point model to feed fit
  obj = amrem::create(model.prms)
  sim = amrem::simulate(obj)
  plot_timeseries(sim) / g.data
  nag = amrem::get_nag(obj)

  prms.fit = list(
    data.used.fit = c('testpos'),
    # data.used.fit = c('testpos', 'hospadm', 'ww'),
    n.priors      = 5e3,
    p.accept      = 5e-3,
    ranked.err    = TRUE,
    priors.dist = list(
      # fec.scale    = list(c('exp', 200)),
      # i0.prop       = list(c('unif', 1e-5, 0.10)),
      i0.exp        = list(c('unif', 2, 6)),
      R            = list(c('unif', 1.00, 5.0)),
      alpha        = list(c('unif', 0, 4)),
      S0.prop      = list(c('unif', 0.3, 0.99)),
      odds.testpos = list(c('unif', 5, 100))
      # h.prop       = list(c('unif', 0.001, 0.3))  #  list(c('beta', 1 , 50))
    ),
    n.cores = 1
  )
 
  system.time({ 
    fitobj = fit(obj, 
                 prms.fit = prms.fit, 
                 data = data)  
  })
  ci = 0.90
  g.fit.traj = plot_fit_traj(fitobj = fitobj, ci = ci)
  g.fit.traj
  
  format(object.size(fitobj), units = 'MB')
  format(object.size(g.fit.traj), units = 'MB')


  gfp = plot_fit_post(fitobj = fitobj, ci = ci)
  
  g.fit.post = patchwork::wrap_plots(gfp, nrow = 2)
  
  tmp2d = plot_fit_post_2d(fitobj)
  g.fit.2d = patchwork::wrap_plots(tmp2d)
  
  gerr = plot_fit_errors(fitobj)
  g.fit.err = patchwork::wrap_plots(gerr)

  errs = fitobj$errors
  unique(errs$idx[errs$is.post])

  
  fname = paste0('amrem-plot-fit-',reem::timestamp_short(), '.pdf')
  
  message('saving plot...')
  pdf(fname, width=9*nag, height = 6*nag)
  plot(g.fit.traj)
  plot(g.fit.post)
  plot(g.fit.2d)
  plot(g.fit.err)
  dev.off()
  
  
}
