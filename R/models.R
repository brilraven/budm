# ############################
# Notes
# ############################


# ############################
# References
# ############################

# --- random
# Bate's p-value (lack of) in lmer: https://stat.ethz.ch/pipermail/r-help/2006-May/094765.html

# --- general Stan ?s related to time series
# https://discourse.mc-stan.org/t/specifying-a-time-series-multilevel-model/12481


# --- Kurz/McElreath/
# https://bookdown.org/content/4857/geocentric-models.html

# --- Kurz/Singer & Willets
# https://bookdown.org/content/4253/

# Time series: 

# [E.W.]: https://atsa-es.github.io/atsa/Lectures/Week%206/lec_11_bayes.html#21
# [some INLA-based exs]: https://www.muscardinus.be/statistics/temporal-autocorrelation-in-inla.html

# --- Nested/Crossed
# https://besjournals.onlinelibrary.wiley.com/doi/full/10.1111/j.2041-210x.2012.00251.x

# ############################
# libraries
# ############################

library(tidyverse)
library(brms)
library(tidybayes)
library(bayesplot)
library(readxl)
library("ggsci") # color palettes


theme_set(theme_bw())
cbbPalette <- c("#cccccc", "#000000", "#F0E442", "#E69F00", "#D55E00", "#a50f15", "#56B4E9", "#0072B2", "#009E73", "#006d2c", "#CC79A7","#756bb1")


zcols <- c("#006d2c","#756bb1", "#0072B2","#E69F00")
  
# ###############################
# path/workspace
# ###############################


path = paste0(getwd(),'/')

# WorkSpace = 'BUDM_Isl_NDVI_Models_3_21_25.RData' 
WorkSpace = 'BUDM_Isl_NDVI_Models_4_11_25.RData' 

# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  


# ############################
# Appendices
# ############################
# Appendix A. Simulated data
# Appendix B. Test models
# Appendix C. Sean test data
# Appendix D. Main models (w/ default priors) repeated w/out West Sand Island (zone a) and w/out zones (a & f) - Each only has 1 site
# Appendix E. Prior predicitive simulations
# Appendix F. Main models (w/ regulating priors)
# Appendix G. McElreath ex 14.1.3

# ############################
# Data
# ############################
# Appendix C. for test trials

  # ========================
  # Import ndvi data
  # ========================  


  # As of 3-21-25, Sean still has to process East Sand Island & Port of Ilwaco. 
    # --- file paths
    files  <- list.files(path = '../data/LCR_NDVI',
                         recursive=T,
                         pattern="\\.csv$",
                         full.names=T)

    # --- extract site names from file path
    file_names <- files |>
                    str_split_i("NDVI_", -1) |>
                    str_split_i("\\.", 1)
                
    d <- files |>
            map_df(read_csv, .id = 'id') |>
            dplyr::select(id, year, meanNDVI) |>
            bind_rows() |>
            mutate(
              id = as.numeric(id),
              site = file_names[id]) |>
            relocate(site)
    
     
    # --- read in/extract hydrogeomorphic zones by site name
    z <- read_xlsx('../data/ndvi_data_table_example_KT.xlsx', sheet = 2) |>
              select(HydroGeoZone, Site) |>
              rename(zone = HydroGeoZone) |>
              rename_all(tolower)
    
    
    # --- manual name corrections between d & z for join
    unique(d$site)
    # "Browns"      "Cottonwood"  "Crims"       "Deer"        "Gateway"     "Howard"      "Lord"        "Miller"     
    # "Pillar"      "Rice"        "Sand"        "Tenashilahe" "Welch"       "West_Sand"  
    
    unique(z$site)
    # "West Sand Island"       "East Sand Island"       "West end Ilwaco Harbor" "Rice"                  
    # [5] "Miller"                 "Pillar"                 "Welch"                  "Tennasillahe"          
    # [9] "Browns Island"          "Crimms"                 "Lord"                   "Howard"                
    # [13] "Cottonwood"             "Sand Island"            "Deer Island"            "Gateway"               
    # [17] "Government Island" 
    
    
    # west sand region a
    # sand region e
    
    
    length(file_names)
    # 14
    
    # ! uncertain whether file_names[11] 
    
    # 'fuzzy' joins not working well 
    # (1) fuzzy_join(d, z, 
    #            by = 'site',
    #            match_fun = list('site', stringr::str_detect))              
    # 
    
    # (2) dz <- stringdist_join(d, zones, by='site', max_dist = 6) |>
    #         arrange(id) # check |> pull(id) |> unique() 
    
    
    # --- manual alignment of names
    d[d$site == 'Browns',]$site <- 'Browns Island'
    d[d$site == 'Crims',]$site <- 'Crimms'
    d[d$site == 'Deer',]$site <- 'Deer Island'
    d[d$site == 'Tenashilahe',]$site <- 'Tennasillahe'
    d[d$site == 'West_Sand',]$site <- 'West Sand Island'
    d[d$site == 'Sand',]$site <- 'Sand Island'
    
    # --- filter z to exclude those sites not yet included in d
    zf <- z |>
            filter(!site %in% c("East Sand Island", "West end Ilwaco Harbor","Government Island"))
    
    # --- regular join
    dz <- left_join(d,zf, by = 'site') |>
          drop_na(meanNDVI) |> # added later
          mutate(yearS = year - min(year)) |> 
          arrange(id, yearS) |>
          relocate(yearS, .after = year)
    
    # check
    
    x <- unique(dz$site)
    y <- unique(d$site)
    setdiff(y,x)
    
    # =======================
    # Summaries
    # =======================
    
    summary(dz)
    #         site                 id             year          yearS          meanNDVI           zone          
    # Length:346          Min.   : 1.00   Min.   :1999   Min.   : 0.00   Min.   :0.04435   Length:346        
    # Class :character    1st Qu.: 4.00   1st Qu.:2005   1st Qu.: 6.00   1st Qu.:0.21546   Class :character  
    # Mode  :character    Median : 7.00   Median :2011   Median :12.00   Median :0.25229   Mode  :character  
    #                     Mean   : 7.48   Mean   :2011   Mean   :12.01   Mean   :0.25188                     
    #                     3rd Qu.:11.00   3rd Qu.:2017   3rd Qu.:18.00   3rd Qu.:0.30726                     
    #                     Max.   :14.00   Max.   :2023   Max.   :24.00   Max.   :0.38407              
    
    dz |> distinct_at(vars(site,zone)) |> arrange(zone)
    
    # --- go back up and filter for NAs in NDVI values
    18/nrow(dz)
    # 0.04945055
    
    stringr::str_sort(unique(dz$zone))
    # "a" "b" "c" "d" "e" "f"

    dz |> filter(is.na(zone))
    
    
    # =======================
    # Visualize
    # =======================
    library(ggokabeito)
    dz |>
      ggplot(aes(yearS, meanNDVI, col = site)) +
      geom_point() +
      geom_smooth(method = "lm", se=FALSE, lwd = 1) +
      geom_smooth(data = dz, aes(x=yearS, y=meanNDVI), method = "lm", color = 'black', linetype = 'dashed', se=FALSE) +
      facet_wrap(~site)
    
    dz |>
      ggplot(aes(yearS, meanNDVI, col = zone)) +
      geom_point() +
      geom_smooth(method = "lm", se=FALSE, lwd = 1) +
      geom_smooth(data = dz, aes(x=yearS, y=meanNDVI), method = "lm", color = 'black', lwd = 2, linetype = 'dashed', se=FALSE) +
      scale_color_okabe_ito() 
    
    
    # --- global mean
    coef(lm(meanNDVI ~ yearS, data = dz))
    # (Intercept)         yearS 
    # 0.2605924797 -0.0007255236 
   
    mean(dz$meanNDVI)
    # 0.2518
    sd(dz$meanNDVI)
    # 0.07322623
    
# ############################
# Models
# ############################
# Likelihood: Beta distribution
    
# see: https://solomonkurz.netlify.app/blog/2023-06-25-causal-inference-with-beta-regression/
 
# Contrast:
    # https://www.andrewheiss.com/blog/2021/11/08/beta-regression-guide/#b-beta-regression-bayesian-style
    #   https://www.andrewheiss.com/blog/2021/11/10/ame-bayes-re-guide/  
    #   https://www.rensvandeschoot.com/tutorials/brms-started/
      
# Note - See here for an example using ar() in brms:
    #https://stackoverflow.com/questions/78337056/specifying-nested-random-effects-in-brms
      
# Reminder: fitted vs predict
    # https://discourse.mc-stan.org/t/fitted-and-predicted-draws-on-average/12680
 
# tidybayes:
    # https://mjskay.github.io/tidybayes/articles/tidy-brms.html
    
  # =======================
  # Fits
  # =======================   
  # exploratory fits (me#) have been moved to fits/exploratory
  # based on preliminary observations, repeating model fits with only data from zones b-e
  # Some notational challenges:
    # https://stats.stackexchange.com/questions/532046/mathematical-notation-for-mixed-effect-model-with-no-intercept
    
    
    # :::::::::::::::::::::
    # data mods
    # :::::::::::::::::::::
    # See Appendix D.
    
      # --- dropping zone (a) & (b)
      # dz3 <- dz |> filter(!zone %in% c('a','f'))
      
    
    # :::::::::::::::::::::
    # Using default priors
    # :::::::::::::::::::::
    
      m0_dz3 <- brm(
                data = dz3,
                family = Beta,
                formula = meanNDVI ~ 0 + Intercept,
                # prior = prior(normal(0, 1), class = b) +
                #   prior(gamma(4, 0.1), class = phi),
                cores = 4,
                iter = 5e3,
                seed = 1973,
                file = "fits/dz3/m0_dz3"
              )
      # No warnings
    
      
      
      # bumping up the iteractions to 5e3 resolved the ESS warning. Doing the same with the above for an initial comparison.
      m00_dz3 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + (1 | site),
        # prior = prior(normal(0, 1), class = b) +
        #   prior(gamma(4, 0.1), class = phi),
        cores = 4,
        iter = 5e3,
        seed = 1973,
        file = "fits/dz3/m00_dz3"
      )
      # Warning message:
      #   Bulk Effective Samples Size (ESS) is too low, indicating posterior means and medians may be unreliable.
      #   Running the chains for more iterations may help. See
      #   https://mc-stan.org/misc/warnings.html#bulk-ess 
      # default iter: 2e3
      
      # --- get default priors for methods 1st draft:
      get_prior(m00_dz3)
      
      get_formula(m00_dz3)
      
      # --- varying intercepts across sites
      
      
      m1_dz3 <- brm(
                data = dz3,
                family = Beta,
                formula = meanNDVI ~ 0 + Intercept + yearS + (1 | site),
                # prior = prior(normal(0, 1), class = b) +
                #   prior(gamma(4, 0.1), class = phi),
                cores = 4,
                iter = 5e3,
                seed = 1973,
                file = "fits/dz3/m1_dz3"
              )
      # No Warning messages
    
      # --- varying slopes and intercepts across sites
      m2_dz3 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site),
        cores = 4,
        iter = 5e3, 
        seed = 1973,
        file = "fits/dz3/m2_dz3"
      )
      # No Warning messages
    
      # --- + effect of hydrogeomorphic zone + varying slopes and intercepts across sites
      m3_dz3 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + yearS + zone + (yearS | site),
        # prior = prior(normal(0, 1), class = b) +
        #   prior(gamma(4, 0.1), class = phi),
        cores = 4,
        iter = 5e3, 
        seed = 1973,
        file = "fits/dz3/m3_dz3"
      )
      # No warnings
      
        # --- Giving each zone its own intercept
        # I am still not savvy enough to run these properly. Chains look miserable. Ran it two different ways, unsuccessfully
        # for an approach suggested by Burkner, see: https://discourse.mc-stan.org/t/index-approach-for-categorical-predictors-in-a-multi-level-model-featuring-continuous-variables-in-brms/19924/3
        # None of these tested approaches resolved the warnings shown or improved convergence (chain behavior)
        m3b_dz3 <- brm(
          data = dz3,
          family = Beta,
          bf(
            meanNDVI ~ a + b,
            a ~ 0 + Intercept + yearS + (yearS | site),
            b ~ 0 + zone,
            # a ~ 0 + Intercept,
            # b ~ 0 + zone,
            # c ~ 0 + yearS + (yearS | site), 
            nl = TRUE),
          # prior = prior(normal(0, 1), class = b) +
          #   prior(gamma(4, 0.1), class = phi),
          cores = 4,
          iter = 5e3, 
          seed = 1973,
          file = "fits/dz3/m3b_dz3"
        )
        # Warning messages (@ 5e3 iter):
        # 1: There were 10000 transitions after warmup that exceeded the maximum treedepth. Increase max_treedepth above 10. See
        # https://mc-stan.org/misc/warnings.html#maximum-treedepth-exceeded 
        # 2: Examine the pairs() plot to diagnose sampling problems
        # 
        # 3: The largest R-hat is 2.38, indicating chains have not mixed.
        # Running the chains for more iterations may help. See
        # https://mc-stan.org/misc/warnings.html#r-hat 
        # 4: Bulk Effective Samples Size (ESS) is too low, indicating posterior means and medians may be unreliable.
        # Running the chains for more iterations may help. See
        # https://mc-stan.org/misc/warnings.html#bulk-ess 
        # 5: Tail Effective Samples Size (ESS) is too low, indicating posterior variances and tail quantiles may be unreliable.
        # Running the chains for more iterations may help. See
        # https://mc-stan.org/misc/warnings.html#tail-ess 
        
    
      # --- + interaction (hydrogeomorphic zone) x (yearS) + varying slopes and intercepts across sites
        m4_dz3 <- brm(
          data = dz3,
          family = Beta,
          formula = meanNDVI ~ 0 + Intercept + yearS * zone + (yearS | site),
          # prior = prior(normal(0, 1), class = b) +
          #   prior(gamma(4, 0.1), class = phi),
          cores = 4,
          iter = 5e3, 
          seed = 1973,
          file = "fits/dz3/m4_dz3"
        )
        # No warnings
        
          m4b_dz3 <- brm(
          data = dz3,
          family = Beta,
          formula = meanNDVI ~ 0 + Intercept + yearS:zone + (yearS | site),
          # prior = prior(normal(0, 1), class = b) +
          #   prior(gamma(4, 0.1), class = phi),
          cores = 4,
          iter = 5e3, 
          seed = 1973,
          file = "fits/dz3/m4b_dz3"
        )
      # No warnings
    
    # --- This has slopes varying across sites and i
    # me4 <- brm(
    #   data = dz,
    #   family = Beta,
    #   formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site) + (1 | zone),
    #   # prior = prior(normal(0, 1), class = b) +
    #   #   prior(gamma(4, 0.1), class = phi),
    #   cores = 4, 
    #   seed = 1973,
    #   file = "fits/fit_me4"
    # )  
    # Warning messages:
    # 1: There were 206 divergent transitions after warmup. See
    # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
    # to find out why this is a problem and how to eliminate them. 
    # 2: Examine the pairs() plot to diagnose sampling problems
 
    # --- random slope nested within sites, which are nested within zones
    # me5 <- brm(
    #   data = dz,
    #   family = Beta,
    #   formula = meanNDVI ~ 0 + Intercept + yearS + (0 + yearS | zone/site),
    #   # prior = prior(normal(0, 1), class = b) +
    #   #   prior(gamma(4, 0.1), class = phi),
    #   cores = 4, 
    #   seed = 1973,
    #   file = "fits/fit_me5"
    # )  
    # Warning messages:
    # 1: There were 35 divergent transitions after warmup. See
    # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
    # to find out why this is a problem and how to eliminate them. 
    # 2: Examine the pairs() plot to diagnose sampling problems
    
    # =======================
    # Diagnostics
    # =======================
    
      # :::::::::::::::::
      # Convergence
      # :::::::::::::::::
      
        fit <- m2_dz3 # m1_dz3, m2_dz3, m3_dz3, m4_dz3
        
        # Visualize chains
        plot(fit)
        
        # Visualize chains for site intercepts
        # post_ranef <- posterior_samples(fit, add_chain = T) |>
        #   select(-lp__, -iter, -contains("b_"), -contains("sd_"), -contains("Intercept_"))
        # 
        # mcmc_trace(post_ranef)
        
        # --- Rhat values
        rhat_vals <- brms::rhat(fit)
        bayesplot::mcmc_rhat_data(rhat_vals)
        
        bayesplot::mcmc_rhat(rhat_vals)
        
        # --- Effective sample ratio (effective sample size/chain length)   
        neff_vals <- neff_ratio(fit)
        bayesplot::mcmc_neff_data(neff_vals)
        
        # a useful heursitic is to worry about any Neff/N ratios < 0.1
        # https://cran.r-project.org/web/packages/bayesplot/vignettes/visual-mcmc-diagnostics.html#effective-sample-size
        bayesplot::mcmc_neff(neff_vals)  + theme_bw() 
        
        
        # --- autocorrelation
        # get_variables(fit)
        # https://discourse.mc-stan.org/t/hierarchical-model-with-temporal-autocorrelation/17024/9
        
        mcmc_acf(fit, pars = 'b_yearS', type = "acf")
        
        
        # --- pairs plot
        mcmc_plot(fit, type = "pairs")
      # :::::::::::::::::
      # Fits
      # :::::::::::::::::
        
        pp_check(fit) 
        
        pp_check(fit, type = "stat_2d") # not intuitive what I'm looking for here. The dot to be near the center?
        preds <- df1_w_sO.s %>%
          add_predicted_draws(fit)
        
        ggplot(preds) + 
          stat_pointinterval(aes(x = .row, y = .prediction)) +
          geom_point(aes(x = .row, y = Nfix), color = cbbPalette[7]) +
          facet_grid(fixation_location ~ rsf, scales = 'free_x')  
      
        
        
      # =======================
      # --- Model Comparison
      # =======================
      # See the following discussion on elpd_diff: https://discourse.mc-stan.org/t/loo-comparison-in-reference-to-standard-error/4009  
        
        
        m0_dz3 <- add_criterion(m0_dz3, c("loo", "waic"))
        
        m00_dz3 <- add_criterion(m00_dz3, c("loo", "waic"))
        # Warning message:
        # 6 (2.0%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m1_dz3 <- add_criterion(m1_dz3, c("loo", "waic"))
        # Warning messages:
        # 1: Found 1 observations with a pareto_k > 0.7 in model 'm1_dz3'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        # 2:6 (2.0%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m2_dz3 <- add_criterion(m2_dz3, c("loo", "waic"))
        # Warning messages:
        # 1: Found 3 observations with a pareto_k > 0.7 in model 'm2_dz3'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        # 2: 8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        psis(m2_dz3, newdata = NULL) # 3 points are bad. Which ones?
        
        library
        # using script from S.K's R.M's v2 brms v2 book; section 7.5.2 # https://bookdown.org/content/4857/ulysses-compass.html
        bad_pts <- loo::loo(m2_dz3) |> 
                    loo::pareto_k_ids(threshold = 0.5)
        dz3[bad_pts,]
        # A tibble: 4 × 6
        # site             id  year yearS meanNDVI zone 
        # <chr>         <dbl> <dbl> <dbl>    <dbl> <chr>
        # 1 Browns Island     1  2021    22    0.188 c    
        # 2 Pillar            9  2021    22    0.140 b    
        # 3 Tennasillahe     12  2021    22    0.139 b    
        # 4 Welch            13  2021    22    0.148 b    
        
        
        m3_dz3 <- add_criterion(m3_dz3, c("loo", "waic"))
        # Warning messages:
        #   1: Found 1 observations with a pareto_k > 0.7 in model 'm3_dz3'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        #   2: 8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m4_dz3 <- add_criterion(m4_dz3, c("loo", "waic"))
        # Warning messages:
        #   1: Found 3 observations with a pareto_k > 0.7 in model 'm4_dz3'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        #   2: 8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m4b_dz3 <- add_criterion(m4b_dz3, c("loo", "waic"))
        # Warning messages:
        #   1: Found 3 observations with a pareto_k > 0.7 in model 'm4_dz3'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        #   2: 8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        w_loo <- loo_compare(m0_dz3, m00_dz3, m1_dz3, m2_dz3, m3_dz3, m4_dz3, m4b_dz3, criterion = "loo") 
        print(w_loo, simplify = FALSE)
        #      elpd_diff se_diff
        # m3_dz3   0.0       0.0  
        # m2_dz3  -1.1       0.8  
        # m4_dz3  -1.2       1.3  
        # m1_dz3 -11.0       8.2  
        
        w_loo2 <- loo_compare(m00_dz3, m1_dz3, m2_dz3, m3_dz3, m4_dz3, criterion = "loo") 
        # rownames(w) <- c("M1", "M2", "M3", "M4")
        m_dz3_loo <- w_loo2[, 7:8] %>% 
                      data.frame() %>% 
                      rownames_to_column("model_name") %>% 
                      mutate(model_name = fct_reorder(model_name, looic, .desc = T)) %>% 
                      
                      ggplot(aes(x = looic, y = model_name, 
                                 xmin = looic - se_looic, 
                                 xmax = looic + se_looic)) +
                      geom_pointrange(shape = 19) +
                      labs(title = "Leave-One-Out Cross Validation",
                           x = NULL, y = NULL) +
                      theme(axis.text.x = element_text(size = 14),
                            axis.text.y = element_text(size = 20)) +
                      theme_bw()
        
        ggsave(paste0(path,'figs/dz3_Models_Comps_LOOCV.jpg'), m_dz3_loo, width = 3, height = 3, dpi = 150)
        
        "In brms, elpd_loo represents the expected log pointwise predictive density, a measure of out-of-sample predictive accuracy, while looic (LOO information criterion) is simply -2 times elpd_loo, providing an information criterion for model comparison"
        rownames(w_loo2) <- c('M3', 'M2', 'M4', 'M1', 'M0')
        m_dz3_elpd_diff <- w_loo2[, 1:2] %>% 
                              data.frame() %>% 
                              rownames_to_column("model") %>% 
                              mutate(model = fct_reorder(model, elpd_diff, .desc = T)) %>% 
                              
                              ggplot(aes(x = elpd_diff, y = model, 
                                         xmin = elpd_diff - se_diff, 
                                         xmax = elpd_diff + se_diff)) +
                              geom_pointrange(shape = 19) +
                              ylab('Models') +
                              xlab(bquote(Delta~ELPD)) +
                              # labs(title = '',
                              #      x = , y = 'Models') +
          theme(axis.title = element_text(size = 12),
                axis.text.x = element_text(size = 10),
                axis.text.y = element_text(size = 10, face = 'bold')
          ) 
        
        ggsave(paste0(path,'figs/dz3_Models_Comps_DeltaELPD.jpg'), m_dz3_elpd_diff, width = 3, height = 3, dpi = 150)
        
        ggsave(paste0(path,'figs/dz3_Models_Comps_DeltaELPD_sansTitle.jpg'), m_dz3_elpd_diff, width = 3, height = 3, dpi = 300)
        
      # =======================
      # --- ICC
      # =======================
        
        # performance::icc(m2_dz3)
        # NA
        
        performance::variance_decomposition(m1_dz3)
        ## Variance Ratio (comparable to ICC)
        # Ratio: 0.76  CI 95%: [0.68 0.82]
        
  # ==========================
  # Summaries
  # ==========================       
  
      # very handy:
        # m <- <model>
        # posterior::summarise_draws(m, "mean", "sd",  ~quantile(.x, probs = c(0.025, 0.975)))
        
    # :::::::::::::::::::::::::: 
    # 	quick parameter plots 
    # :::::::::::::::::::::::::: 
  
      # ------------------------
      # --- m0 vs. m00: compare intercepts
      # ------------------------
        
        get_variables(m0_dz3)   
          m0_dz3, m00_dz3  
          
          bind_rows(
            m0_dz3 |>
              as_draws_df() |>
              select(b_Intercept) |>
              mutate(model = 'M0'),
            
            m00_dz3 |>
              as_draws_df() |>
              select(b_Intercept) |>
              mutate(model = 'M00') 
          ) |>
          
            ggplot(aes(x = b_Intercept, color = model, fill = model)) +
            stat_halfeye(.width = c(.68, .95)) +
            geom_vline(xintercept = 0, linetype = 2) +
            scale_fill_tron(alpha = 0.5)    
        
        # ------------------------
        # --- M1
        # ------------------------  
          
          # --- m00 vs. m1: compare intercepts
          get_variables(m1_dz3)   
          
            bind_rows(
              m00_dz3 |>
                as_draws_df() |>
                select(b_Intercept) |>
                mutate(model = 'M00'),
              
              m1_dz3 |>
                as_draws_df() |>
                select(b_Intercept) |>
                mutate(model = 'M1') 
            ) |>
          
            ggplot(aes(x = b_Intercept, color = model, fill = model)) +
            stat_halfeye(.width = c(.68, .95)) +
            geom_vline(xintercept = 0, linetype = 2) +
            scale_fill_d3(alpha = 0.5)  
        
        # ------------------------
        # --- M2
        # ------------------------  
            
        # --- m1 vs. m2: compare slopes
        get_variables(m1_dz3)   
        
          bind_rows(
            m1_dz3 |>
              as_draws_df() |>
              select(b_yearS) |>
              mutate(model = 'M1'),
            
            m2_dz3 |>
              as_draws_df() |>
              select(b_yearS) |>
              mutate(model = 'M2') 
          ) |>
          
            ggplot(aes(x = b_yearS, color = model, fill = model)) +
            stat_halfeye(.width = c(.68, .95)) +
            geom_vline(xintercept = 0, linetype = 2) +
            scale_fill_d3(alpha = 0.5)  
        
          # ---  m1 vs. m2 vs m3: slope yearS 
            bind_rows(
              m1_dz3 |>
                as_draws_df() |>
                select(b_yearS) |>
                mutate(model = 'M1'),
              
              m2_dz3 |>
                as_draws_df() |>
                select(b_yearS) |>
                mutate(model = 'M2'),
              
              m3_dz3 |>
                as_draws_df() |>
                select(b_yearS) |>
                mutate(model = 'M3') 
            ) |>
              
              ggplot(aes(x = b_yearS, color = model, fill = model)) +
              stat_halfeye(.width = c(.68, .95)) +
              geom_vline(xintercept = 0, linetype = 2) +
              scale_fill_d3(alpha = 0.5)  
                  
        # ------------------------
        # --- M3
        # ------------------------ 
          
            # --- m3 year effect
            get_variables(m3_dz3)
            m3_dz3 |>
                as_draws_df() |>
                select(b_yearS) |>
                ggplot(aes(x = b_yearS)) +
                stat_halfeye(.width = c(.68, .95)) +
                geom_vline(xintercept = 0, linetype = 2) +
                scale_y_continuous(NULL, breaks = NULL) 
            
            # --- m3 zone effect
            get_variables(m3_dz3)
            m3_dz3 |>
              as_draws_df() |>
              select(b_yearS) |>
              ggplot(aes(x = b_yearS)) +
              stat_halfeye(.width = c(.68, .95)) +
              geom_vline(xintercept = 0, linetype = 2) +
              scale_y_continuous(NULL, breaks = NULL) 
            
            m3_dz3_zone_ParamPlot <- m3_dz3 |> 
                                        mcmc_plot(variable = c("b_zonec","b_zoned", "b_zonee"), 
                                                  prob = 0.68,
                                                  prob_outer = 0.95,
                                                  regex = T) +
                                          geom_vline(xintercept = 0, linetype = 'dashed') +
                                          #scale_y_discrete(labels = rev(treat_labels), limits = rev) +
                                          ggtitle("Zone effects") +
                                          theme(axis.text.y = element_text(hjust = 0),
                                                plot.title = element_text(size = 11, face = "bold"))   
            ggsave(paste0(path,'figs/m3_dz3_zone_ParamPlot.jpg'), m3_dz3_zone_ParamPlot, width = 3, height = 3, dpi = 150)
            
    
        # ------------------------
        # --- M4
        # ------------------------ 
            
          # ---  Slope estimates across: m2:m4: yearS slope
            bind_rows(
              m2_dz3 |>
                as_draws_df() |>
                select(b_yearS) |>
                mutate(model = 'M2'),
              
              m3_dz3 |>
                as_draws_df() |>
                select(b_yearS) |>
                mutate(model = 'M3'),
              
              m4_dz3 |>
                as_draws_df() |>
                select(b_yearS) |>
                mutate(model = 'M4') 
              ) |>
              mutate(b_nat = plogis(b_yearS)) |> # still hard to interpret given the scale of the NDVI metric. 
            
              ggplot(aes(x = b_yearS, color = model, fill = model)) +
              stat_halfeye(.width = c(.68, .95)) +
              geom_vline(xintercept = 0, linetype = 2) +
              scale_fill_d3(alpha = 0.5)
          
          # ---  Slope estimates across: m2:m4: yearS slope  
          #  m4_dz3_pop_slope <- m4_dz3 |>
            m2_dz3_pop_slope <- m2_dz3 |>
                                  as_draws_df() |>
                                  select(b_yearS) |>
                                  
                                  ggplot(aes(x = b_yearS)) +
                                  stat_halfeye(.width = c(.68, .95)) +
                                  geom_vline(xintercept = 0, linetype = 2) +
                                  #scale_y_continuous(NULL, breaks = NULL) +
                                  scale_fill_manual(values = cbbPalette[10]) +
                                  # scale_fill_d3(alpha = 0.5) +
                                  xlab(bquote(Beta[1]~(yearS))) +
                                  ylab('Density') +
                                  theme(axis.title = element_text(size = 12),
                                        axis.text.x = element_text(size = 10),
                                        axis.text.y = element_text(size = 10)
                                  ) 
            
          ggsave(paste0(path,'figs/m2_dz3_pop_slope.jpg'), m2_dz3_pop_slope, width = 3, height = 3, dpi = 300)
            
          ggsave(paste0(path,'figs/m4_dz3_pop_slope.jpg'), m4_dz3_pop_slope, width = 3, height = 3, dpi = 250)
          
          # ---  m4b: yearS x zone (can't get an interaction across all factor levels in m4 because the first level becomes the reference and & this removes that interaction level)
          m4b_dz3_pop_slope <- m4b_dz3 |>
                                  as_draws_df() |>
                                  select(starts_with("b_yearS:")) |>
                                  rename(
                                    B = `b_yearS:zoneb`,
                                    C = `b_yearS:zonec`,
                                    D = `b_yearS:zoned`,
                                    E = `b_yearS:zonee`
                                  ) |>
                                  pivot_longer(everything(),
                                               names_to = 'zone',
                                               values_to = 'beta') |>
                                  ggplot(aes(x = beta, color = zone, fill = zone)) +
                                  stat_halfeye(.width = c(.68, .95), alpha = 0.5) +
                                  geom_vline(xintercept = 0, linetype = 2) +
                                  # scale_fill_d3(alpha = 0.5) +
                                  # scale_color_d3(alpha = 0.5) +
                                  scale_fill_manual(values = zcols) +
                                  xlab(bquote(Beta[1]~(yearS))) +
                                  ylab('Density') +
            theme(legend.position = 'none',
                  axis.title = element_text(size = 12),
                  axis.text.x = element_text(size = 10),
                  axis.text.y = element_text(size = 10, face = 'bold')
            ) 
                                   
          
          ggsave(paste0(path,'figs/m4b_dz3_slopes_x_zone.jpg'), m4b_dz3_pop_slope, width = 3, height = 3.5, dpi = 300)
          
          ggsave(paste0(path,'figs/m4b_dz3_slopes_x_zone_sansLeg.jpg'), m4b_dz3_pop_slope, width = 3, height = 3.0, dpi = 250)
          
          
          # ------------------------
          # --- Random effects (M2, M3) [logit scale]
          # ------------------------ 
          # Using M3
          # --- m2, m3: Correlation between random slopes and intercepts (sigmas from covariance matrix)
          
          
          m2_dz3_slope_Intercept_cor_sigmas <- m2_dz3 |>
          #m3_dz3_slope_Intercept_cor_sigmas <- m3_dz3 |>
            
                                                  as_draws_df() |>
                                                  select(cor_site__Intercept__yearS) |>
                                                  
                                                  ggplot(aes(x = cor_site__Intercept__yearS)) +
                                                  stat_halfeye(.width = c(.68, .95)) +
                                                  geom_vline(xintercept = 0, linetype = 2) +
                                                  scale_fill_tron(alpha = 0.5) +
                                                  xlab(expression(paste('Intercept-Slope Sigma Correlations,',rho))) +
                                                  #xlab(bquote(Intercept-Slope~Correlation,~rho)) +
                                                  ylab('Density') +
                                                  theme(legend.position = 'right',
                                                        axis.text.x = element_text(size = 14),
                                                        axis.text.y = element_text(size = 14)
                                                  ) 
          
          ggsave(paste0(path,'figs/m2_dz3_slope_Intercept_cor_sigmas.jpg'), m2_dz3_slope_Intercept_cor_sigmas, width = 3, height = 3, dpi = 250)
          ggsave(paste0(path,'figs/m3_dz3_slope_Intercept_cor_sigmas.jpg'), m3_dz3_slope_Intercept_cor_sigmas, width = 3, height = 3, dpi = 250)
          
          
          
          # ------------------------
          # --- Random effects (M2, M3) [predictor scale]
          # ------------------------ 
          # Using M3
          # --- m2, m3: Correlation between random slopes and intercepts (sigmas from covariance matrix)
          
          
          m2_dz3 |>
            as_draws_df() |>
            select(cor_site__Intercept__yearS) |>
            mutate(rho_p)
            
            ggplot(aes(x = cor_site__Intercept__yearS)) +
            stat_halfeye(.width = c(.68, .95)) +
            geom_vline(xintercept = 0, linetype = 2) +
            scale_fill_tron(alpha = 0.5) +
            xlab(expression(paste('Intercept-Slope Sigma Correlations,',rho))) +
            #xlab(bquote(Intercept-Slope~Correlation,~rho)) +
            ylab('Density') +
            theme(legend.position = 'right',
                  axis.text.x = element_text(size = 14),
                  axis.text.y = element_text(size = 14)
            ) 
          
          ggsave(paste0(path,'figs/m2_dz3_slope_Intercept_cor_sigmas.jpg'), m2_dz3_slope_Intercept_cor_sigmas, width = 3, height = 3, dpi = 250)
          ggsave(paste0(path,'figs/m3_dz3_slope_Intercept_cor_sigmas.jpg'), m3_dz3_slope_Intercept_cor_sigmas, width = 3, height = 3, dpi = 250)
          
          
          # --- how does this pattern vary across zones?
          m3_dz3_slope_Intercept_cor +
            facet_grid(~zone)
          
          
          # --- points
          m2_dz3_slope_Intercept_cor_sigmas_points <- m2_dz3 |>
          #m3_dz3_slope_Intercept_cor_sigmas_points <- m3_dz3 |>
                                                        spread_draws(r_site[group,term]) |>
                                                        summarise_draws() |>
                                                        select(-c(variable, median, sd, mad, rhat, ess_bulk, ess_tail)) |>
                                                        pivot_wider(
                                                          names_from = c(term),
                                                          values_from = c(mean, q5, q95)) |>
                                                        rename(site = group) |>
                                                        mutate(site = str_replace(site, "[.]", " ")) |>
                                                        
                                                        ggplot(aes(x = mean_Intercept, y = mean_yearS, color = site)) +
                                                        geom_point(size = 3, position = position_dodge2(width = -.1)) +
                                                        geom_errorbar(aes(ymin = q5_yearS, ymax = q95_yearS), linewidth = 1) +
                                                        geom_errorbarh(aes(xmin = q5_Intercept, xmax = q95_Intercept), linewidth = 1) +
                                                        geom_smooth(method = 'lm', linetype = 'dashed') +
                                                        # [not enough colors: scale_color_d3(alpha = 0.75) +
                                                        #scale_color_manual(values = cbbPalette) +
                                                        scale_color_d3(palette = "category20", alpha = 0.75) +
                                                        xlab('Intercepts') +
                                                        ylab('Slopes') +
                                                        theme(legend.position = 'right',
                                                              axis.title = element_text(size = 12),
                                                              axis.text.x = element_text(size = 10),
                                                              axis.text.y = element_text(size = 10, face = 'bold')
                                                        )  
          
            ggsave(paste0(path,'figs/m2_dz3_slope_Intercept_cor_sigmas_points.jpg'), m2_dz3_slope_Intercept_cor_sigmas_points, width = 4.0, height = 3.0, dpi = 250)
          
            #ggsave(paste0(path,'figs/m3_dz3_slope_Intercept_cor_sigmas_points.jpg'), m3_dz3_slope_Intercept_cor_points, width = 4.0, height = 3.0, dpi = 250)
          
            xlab(expression(paste('Intercept-Slope~Estimate Correlations,',rho))) +
              
              
              
              
              
              
              
              # --- m2, m3: Correlation between random slopes and intercepts (Estimates (mean))
              
              
              m2_dz3_ree <- bind_rows(
              
                              ranef(m2_dz3)$site[,,'Intercept'] |>
                                as_tibble() |>
                                mutate(
                                  parameter = 'Intercept',
                                  site = rownames(ranef(m2_dz3)$site[,,'Intercept'])
                                ),
                              
                              ranef(m2_dz3)$site[,,'yearS'] |>
                                as_tibble() |>
                                mutate(
                                  parameter = 'yearS',
                                  site = rownames(ranef(m2_dz3)$site[,,'yearS'])
                                ))
              
                 cor(m2_dz3_ree[m2_dz3_ree$parameter == 'Intercept',]$Estimate,
                     m2_dz3_ree[m2_dz3_ree$parameter == 'yearS',]$Estimate)    
                 # -0.8843723
                 
                 
                 m2_dz3_slope_Intercept_cor_Estimates_points <- m2_dz3_ree |>
                                                                   select(-Est.Error) |>
                                                                    pivot_wider(
                                                                      names_from = c(parameter),
                                                                      values_from = c(Estimate, Q2.5, Q97.5)
                                                                    ) |>
                                                                   
                                                                   ggplot(aes(x = Estimate_Intercept, y = Estimate_yearS, color = site)) +
                                                                     geom_point(size = 2, position = position_dodge2(width = -.1)) +
                                                                     geom_errorbar(aes(ymin = Q2.5_yearS, ymax = Q97.5_yearS), linewidth = 1) +
                                                                     geom_errorbarh(aes(xmin = Q2.5_Intercept, xmax = Q97.5_Intercept), linewidth = 1) +
                                                                     geom_smooth(method = 'lm', linetype = 'dashed') +
                                                                     # [not enough colors: scale_color_d3(alpha = 0.75) +
                                                                     #scale_color_manual(values = cbbPalette) +
                                                                     scale_color_d3(palette = "category20", alpha = 0.75) +
                                                                     xlab('Site-level intercepts') +
                                                                     ylab('Site-level slopes') +
                                                                     theme(legend.position = 'right',
                                                                           axis.title = element_text(size = 12),
                                                                           axis.text.x = element_text(size = 10),
                                                                           axis.text.y = element_text(size = 10, face = 'bold')
                                                                     )  
                 
                 ggsave(paste0(path,'figs/m2_dz3_slope_Intercept_cor_Estimates_points_dpi300.tiff'), m2_dz3_slope_Intercept_cor_Estimates_points, width = 4.0, height = 3.0, dpi = 300)
                 
            
    # :::::::::::::::::::::
    # Posterior predictions
    # :::::::::::::::::::::
      
            
    nd2 <- crossing(
              site = unique(dz3$site),
              yearS = seq(0, 24))
    
    # --- year trends
    m2_dz3_post_pred <- fitted(m2_dz3, newdata = nd2) |>
                            bind_cols(nd2) |>
                            # mutate(site = factor(site,
                            #                      levels = c(
                            #                        'Rice', 'Miller', 'Pillar', 'Welch', 'Tennasillahe',
                            #                        'Browns Island', 'Crimms', 'Lord',
                            #                        'Cottonwood','Howard', 
                            #                        'Sand Island','Deer Island'
                            #                      ))) |>
                            ggplot(aes(x = yearS, y = Estimate)) +
                            # geom_hline(yintercept = 0:1, color = "white") +
                            # geom_vline(xintercept = 0:1, color = "white") +
                            geom_point(data = dz3, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.5) +
                            geom_ribbon(aes(ymin = Q2.5, ymax = Q97.5), fill = cbbPalette[10],
                                        linewidth = 0, alpha = 1/2) +
                            geom_line() +
                            # scale_fill_jco(alpha = 0.5) +
                            # scale_color_jco(alpha = 0.5) +
                            facet_wrap(~site) +
                            coord_cartesian(ylim = c(0, 0.5)) +
                            xlab("Year (standardized") +
                            ylab(bquote(bar(NDVI))) +
                              theme(legend.position = 'right',
                                    axis.text.x = element_text(size = 12),
                                    axis.text.y = element_text(size = 12)
                              ) 
    
    
    ggsave(paste0(path,'figs/m2_dz3_post_pred_300dpi.tiff'), m2_dz3_post_pred, width = 8, height = 8, dpi = 300)
    
    
    ###########################
    # Work in Progress (3-27-25)
    ###########################
    
      # --- year X zone trends
      # This is admittedly tricky on different fronts.
    
    sites_b <- dz3 |> filter(zone == 'b') |> pull(site) |> unique()
    sites_c <- dz3 |> filter(zone == 'c') |> pull(site) |> unique()
    sites_d <- dz3 |> filter(zone == 'd') |> pull(site) |> unique()
    sites_e <- dz3 |> filter(zone == 'e') |> pull(site) |> unique()
    
      nd3 <- crossing(
        # zone = unique(dz3$zone),
        site = unique(dz3$site),
        yearS = seq(0, 24),
        ) |>
        mutate(
          zone = case_when(
                      site %in%  sites_b ~'b',
                      site %in%  sites_c ~'c',
                      site %in%  sites_d ~'d',
                      site %in%  sites_e ~'e')
        )
    
      
      
      m4fit <- fitted(m4_dz3, newdata = nd3) |>
                    bind_cols(nd3)
      
      m4_dz3_post_pred <- m4fit |>
                            #filter(zone == 'b') |>
                            #group_by(zone) |>
                            ggplot(aes(x = yearS, y = Estimate, group = site, color = zone, fill = zone)) +
                            # geom_hline(yintercept = 0:1, color = "white") +
                            # geom_vline(xintercept = 0:1, color = "white") +
                            geom_point(data = dz3, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.25) +
                            geom_ribbon(aes(ymin = Q2.5, ymax = Q97.5), linewidth = 0, alpha = 0.5) + #fill = cbbPalette[9]
                                        
                            geom_line(linewidth = 0.5) +
                            # scale_fill_d3(alpha = 0.5) +
                            # scale_color_d3(alpha = 0.5) +
                            scale_fill_manual(values = zcols) +
                            scale_color_manual(values = zcols) +
                            facet_grid(~zone, space = 'free') +
                            coord_cartesian(ylim = c(0, 0.5)) +
                            xlab("Year (standardized)") +
                            #ylab(bquote(Primary production,P) )+
                            #ylab(expression(paste('Primary production, ', italic(P)))) +
                            ylab(bquote(bar(NDVI))) +
        theme(legend.position = 'top',
              axis.title = element_text(size = 12),
              axis.text.x = element_text(size = 10),
              axis.text.y = element_text(size = 10, face = 'bold')
        )  
      
      ggsave(paste0(path,'figs/m4_post_pred.jpg'),m4_dz3_post_pred, width = 8, height = 3, dpi = 500)
      
      ggsave(paste0(path,'figs/m4_post_pred_LegTop_300dpi.tiff'),m4_dz3_post_pred, width = 8, height = 3, dpi = 300)
      
      ###########################
      # Individual fits
      ###########################
      # site order:
      # zone B: 'Rice', 'Miller', 'Pillar', 'Welch', 'Tennasillahe',
      # zone C: 'Browns Island', 'Crimms', 'Lord',
      # zone D: 'Cottonwood','Howard', 
      # zone E: 'Sand Island','Deer Island'
                        
      m3_dz3_fit <- fitted(m3_dz3, newdata = nd3) |>
                    bind_cols(nd3) 
      
      zB_Rice <- m3_dz3_fit |> filter(site == 'Rice') |>
      
                  ggplot(aes(x = yearS, y = Estimate)) +
                  geom_point(data = dz3, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.5) +
                  geom_ribbon(aes(ymin = Q2.5, ymax = Q97.5), fill = cbbPalette[10],
                              linewidth = 0, alpha = 1/2) +
                  geom_line() +
                  # scale_fill_jco(alpha = 0.5) +
                  # scale_color_jco(alpha = 0.5) +
                  facet_wrap(~site) +
                  coord_cartesian(ylim = c(0, 0.5)) +
                  xlab("Year (standardized") +
                  ylab("Expected (mean) NDVI") +
                  theme(legend.position = 'right',
                        axis.text.x = element_text(size = 12),
                        axis.text.y = element_text(size = 12)
                  ) 
      
      
      
      
      
      
      
      ###########################
      # slopes x site (random effects)
      ###########################
      
      get_variables(m2_dz3)
      
      site_zone <- dz3 |> 
                    distinct_at(vars(site,zone)) |> 
                    arrange(zone) |>
                    rename(loc = site) |>
                    mutate(site = str_replace(loc," ", ".")) |>
                    select(-loc)  
                    # failed approach to sort sites: group_by(zone) |>  mutate(site_n = 1:n()) # |> mutate(site = str_replace(site,".", "_")) 
                   
      
      # x <- unique(site_zone$site)
      # str_detect(x," ")
      # str_replace(x, " ", ".")
      
      # --- using model 2
      m <- m2_dz3
      
      posterior::summarise_draws(m, "mean", "sd",  ~quantile(.x, probs = c(0.025, 0.975)))
      # A tibble: 32 × 5
      # variable                             mean       sd     `2.5%`  `97.5%`
      # <chr>                               <dbl>    <dbl>      <dbl>    <dbl>
      # 1 b_Intercept                      -1.24     0.184    -1.61      -0.866 
      # 2 b_yearS                           0.00782  0.00384   0.000577   0.0155
      # 3 sd_site__Intercept                0.621    0.150     0.406      0.981 
      # 4 sd_site__yearS                    0.0117   0.00354   0.00629    0.0199
      
      m |> spread_draws(b_yearS, r_site[group,term]) |>
                    filter(term == 'yearS') |>
                    ungroup() |>
                    # add the grand mean to the group-specific deviations
                    mutate(beta_j = b_yearS + r_site) |>
                    rename(site = group) |>
                    left_join(site_zone, by = 'site') |>
                    #arrange(zone, site) |>
                    select(b_yearS, site, r_site, beta_j, zone) |>
                    mutate(site = factor(site,
                                         levels = c(
                                           'Rice', 'Miller', 'Pillar', 'Welch', 'Tennasillahe',
                                           'Browns.Island', 'Crimms', 'Lord',
                                           'Cottonwood','Howard', 
                                           'Sand.Island','Deer.Island'
                                         ))) |>
                    #arrange(site)) |>
                    # failed attempts to order by 2 variables: see (https://stackoverflow.com/questions/43877663/order-multiple-variables-in-ggplot2)
                    # mutate(ordering = -as.numeric(zone) + site_n,
                    #         forcats::fct_reorder(ordering, site_n, .desc = T)) |>
                    # mutate(zosi = str_c(zone, site_n)) |> ggplot(aes(x = beta_j, y = reorder(zosi, beta_j), fill = zone)) +
        
                    # ggplot(aes(x = beta_j, y = fct_reorder(site, beta_j), fill = zone)) +
                    ggplot(aes(x = beta_j, y = forcats::fct_rev(site), fill = zone)) +
                      # --- vertical bars based on population slope
                      geom_vline(xintercept = fixef(m)[2, 1], color = "#000000", size = 1) +
                      geom_vline(xintercept = fixef(m)[2, 3:4], color = "#000000", linetype = 2) +
                      # geom_vline(xintercept = 0, color = "#000000", size = 1) +
                      # geom_vline(xintercept = c(-0.00354, 0.00354), color = "#000000", linetype = 2) +
                      
                      stat_halfeye(.width = .5, size = 2/3, alpha = 0.5) +
                      scale_fill_jco(alpha = 0.5) +
                      ylab("Site") +
                      xlab(bquote(Beta)) +
                      theme(plot.title = element_text(size = 10, face = 'bold'),
                            axis.text.x = element_text(size = 9),
                            axis.text.y = element_text(size = 9)
                      ) 
        
        # --- using model 3
        get_variables(m3_dz3)
                    m <- m3_dz3
                    m |> spread_draws(b_yearS, sd_site__yearS, r_site[group,term]) |>
                      filter(term == 'yearS') |>
                      ungroup() |>
                      # add the grand mean to the group-specific deviations
                      mutate(beta_j = b_yearS + r_site) |>
                      rename(site = group) |>
                      left_join(site_zone, by = 'site') |>
                      arrange(zone, site_n) |>
                      
                      mutate(ordering = -as.numeric(zone) + site_n)
                    ggplot(aes(x = beta_j, y = reorder(site, beta_j), fill = zone)) +
                      geom_vline(xintercept = fixef(m)[2, 1], color = "#000000", size = 1) +
                      geom_vline(xintercept = fixef(m)[2, 3:4], color = "#000000", linetype = 2) +
                      stat_halfeye(.width = .5, size = 2/3, alpha = 0.5) +
                      scale_fill_jco(alpha = 0.5) +
                      ylab("Site") +
                      xlab(bquote(Beta)) +
                      theme(plot.title = element_text(size = 10, face = 'bold'),
                            axis.text.x = element_text(size = 9),
                            axis.text.y = element_text(size = 9)
                      ) 
                    
                    
                    
                    
                    
      # organize sites by distance from the mouth for plot
      pd <- m |> spread_draws(b_yearS, r_site[group,term]) |>
        filter(term == 'yearS') |>
        # add the grand mean to the group-specific deviations
        mutate(beta_j = b_yearS + r_site) |>
        rename(site = group) |>
        mutate(site_code = case_when(
          
        ))
      
      
##################################################
# Earlier work
    
      
      # :::::::::::::::::::::
      # Posterior draws
      # :::::::::::::::::::::
      
      get_variables(me2)
      
      # --- slopes (using me1)
      me1 |>
        spread_draws(b_yearS, r_site[condition, term]) |>
        filter(term == 'yearS') |>
        ggplot(aes(x = b_yearS + r_site)) +
        stat_halfeye() +
        geom_vline(xintercept = 0, linetype = 'dashed', color = 'black') +
        #scale_fill_okabe_ito() +
        # viridis::scale_fill_viridis(discrete = TRUE, alpha = 0.5) +
        #scale_fill_manual(values = cbbPalette) +
        labs(x = "slopes", y = "Density", fill = "Site") +
        theme_bw() +
        facet_wrap(~condition)
      
      
      
      # --- zone effects (using me2)
      me2 |>
        spread_draws(r_site[condition, term]) |>
        filter(term == 'yearS') |>
        ggplot(aes(x = r_site, fill = zone)) +
        stat_halfeye() +
        geom_vline(xintercept = 0, linetype = 'dashed', color = 'black') +
        #scale_fill_okabe_ito() +
        viridis::scale_fill_viridis(discrete = TRUE, alpha = 0.5) +
        #scale_fill_manual(values = cbbPalette) +
        labs(x = "slopes", y = "Density", fill = "Site") +
        theme_bw()
      
      # :::::::::::::::::::::
      # Prior Predictive sims
      # :::::::::::::::::::::
      
      
      posterior_epred(me1, nd) |> head()
      
      me1 |> epred_draws(nd) |>
        ggplot(aes(x = .epred, fill = site)) +
        stat_halfeye() +
        #scale_fill_okabe_ito() +
        viridis::scale_fill_viridis(discrete = TRUE, alpha = 0.5) +
        #scale_fill_manual(values = cbbPalette) +
        labs(x = "Predicted mean NDVI", y = "Density", fill = "Site") +
        theme_bw()
      
      +
        facet_wrap(vars(draw_type)) +
        
        theme_clean() +
        theme(legend.position = "bottom")
      
      
    # NDVI values: https://ipad.fas.usda.gov/cropexplorer/Definitions/spotveg.htm
    set.seed(1973)
    
    tibble(lo = rnorm(n = 1e4, mean = -0.25, sd = 1)) %>% 
      mutate(b = plogis(lo)) %>% 
      pivot_longer(everything(), names_to = "metric") %>% 
      mutate(metric = ifelse(metric == "lo", "log odds", "beta") %>% 
               factor(levels = c("log odds", "beta"))) %>% 
      
      ggplot(aes(x = value)) +
      geom_histogram(boundary = 0, fill = "grey67") +
      stat_pointinterval(.width = c(.5, .99)) +
      scale_y_continuous(NULL, breaks = NULL) +
      labs(title = "Beta ANOVA",
           x = expression(italic(p)(beta[0]))) +
      facet_wrap(~ metric, scales = "free", labeller = label_both)
    
    # vague priors
    me1 <- brm(data = dz,
              family = gaussian,
              formula = y ~ 0 + Intercept + x + (x | group),
              iter = 2000, warmup = 1000, chains = 4, cores = 4,
              #control = list(adapt_delta = .99),
              seed = 12345,
              file = "fits/tests/fit_sim_data_m3")
# notation:
#   - https://bbolker.github.io/stat4c03/notes/mixed_details.html
#   - an example contrasting the notation of (a|b) vs (a|c/b)

#     https://stackoverflow.com/questions/56886117/specifying-random-slopes-for-only-one-nested-group-using-lmer-mixed-model


# - don't forget ICC

    
    
    
    
# ############################
# Prep-Work that needs to be organized
# ############################
    
# ========================
# Potential model structures
# ========================  
# [null] m0: y ~ 1 + (1 + 1|site) # ignores any differences in slope across years

# [varying intercepts by site] m2: y ~ year + (1|site) [basic attempt to account for w/in site similarities across years]

# [varying intercept & slopes by site] m3: y ~ year + (1 + year|site) 

# [varying slopes only by site] m4: y ~ year + (0 + year|site) # m3 seems more reasonable than m4


# The above models seems good enough for a 1st pass, without seeing more of the data than the pilot assessments done for
# Rice and Lord Islands. The obvious short-coming is that these ignore the potential influence of where the system sites are found along
# the gradient effect of moving up-river from the ocean. Such and effect could be captured phenonmenologically by including the 
# hydrogeomorphic zones that the sites are found in. Nested ? Might be better to include predictors to capture this. (work for later)



# Extract of the slope:
med <- coef(m)$group[,2]

plot(unique(d$beta), med)
cor(unique(d$beta), med)
# 0.9949381

# Fit a lmm model:
m2 <- lme4::lmer(y ~ x + (1 + x | group), data = d) # vary the intercept
# Nested: Sites within hydrogeomorphic region
# 
# ############################
# Appendix A. Simulated data
# ############################



# OBJECTIVES -----------------:

# Simulate two different conditions:
# S1) baseline ndvi vary across sites, as do the changes in ndvi over time w/out any apparent correlation between the two 
# S2) S1 but with the rate of change in ndvi over time being correlated with the baseline level present at the start
#                                     --- STOP ---
#                             (good enough for current paper)

  # ========================
  # Sean Anderson's ex.
  # ========================  

    # Common itercept, varying slopes
    # based on: https://github.com/seananderson/glmm-course/blob/master/06-partial-pooling-simulation.Rmd
    
    
    # Set the number of groups here:
    n_groups <- 25
    
    # A common intercept:
    alpha <- 0.2
    
    # Standard deviation on the group-level slopes:
    sd_beta <- 0.4
    
    # Mean of the group-level slopes:
    mu_beta <- 0.7
    
    # Residual standard deviation:
    sigma <- 2
    
    # Number of data points per group:
    N <- 23
    
    # Simulate:
    betas <- rnorm(n_groups, mu_beta, sd_beta)
    x <- seq(1, 23) # x <- rnorm(N)
    d <- data.frame(alpha = rep(alpha, each = N), beta = rep(betas, each = N), n = 1,
                    sigma = sigma, x = rep(x, n_groups))
    d <- mutate(d,
                mean = alpha + beta * x,
                y = rnorm(N * n_groups, mean, sigma))
    d$group <- rep(seq_len(n_groups), each = N)
    
    # ::::::::::::::::::::::
    # fit random slope
    # ::::::::::::::::::::::
    
      # Fit individual models and extract slopes:
      med2 <- plyr::daply(d, "group", function(x) {
        m2 <- lm(y ~ x, data = x)
        coef(m2)[[2]]
      })
      
      ## Plot the data:
      ggplot(d, aes(x, y)) +
          geom_point() + 
            geom_smooth(method = "lm", se=FALSE, lwd = 1) +
            facet_wrap(~group)
      
      
    # ::::::::::::::::::::::
    # fit random intercept + slope
    # :::::::::::::::::::::: 
      
      
      # Fit a lmm model:
      m <- lme4::lmer(y ~ x + (0 + x | group), data = d) # do not vary the intercept
      
      # Extract of the slope:
      med <- coef(m)$group[,2]
      
      plot(unique(d$beta), med)
      cor(unique(d$beta), med)
      # 0.9949381
    
      # Fit a lmm model:
      m2 <- lme4::lmer(y ~ x + (1 + x | group), data = d) # vary the intercept
      # boundary (singular) fit: see help('isSingular')
      
      
      med2 <- coef(m2)$group[,2]
      
      tibble(beta = rep(unique(d$beta),2), p_beta = c(med, med2), model = factor(sort(rep(seq(1,2),n_groups)))) |>
        ggplot(aes(beta, p_beta, col = model)) +
        geom_point() 

      cor(med, med2)
      # 1

    # ::::::::::::::::::::::
    # fit BRMs random slope
    # ::::::::::::::::::::::
      # Notes on model structure. Based on  section 3.5.1. 
      # (https://bookdown.org/content/4253/introducing-the-multilevel-model-for-change.html#examining-estimated-fixed-effects)
      # use of y ~ 0 + Intercept
      #   adopting ~ 1 or simply ommitting the '1' would be the default, but brms assumes that your 
      #   predictors are mean centered by default - these are not (nor would they be; time). The 
      #   'Intercept' parameter replaces the default and represents the population mean and brms will
      #   create default priors based on the data, rather than the assumption that the predictors are
      #   mean centered.
      
      # vague priors
      m3 <- brm(data = d,
                family = gaussian,
                formula = y ~ 0 + Intercept + x + (x | group),
                iter = 2000, warmup = 1000, chains = 4, cores = 4,
                #control = list(adapt_delta = .99),
                seed = 12345,
                file = "fits/tests/fit_sim_data_m3")
      # Warning messages:
      # 1: There were 7 divergent transitions after warmup. See
      # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
      # to find out why this is a problem and how to eliminate them. 
      # 2: Examine the pairs() plot to diagnose sampling problems
      # 
      # 3: Bulk Effective Samples Size (ESS) is too low, indicating posterior means and medians may be unreliable.
      # Running the chains for more iterations may help. See
      # https://mc-stan.org/misc/warnings.html#bulk-ess 
      
      m4 <- brm(data = d,
                family = gaussian,
                formula = y ~ 0 + Intercept + x + (1 + x | group),
                iter = 2000, warmup = 1000, chains = 4, cores = 4,
                #control = list(adapt_delta = .99),
                seed = 12345,
                file = "fits/tests/fit_sim_data_m4")
      
      # Warning messages:
      # 1: There were 7 divergent transitions after warmup. See
      # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
      # to find out why this is a problem and how to eliminate them. 
      # 2: Examine the pairs() plot to diagnose sampling problems
      # 
      # 3: Bulk Effective Samples Size (ESS) is too low, indicating posterior means and medians may be unreliable.
      # Running the chains for more iterations may help. See
      # https://mc-stan.org/misc/warnings.html#bulk-ess 
      
      
      # --------------------
      # --- diagnostics
      # --------------------
      
        # ESS values seem pretty good (i.e., > 1e3)
        print(m3)
        
        # --- rhat values (look o.k.; all < 1.01)
        m3_rhats <- rhat(m3)
        bayesplot::mcmc_rhat(m3_rhats)
        
        # --- ESS values
        # 'a useful heuristic is to worry about N_eff values < 0.1'
        # source: https://cran.r-project.org/web/packages/bayesplot/vignettes/visual-mcmc-diagnostics.html#rhat-potential-scale-reduction-statistic
        neff_m3 <- neff_ratio(m3)
        bayesplot::mcmc_neff(neff_m3, size = 2)
        
        # check:
        # m3 %>%
        #   spread_draws(r_group[group, term]) %>%
        #   head(10)
        
        m3_draws <- m3 %>%
                      spread_draws(r_group[group, term]) 
       
      
        m3_draws %>%
                mutate(group = factor(group)) %>%
                ggplot(aes(x = .value, y = group)) +
                #facet_wrap(~term) +
                stat_halfeye() +
                labs(title = "Random terms")
        
        
        
 
        
  # ========================
  # Simulating w/ lme4
  #   (Bart's example)
  # ======================== 
  
  # Repeat Bart's ex and compare parameter estimates w/ brms model
  # # [Bart's ex]: https://rpubs.com/adrbart/random_slope_simulation
  # Note - by ensuring that I set the seed just before creating the simdat dataset
  # and modeling the response (resp), I can reproduce the lmer parameter estimates
  # exactly.
        
  library(lme4)   
        
      
    # --- model formula
    form<-as.formula(c("~year+(year|site)"))
        
    # --- sources of variation (4)
    # 1. gamma0 - variation in intercepts across sites
    # 2. gamma1 - variation in slopes across sites
    # 3. zeta - covariance between intercepts and slopes
    # 4. eta - residual variation
    
    # --- Num. of sites
    Ns = 40 # (12: say, 2 sites for each of the 6 hydroecological regions)
    
    # --- Num. observations (years)
    Ny = 15 # 24: 2000-2023
    
    # --- fixed effect parameters
    beta <- c(7, 2) # c(0, 0.05)
    names(beta)<-c("(Intercept)","year")
    
    # --- random effect structure
    gamma0 <- 3 # 0.01
    gamma1 <- 5 # 0.05
    zeta    <- 3 # 0.1
    COVgamma0_1 <- 0.7 *(sqrt(gamma0*gamma1)) # 0.8
    
    # --- variance-covariance matrix 
    vcov<-matrix(c(gamma0,COVgamma0_1,COVgamma0_1,gamma1), 2, 2)
    
    
    # --- theta
    theta<-c((chol(vcov)/sqrt(zeta))[1,1],
             (chol(vcov)/sqrt(zeta))[1,2],
             (chol(vcov)/sqrt(zeta))[2,2])
    names(theta)<-c("site.(Intercept)","site.year.(Intercept)","site.year")
    
    
    # --- Simulate response
    set.seed(25)
    
    
    # simdat <- data.frame(site=factor(rep(1:Ns,each=Ny)),year=runif(Ns*Ny,0,1))
    # simdat <- expand_grid(site=factor(rep(1:Ns,each=Ny)),year=runif(Ns*Ny,0,1))
    #simdat <- expand_grid(site = letters[1:Ns], year = seq(1,Ny))
    
    
    response <- simulate(form,newdata=simdat,family=gaussian,
                          newparams=list(theta = theta, beta = beta, sigma = sqrt(zeta)))
    
    simdat$resp<-as.vector(response[,1])
    
    # :::::::::::::::::::::::::::
    # --- Fit lmer model
    # :::::::::::::::::::::::::::
      
      m_sim2 <- lme4::lmer(resp ~ year + (year|site), data = simdat)
      
      
      # --- comparison between simulation and model parameters
      summary(m_sim2)
      # 
      # Linear mixed model fit by REML ['lmerMod']
      # Formula: resp ~ year + (year | site)
      # Data: simdat
      # 
      # REML criterion at convergence: 2507.4
      # 
      # Scaled residuals: 
      #   Min       1Q   Median       3Q      Max 
      # -2.86745 -0.64037 -0.01198  0.67059  2.70785 
      # 
      # Random effects:
      #   Groups   Name        Variance Std.Dev. Corr
      # site     (Intercept) 3.432    1.853        
      # year        4.623    2.150    0.76
      # Residual             2.933    1.713        
      # Number of obs: 600, groups:  site, 40
      # 
      # Fixed effects:
      #   Estimate Std. Error t value
      # (Intercept)   6.7063     0.3261  20.564
      # year          1.8034     0.4216   4.277
      # 
      # Correlation of Fixed Effects:
      #   (Intr)
      # year 0.328 
      # 
      # --- fixed effects (betas)
      fixef(m_sim2)
      # (Intercept)        year 
      #6.706278    1.803378  
      
      # :::::::::::::::::::::::::::
      # --- Fit lmer model
      # :::::::::::::::::::::::::::
      
      m_sim2b <- brm(data = simdat,
                      family = gaussian,
                      resp ~ 1 + year + (year|site),
                      #prior = c(prior(normal(0, 10.5), class = b)),
                      iter = 2000, warmup = 1000, chains = 4, cores = 4,
                      seed = 25,
                      #control = list(adapt_delta = .99),
                      file = "fits/tests/m_sim2b")
    
      posterior_summary(m_sim2b) %>% 
        round(digits = 2)
      
      # Estimate Est.Error     Q2.5    Q97.5
      # b_Intercept                   6.72      0.33     6.08     7.39 # mean centered intercept back-transformed
      # b_year                        1.82      0.43     0.99     2.65
      # sd_site__Intercept            1.92      0.27     1.45     2.51
      # sd_site__year                 2.22      0.39     1.54     3.03
      # cor_site__Intercept__year     0.70      0.17     0.31     0.97
      # sigma                         1.72      0.05     1.62     1.83
      # Intercept                     7.64      0.44     6.80     8.51. # This is the mean centered intercept
      
    
      m_sim2c <- brm(data = simdat,
                     family = gaussian,
                     resp ~ 0 + Intercept + year + (year|site),
                     #prior = c(prior(normal(0, 10.5), class = b)),
                     iter = 2000, warmup = 1000, chains = 4, cores = 4,
                     seed = 25,
                     #control = list(adapt_delta = .99),
                     file = "fits/tests/m_sim2c")
      
      posterior_summary(m_sim2c) %>% 
        round(digits = 2)
      #                           Estimate Est.Error     Q2.5    Q97.5
      # b_Intercept                   6.71      0.34     6.05     7.35
      # b_year                        1.80      0.45     0.91     2.62
      # sd_site__Intercept            1.92      0.27     1.44     2.54
      # sd_site__year                 2.23      0.40     1.53     3.10
      # cor_site__Intercept__year     0.70      0.17     0.31     0.97
      # sigma                         1.72      0.05     1.62     1.82
      
  # ========================
  # Misc
  # ======================== 
   
      
        
        
        
      
      # S3) S1 or S2 + a spatial effect, whereby the rate of change in NDVI not only varies across sites but along the spatial
      #     gradient from the ocean inland.
        
      
      y = (a0 + a1) + (b + b) * x  
        
# ############################
# Appendix B. Test models
# ############################

  # ==========================
  # Demo: McElreath's Cherry Blossoms
  # ==========================

  detach(package:brms, unload = T)
  library(rethinking)
    
  
  data(cherry_blossoms)
  d <- cherry_blossoms
  rm(cherry_blossoms)
   
  d |> as_tibble()
  
  # A tibble: 1,215 × 5
    #     year   doy  temp temp_upper temp_lower
    #     <int> <int> <dbl>      <dbl>      <dbl>
    # 1   801    NA    NA         NA         NA
    # 2   802    NA    NA         NA         NA

  
  d %>% 
    gather() %>% 
    group_by(key) %>% 
    summarise(mean = mean(value, na.rm = T),
              sd   = sd(value, na.rm = T),
              ll   = quantile(value, prob = .055, na.rm = T),
              ul   = quantile(value, prob = .945, na.rm = T)) %>% 
    mutate_if(is.double, round, digits = 2)
  # A tibble: 5 × 5
  #   key           mean     sd     ll      ul
  #   <chr>        <dbl>  <dbl>  <dbl>   <dbl>
  # 1 doy         105.     6.41  94.4   115   
  # 2 temp          6.14   0.66   5.15    7.29
  # 3 temp_lower    5.1    0.85   3.79    6.37
  # 4 temp_upper    7.19   0.99   5.9     8.9 
  # 5 year       1408    351.   868.   1948.  
  
  detach(package:rethinking, unload = T)
  library(brms)
  
    # visual
    ggplot(ndvi_x_ys, aes(year, ndvi.m, col = site, group = site)) +
      geom_point() +
      geom_smooth(method = "lm", se=FALSE, lwd = 1) +
      theme_bw()
  
    ggplot(ndvi_x_ys, aes(year, Dndvi, col = site, group = site)) +
      geom_point() +
      geom_smooth(method = "lm", se=FALSE, lwd = 1) +
      theme_bw()
      
    
   
  
  # ========================
  # Model 1
  # ========================  
    
    # ::::::::::::::::::::::
    # data summaries
    # ::::::::::::::::::::::
    
      d1 <- ndvi_x_ys |> filter(site == 'Lord')
        
      d1
      # A tibble: 24 × 4
      # Groups:   site [1]
      #   site   year ndvi.m ndvi.sd
      #   <chr> <dbl>  <dbl>   <dbl>
      # 1 Lord   2000 0.0740  0.0883
      # 2 Lord   2001 0.156   0.0756
      # 3 Lord   2002 0.103   0.105 
      # 4 Lord   2003 0.0951  0.118 
      # 5 Lord   2004 0.0757  0.0939
      
      
      # --- summarize
        
      summary(d1)
          #         site                year          ndvi.m           ndvi.sd       
          # Length:24          Min.   :2000   Min.   :0.04429   Min.   :0.07558  
          # Class :character   1st Qu.:2006   1st Qu.:0.12168   1st Qu.:0.10240  
          # Mode  :character   Median :2012   Median :0.16188   Median :0.11621  
          # Mean   :2012   Mean   :0.16396   Mean   :0.11538  
          # 3rd Qu.:2017   3rd Qu.:0.20627   3rd Qu.:0.13161  
          # Max.   :2023   Max.   :0.28068   Max.   :0.16896  
      
        d1 |> 
          ungroup() |>
          select(-site) |>
          gather() |> 
          group_by(key) |> 
          summarise(mean = mean(value, na.rm = T),
                    sd   = sd(value, na.rm = T),
                    ll   = quantile(value, prob = .055, na.rm = T),
                    ul   = quantile(value, prob = .945, na.rm = T)) |>
          mutate_if(is.double, round, digits = 2)
        
        # A tibble: 3 × 5
        #   key        mean    sd      ll      ul
        #   <chr>     <dbl> <dbl>   <dbl>   <dbl>
        # 1 ndvi.m     0.16  0.06    0.07    0.26
        # 2 ndvi.sd    0.12  0.02    0.08    0.14
        # 3 year    2012.    7.07 2001.   2022.  
        
        range(d1$ndvi.m)
        
        
        ggplot(d1, aes(year, ndvi.m)) +
          geom_point(col = '#006d2c') +
          geom_smooth(method = "lm", se=FALSE, lwd = 1) 
      
        
      # ::::::::::::::::::::::
      # Model fits: m0
      # ::::::::::::::::::::::
        # (paused)
        # --- help w/ priors (brms automatically fits an RE)
        # get_prior(data = d1,
        #           family = gaussian,
        #           ndvi.m ~ 1 + (1|year))
        
      # ::::::::::::::::::::::
      # Model fits: m1
      # ::::::::::::::::::::::
      
        # --- help w/ priors (brms automatically fits an RE)
        get_prior(data = d1,
              family = gaussian,
              ndvi.m ~ 1 + s(year))
    
        #   prior                 class    coef group resp dpar nlpar   lb ub       source
        # (flat)                      b                                          default
        # (flat)                      b syear_1                             (vectorized)
        # student_t(3, 0.2, 2.5) Intercept                                          default
        # student_t(3, 0, 2.5)       sds                                0         default
        # student_t(3, 0, 2.5)       sds s(year)                        0    (vectorized)
        # student_t(3, 0, 2.5)     sigma                                0         default
        
    
        # Fits a thin plate spline
        m1 <- brm(data = d1,
                  family = gaussian,
                  ndvi.m ~ 1 + s(year),
                  prior = c(prior(normal(0.1, 0.5), class = Intercept),
                            prior(normal(0, 10.5), class = b),
                            prior(student_t(3, 0, 2.5), class = sds),
                            prior(exponential(1), class = sigma)),
                  iter = 2000, warmup = 1000, chains = 4, cores = 4,
                  seed = 4,
                  control = list(adapt_delta = .99),
                  file = "fits/tests/m1.0")
                  
          
        
        # Warning messages:
        # 1: There were 3 divergent transitions after warmup. See
        # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
        # to find out why this is a problem and how to eliminate them. 
        # 2: Examine the pairs() plot to diagnose sampling problems
        
      # ::::::::::::::::::::::
      # Model checks: m1
      # ::::::::::::::::::::::
      
        # ESS values seem pretty good (i.e., > 1e3)
        print(m1)
        
        # --- rhat values (look o.k.; all < 1.01)
        rhat(m1)
        # b_Intercept   bs_syear_1  sds_syear_1        sigma    Intercept s_syear_1[1] 
        # 1.001567     1.002120     1.000256     1.001084     1.001567     1.001149 
        # s_syear_1[2] s_syear_1[3] s_syear_1[4] s_syear_1[5] s_syear_1[6] s_syear_1[7] 
        # 1.000900     1.001630     1.000098     1.002137     1.001006     1.000774 
        # s_syear_1[8]       lprior         lp__ 
        # 1.000413     1.000642     1.000363 
        
        
        plot(m1) # follow-up on sds_year1 distribution. The rest don't look too bad
        
        
      # ::::::::::::::::::::::
      # Posterior predictive checks
      # ::::::::::::::::::::::  
        fitted(m1) |>  # fun fact: brms::fitted() alias for brms::posterior_epred() 
          data.frame() |> 
          bind_cols(select(d1, year, ndvi.m)) |> 
          
          ggplot(aes(x = year, y = ndvi.m, ymin = Q2.5, ymax = Q97.5)) +
          geom_hline(yintercept = fixef(m1)[1, 1], color = "black", linetype = 2) +
          geom_point(color = "#006d2c") +
          geom_ribbon(fill = "#006d2c", alpha = 1/2) +
          geom_line() +
          # needs fixing to include raw
          # geom_point(data = d1,
          #            aes(y = ndvi.m),
          #            color = "grey25") +
          labs(subtitle = "b4.7 using s(year)",
               y = "day in year") +
          theme_bw() +
          theme(panel.background = element_rect(fill = "#4f455c"), 
                panel.grid = element_blank())
        
        
        
        # ::::::::::::::::::::::
        # Model fits: m2
        # ::::::::::::::::::::::
        
        # --- ? what is brms fitting w/ m1?
        # not: ndvi.m ~ 1 + s(year) + (1|year)
        # no diff. /w m1: ndvi.m ~ s(year)
        get_prior(data = d1,
                  family = gaussian,
                  ndvi.m ~ s(year))
        

        # try to force brms not to include an RE
        # based on https://bookdown.org/content/4253/exploring-longitudinal-data-on-change.html#descriptive-analysis-of-individual-change-over-time
        # fit2.1
        m1.1 <- brm(data = d1,
                  family = gaussian,
                  ndvi.m ~ 1 + year,
                  prior = c(prior(normal(0, 10.5), class = b)),
                  iter = 2000, warmup = 1000, chains = 4, cores = 4,
                  seed = 4,
                  control = list(adapt_delta = .99),
                  file = "fits/tests/m1.1")
        
        # No warnings!!
        
 
        
        
# ############################
# Appendix C. Sean test data
# ############################
  library(readxl)           
  
        
  # ==========================
  # Data import: automated
  # ==========================   
        
  # str_split('Landsat7_Annual_Mean_Max_NDVI_Rice.csv')
  # rice_df <- read_excel('../data/LCR_BUDMs/tests/')
  # 
    files  <- list.files(path = '../data/LCR_BUDMs/tests',
                            recursive=T,
                            pattern="\\.csv$",
                            full.names=T)
  
    file_names <- str_sub(files,-8,-5)
        d <- files |>
          map_df(read_csv, .id = 'id') |>
          dplyr::select(id, year, meanNDVI) |>
          bind_rows() |>
          mutate(site = case_when(
                          id == 1 ~ 'Deer',
                          id == 2 ~ 'Lord',
                          id == 3 ~ 'Rice'
          ))
        
        
        ndvi_tests_3_10_25 <- d |>
                              ggplot(aes(year, meanNDVI, col = site)) +
                              geom_point() +
                              geom_smooth(method = "lm", se=FALSE, lwd = 1)
        
        ggsave('./figs/tests/ndvi_tests_3_10_25.jpg', ndvi_tests_3_10_25, width = 4.5, height=4, dpi = 200)
        
        # what's the slope for lord ?
        d_lord <- d |> filter(site == 'Lord')
        
        lm(meanNDVI ~ year, data = d_lord)
        # Call:
        #   lm(formula = meanNDVI ~ year, data = d_lord)
        # 
        # Coefficients:
        #   (Intercept)         year  
        # -1.0458912    0.0006636  
        
  # ==========================
  # Data import: manual
  # ==========================   
        
    deer_df <- read_csv(files[1])      
    lord_df <- read_csv(files[1])      
    rice_df <- read_csv(files[3])
       
           
# ############################
# Appendix D. Main models repeated w/out the single sites from zones a & f
# ############################
# To Delete. Moved to main section above   

    # # --- dropping zone (a)
    # dz2 <- dz |> filter(zone != 'a')
    # 
    # m3_dz2 <- brm(
    #   data = dz2,
    #   family = Beta,
    #   formula = meanNDVI ~ 0 + Intercept + yearS:zone + (yearS | site),
    #   # prior = prior(normal(0, 1), class = b) +
    #   #   prior(gamma(4, 0.1), class = phi),
    #   cores = 4, 
    #   seed = 1973,
    #   file = "fits/fit_m3_dz2"
    # )         
    # 
    # 
    # 
    # # --- dropping zone (a) & (b)
    # dz3 <- dz |> filter(!zone %in% c('a','f'))
    # 
    # m3_dz3 <- brm(
    #   data = dz3,
    #   family = Beta,
    #   formula = meanNDVI ~ 0 + Intercept + yearS:zone + (yearS | site),
    #   # prior = prior(normal(0, 1), class = b) +
    #   #   prior(gamma(4, 0.1), class = phi),
    #   cores = 4, 
    #   seed = 1973,
    #   file = "fits/fit_m3_dz3"
    # )  
    # 
    # 
    # 
    # 
    # # ==========================
    # # Summaries
    # # ==========================       
    # 
    # print(me1)
    # 
    # print(me3)
    # 
    # 
    # # :::::::::::::::::
    # # 	quick parameter plots 
    # # :::::::::::::::::  
    #  
    # # --- zone x yearS  
    # m3_dz2_param_plot <- m3_dz2 |> mcmc_plot(variable = "b_y",
    #                                    prob = 0.68,
    #                                    prob_outer = 0.95,
    #                                    regex = TRUE) +
    #   geom_vline(xintercept = 0, linetype = 'dashed') +
    #   #scale_y_discrete(labels = rev(treat_labels), limits = rev) +
    #   ggtitle("zone effects on slopes") +
    #   theme(axis.text.y = element_text(hjust = 0),
    #         plot.title = element_text(size = 11, face = "bold")) 
    # 
    # 
    # m3_dz3_param_plot <- m3_dz3 |> mcmc_plot(variable = "b_y",
    #                                          prob = 0.68,
    #                                          prob_outer = 0.95,
    #                                          regex = TRUE) +
    #   geom_vline(xintercept = 0, linetype = 'dashed') +
    #   #scale_y_discrete(labels = rev(treat_labels), limits = rev) +
    #   ggtitle("zone effects on slopes") +
    #   theme(axis.text.y = element_text(hjust = 0),
    #         plot.title = element_text(size = 11, face = "bold")) 
    # 
    # 
    # 
    # ggsave(paste0(path,'figs/me3_Parameters_YearS_x_Zone.jpg'),me3_param_plot, width = 4, height = 3, dpi = 150)
    
 
# ############################
# Appendix E. Prior predicitive simulations
# ############################

        # Solomon Kurz likes using a Normal for the beta priors in Beta models. Below I toy 
    # around with the normal and then together with a log normal.
    
  # =======================
  # Normal
  # =======================   
    
    # ::::::::::::::::::::::
    # Prior for mu & varying intercepts
    # ::::::::::::::::::::::
    
    
    set.seed(2025)
    
    tibble(lo = rnorm(n = 1e4, mean = -1, sd = 0.5)) |>
      mutate(b = plogis(lo)) |> 
      pivot_longer(everything(), names_to = "metric") |> 
      
      ggplot(aes(x = value)) +
      stat_halfeye(.width = c(.68, .95), p_limits = c(.0001, .9999),fill = cbbPalette[4]) +
      facet_grid(~metric, scale = 'free_x') +
      scale_y_continuous(NULL, breaks = NULL) 
    
    # ::::::::::::::::::::::
    # Prior for years
    # ::::::::::::::::::::::
    # based on section 4.4.1.3 from S.K's RM's RThinking, v2
    
    set.seed(2025)
    # how many lines would you like?
    n_lines <- 1e3
    
    sigma_year_priors <-    bind_rows(
          
          tibble(n = 1:n_lines,
                 a = rnorm(n_lines, mean = -1, sd = 1),
                 b = rnorm(n_lines, mean = 0, sd = 1)) |>
                expand_grid(time = seq(0,24)) |>
                mutate(sigma = 1,
                        lo_y = a + b * time,
                        y = plogis(lo_y)), 
          
          tibble(n = 1:n_lines,
                 a = rnorm(n_lines, mean = -1, sd = 1),
                 b = rnorm(n_lines, mean = 0, sd = 0.1)) |>
            expand_grid(time = seq(0,24)) |>
            mutate(sigma = 0.1,
                   lo_y = a + b * time,
                   y = plogis(lo_y)),
          
          tibble(n = 1:n_lines,
                 a = rnorm(n_lines, mean = -1, sd = 1),
                 b = rnorm(n_lines, mean = 0, sd = 0.01)) |>
            expand_grid(time = seq(0,24)) |>
            mutate(sigma = 0.01,
                   lo_y = a + b * time,
                   y = plogis(lo_y))
        ) 
    
    sigma_year_priors |>
          ggplot(aes(x = time, y = y, group = n)) +
                #geom_hline(yintercept = c(0, 272), linetype = 2:1, linewidth = 1/3) +
                geom_line(alpha = 1/10) +
                coord_cartesian(ylim = c(0,1)) +
                #ggtitle("b ~ dnorm(0, 10)") +
                theme_classic() +
                facet_grid(~sigma)
    
    sigma_year_priors |> filter(sigma == 0.01) |>
      ggplot(aes(x = b)) +
      stat_halfeye(.width = c(.5, .95)) 
    
    
    sigma_year_priors |> filter(sigma == 0.01) |>
                mutate(trend = case_when(
                                b > 0 ~ 'positive',
                                b == 0 ~ 'neutral',
                                b < 0 ~ 'negative')) |>
      
                  ggplot(aes(x = time, y = y, group = n, color = trend)) +
                  geom_line(alpha = 1/10) +
                  coord_cartesian(ylim = c(0,1)) +
                  #ggtitle("b ~ dnorm(0, 10)") +
                  theme_classic() 
                                
      
      plot(density(b_priors$b))
      
  # =======================
  # Lognormal - nope
  # =======================    
      
    # --- contrast above w/ using lognormal (log-normal doesn't look right)
    # set.seed(9)
    # 
    # bind_rows(
    #   tibble(lo = rnorm(n = 1e3, mean = -1, sd = 1)) %>% 
    #     mutate(b = plogis(lo)) %>% 
    #     pivot_longer(everything(), names_to = "metric") %>% 
    #     mutate(
    #           family = 'Normal',
    #           metric = ifelse(metric == "lo", "log odds", "beta") %>% 
    #           factor(levels = c("log odds", "beta"))),
    #   
    #   tibble(lo = rlnorm(n = 1e3, mean = -1, sd = 1)) %>% 
    #     mutate(b = plogis(lo)) %>% 
    #     pivot_longer(everything(), names_to = "metric") %>% 
    #     mutate(
    #       family = 'Lognormal',
    #       metric = ifelse(metric == "lo", "log odds", "beta") %>% 
    #         factor(levels = c("log odds", "beta"))) 
    # ) |>
    #   ggplot(aes(x = value)) +
    #   geom_histogram(boundary = 0, fill = "grey67") +
    #   stat_pointinterval(.width = c(.5, .99)) +
    #   scale_y_continuous(NULL, breaks = NULL) +
    #   labs(#title = "Beta ANOVA",
    #        x = expression(italic(p)(beta[0]))) +
    #   facet_grid(family ~ metric, scales = "free_x", labeller = label_both)
    # 
    
 
  # =======================
  # Beta <- Gamma
  # =======================   
      
      # :::::::::::::::::::
      # Beta
      # :::::::::::::::::::
      # what we're aiming for
      
        crossing(mu = c(.2, .3, .5),
                 phi = c(1, 5, 50, 75)) %>% 
          expand(nesting(mu, phi),
                 beta = seq(from = .001, to = .999, length.out = 300)) %>% 
          mutate(d   = dbeta(beta, shape1 = mu * phi, shape2 = phi - (mu * phi)),
                 mu  = str_c("mu==", mu),
                 phi = str_c("phi==", phi)) %>% 
          #mutate(phi = factor(phi, levels = str_c("phi==", c(0.1, 1, 10, 100)))) %>% 
          
          ggplot(aes(x = beta, y = d)) +
          geom_area() +
          scale_x_continuous(breaks = 0:2 / 2, labels = c("0", ".5", "1")) +
          scale_y_continuous("density", breaks = NULL) +
          ggtitle(expression("Beta given different combinations of "*mu*" and "*phi)) +
          #coord_cartesian(ylim = c(0, 14)) +
          facet_grid(mu ~ phi, labeller = label_parsed) +
          theme(panel.grid = element_blank()) 
    
      
      
      get_prior(m00_dz3)
      
      get_prior(m1_dz3)  
 
    # :::::::::::::::::::
    # Gamma
    # :::::::::::::::::::
    # a phi of 25 - 75 looks pretty good
    # Going w/ 12, 0.2
    # useful: https://solomonkurz.netlify.app/blog/2023-05-14-causal-inference-with-gamma-regression-or-the-problem-is-with-the-link-function-not-the-likelihood/
      
      get_prior(m2_dz3)
      
      # ...
      # gamma(0.01, 0.01)   phi                                  0         default
      # ...
      
      prior(gamma(4, 0.1))) %>%  # Solomon's approach
        parse_dist() %>% 
       
  
      crossing(mu = c(0.01, 4, 8, 12),
               alpha = c(0.01, 0.1, 0.2, 0.3, 0.5)) %>% 
      expand(nesting(mu, alpha),
             phi = seq(from = 1, to = 100, length.out = 300)) %>% 
      mutate(d   = dgamma(phi, mu, alpha),
             mu  = str_c("mu==", mu),
             alpha = str_c("alpha==", alpha)) %>%  
  
  
        ggplot(aes(x = phi, y = d)) +
        geom_area() +
        #scale_x_continuous(breaks = 0:2 / 2, labels = c("0", ".5", "1")) +
        scale_y_continuous("density", breaks = NULL) +
        #ggtitle(expression("Beta given different combinations of "*mu*" and "*phi)) +
        #coord_cartesian(ylim = c(0, 14)) +
        facet_grid(mu ~ alpha, labeller = label_parsed) +
        theme(panel.grid = element_blank()) 


        ggplot(aes(xdist = .dist_obj, y = prior)) + 
        stat_halfeye(.width = c(.5, .99), p_limits = c(.0001, .9999)) +
        scale_x_continuous(expression(italic(p)(phi)), breaks = 0:4 * 25) +
        scale_y_discrete(NULL, expand = expansion(add = 0.1)) +
        labs(title = "Beta ANOVA") +
        coord_cartesian(xlim = c(0, 110))

    crossing(mu = c(.2, .3, .5),
             phi = c(1, 5, 50, 75)) %>% 
      expand(nesting(mu, phi),
             beta = seq(from = .001, to = .999, length.out = 300)) %>% 
      mutate(d   = dbeta(beta, shape1 = mu * phi, shape2 = phi - (mu * phi)),
             mu  = str_c("mu==", mu),
             phi = str_c("phi==", phi)) %>% 
      
      
      # :::::::::::::::::::
      # LKJcorr()
      # :::::::::::::::::::
      # priors for multivariate normal used for the random effect covariance
      
# ############################
# Appendix F. Main models (w/ regulating priors)
# ############################ 
    
    
    
  # =======================
  # Fits: w/ regularizing. priors
  # ======================= 
  # (final) Chain length
  CL = 1e4
      
      m0_dz3_rp <- brm(
                    data = dz3,
                    family = Beta,
                    # [m0_dz3_rp]: formula = meanNDVI ~ 0 + Intercept,
                    formula = meanNDVI ~ 0 + Intercept,
                    autocor = NULL,
                    prior = c(prior(normal(-1, 0.5), class = b),
                              prior(gamma(4, 0.1), class = phi)),
                    cores = 4,
                    iter = CL,
                    warmup = CL/2,
                    seed = 1973,
                    file = "fits/dz3/m0_dz3_rp")
      
      # No Warnings
    
      m00_dz3_rp <- brm(
                      data = dz3,
                      family = Beta,
                      formula = meanNDVI ~ 0 + Intercept  + (1 | site),
                      autocor = NULL,
                      prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                                #prior(normal(-1, 0.5), class = sd, coef = Intercept, group = site), 
                                prior(gamma(4, 0.1), class = phi),
                                prior(exponential(1), class = sd)),
                      cores = 4,
                      iter = CL,
                      warmup = CL/2,
                      seed = 1973,
                      file = "fits/dz3/m00_dz3_rp")
      
      
      # No Warnings
      
    m1_dz3_rp <- brm(
      data = dz3,
      family = Beta,
      formula = meanNDVI ~ 0 + Intercept + yearS + (1 | site),
      autocor = NULL,
      prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                prior(normal(0, 0.01), class = b, coef = yearS),
                prior(gamma(4, 0.1), class = phi),
                prior(exponential(1), class = sd)),
      cores = 4,
      iter = CL,
      warmup = CL/2,
      seed = 1973,
      file = "fits/dz3/m1_dz3_rp"
    )
    # No Warnings
    get_prior(m1_dz3_rp)
    
    
    # adventures in co-variance !: https://bookdown.org/content/4857/adventures-in-covariance.html#varying-slopes-by-construction
    # https://stats.stackexchange.com/questions/614812/can-random-slopes-also-be-included-as-fixed-effects
    
    CL = 1e4
    m2_dz3_rp <- brm(
      data = dz3,
      family = Beta,
      formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site),
      autocor = NULL,
      prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                prior(normal(0, 0.01), class = b, coef = yearS),
                prior(gamma(4, 0.1), class = phi),
                prior(exponential(1), class = sd),
                prior(lkj(2), class = cor)),
      cores = 4,
      iter = CL,
      warmup = CL/2,
      seed = 1973,
      file = "fits/dz3/m2_dz3_rp")
    
    # No Warnings
    
    
    CL = 1e4
    m3_dz3_rp <- brm(
      data = dz3,
      family = Beta,
      formula = meanNDVI ~ 0 + Intercept + zone + yearS + (yearS | site),
      autocor = NULL,
      prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                prior(normal(0, 0.01), class = b, coef = yearS),
                prior(gamma(4, 0.1), class = phi),
                prior(exponential(1), class = sd),
                prior(lkj(2), class = cor)),
      cores = 4,
      iter = CL,
      warmup = CL/2,
      seed = 1973,
      file = "fits/dz3/m3_dz3_rp")
    
    # No Warnings
    
      CL = 1e4
      m4_dz3_rp <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site),
        autocor = NULL,
        prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/dz3/m4_dz3_rp")
      
      # No Warnings
      
      get_variables(m4_dz3_rp)
      
      
      CL = 1e4
      m4b_dz3_rp <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + yearS:zone + (yearS | site),
        autocor = NULL,
        prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), # I can't seem to have two class = sd ... why?
                  prior(normal(0, 0.01), class = b),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/dz3/m4b_dz3_rp")
      
      
  # =======================
  # Diagnostics
  # =======================
      
    # :::::::::::::::::
    # Convergence
    # :::::::::::::::::
      
      fit <- m4b_dz3_rp # m00_dz3_rp, m1_dz3_rp, m2_dz3_rp, m3_dz3_rp, m4_dz3_rp, m4b_dz3_rp
      
      # Visualize chains
      plot(fit)
      
      # Visualize chains for site intercepts
      # post_ranef <- posterior_samples(fit, add_chain = T) |>
      #   select(-lp__, -iter, -contains("b_"), -contains("sd_"), -contains("Intercept_"))
      # 
      # mcmc_trace(post_ranef)
      
      # --- Rhat values
      rhat_vals <- brms::rhat(fit)
      bayesplot::mcmc_rhat_data(rhat_vals)
      
      bayesplot::mcmc_rhat(rhat_vals)
      
      # --- Effective sample ratio (effective sample size/chain length)   
      neff_vals <- neff_ratio(fit)
      bayesplot::mcmc_neff_data(neff_vals)
      
      # a useful heursitic is to worry about any Neff/N ratios < 0.1
      # https://cran.r-project.org/web/packages/bayesplot/vignettes/visual-mcmc-diagnostics.html#effective-sample-size
      bayesplot::mcmc_neff(neff_vals)  + theme_bw() 
      
      
      # --- autocorrelation
      # get_variables(fit)
      # https://discourse.mc-stan.org/t/hierarchical-model-with-temporal-autocorrelation/17024/9
      
      mcmc_acf(fit, pars = 'b_yearS', type = "acf")
      
      
      # --- pairs plot
      mcmc_plot(fit, type = "pairs")
      # :::::::::::::::::
      # Fits
      # :::::::::::::::::
      
      pp_check(fit) 
      
      pp_check(fit, type = "stat_2d") # not intuitive what I'm looking for here. The dot to be near the center?
      preds <- df1_w_sO.s %>%
        add_predicted_draws(fit)
      
      ggplot(preds) + 
        stat_pointinterval(aes(x = .row, y = .prediction)) +
        geom_point(aes(x = .row, y = Nfix), color = cbbPalette[7]) +
        facet_grid(fixation_location ~ rsf, scales = 'free_x')  
      
      
      
      # =======================
      # --- Model Comparison
      # =======================
        # See the following discussion on elpd_diff: https://discourse.mc-stan.org/t/loo-comparison-in-reference-to-standard-error/4009  
        
        m00_dz3_rp  <- add_criterion(m00_dz3_rp, c("loo", "waic"))
        # 4 (1.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
       
        m1_dz3_rp   <- add_criterion(m1_dz3_rp, c("loo", "waic"))
        # 4 (1.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m2_dz3_rp   <- add_criterion(m2_dz3_rp, c("loo", "waic"))
        # 1: Found 3 observations with a pareto_k > 0.7 in model 'm2_dz3_rp'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m3_dz3_rp   <- add_criterion(m3_dz3_rp, c("loo", "waic"))
        # 1: Found 2 observations with a pareto_k > 0.7 in model 'm3_dz3_rp'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m4_dz3_rp   <- add_criterion(m4_dz3_rp, c("loo", "waic"))
        # 1: Found 2 observations with a pareto_k > 0.7 in model 'm4_dz3_rp'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m4b_dz3_rp   <- add_criterion(m4b_dz3_rp, c("loo", "waic"))
        # 1: Found 3 observations with a pareto_k > 0.7 in model 'm4b_dz3_rp'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
      
        # All 5 models (M4 & M4b)
        w_loo_rp <- loo_compare( m00_dz3_rp, m1_dz3_rp, m2_dz3_rp, m3_dz3_rp, m4_dz3_rp, m4b_dz3_rp, criterion = "loo") 
        
        # Excluding M4b for publication:
        w_loo_rp_pub <- loo_compare( m00_dz3_rp, m1_dz3_rp, m2_dz3_rp, m3_dz3_rp, m4_dz3_rp, criterion = "loo") 
        
        
        "In brms, elpd_loo represents the expected log pointwise predictive density, a measure of out-of-sample predictive accuracy, while looic (LOO information criterion) is simply -2 times elpd_loo, providing an information criterion for model comparison"
        
        # To see contrasts between M3, M4, (&M4b), & M2 more clearly
        w_loo_rp[1:4, 1:2] %>% 
          
        # To ensure that there's no difference between M4 & M4b
        w_loo_rp[, 1:2] %>% 
          
        # For publication
        rownames(w_loo_rp_pub) <- c('M3', 'M4', 'M2', 'M1', 'M0')
        m_dz3_elpd_diff_rp <- w_loo_rp_pub[, 1:2] %>% 
                                data.frame() %>% 
                                rownames_to_column("model") %>% 
                                mutate(model = fct_reorder(model, elpd_diff, .desc = T)) %>% 
                                
                                ggplot(aes(x = elpd_diff, y = model, 
                                           xmin = elpd_diff - se_diff, 
                                           xmax = elpd_diff + se_diff)) +
                                geom_pointrange(shape = 19) +
                                ylab('Models') +
                                xlab(bquote(Delta~ELPD)) +
                                # labs(title = '',
                                #      x = , y = 'Models') +
                                theme(axis.title = element_text(size = 12),
                                      axis.text.x = element_text(size = 10),
                                      axis.text.y = element_text(size = 10, face = 'bold')
                                ) 
        
        
        ggsave(paste0(path,'figs/dz3_Models_Comps_DeltaELPD_sansTitle_rp.jpg'), m_dz3_elpd_diff_rp, width = 3, height = 3, dpi = 300)
        
        
      # =======================
      # --- Pareto K - Warnings
      # =======================
        
      bad_pts_m2_rp <- loo::loo(m2_dz3_rp) |> 
                        loo::pareto_k_ids(threshold = 0.7)
        
      bad_pts_m3_rp <- loo::loo(m3_dz3_rp) |> 
          loo::pareto_k_ids(threshold = 0.7)
        
      bad_pts_m4_rp <- loo::loo(m4_dz3_rp) |> 
        loo::pareto_k_ids(threshold = 0.7)
      
      
      dz3[c(197, 271, 296),]
      
      
      
    # =======================
    # Fits: w/ reg. priors (all dz3)
    # =======================
    
      # :::::::::::::::::::::
      # M00 vs M00_rp
      # :::::::::::::::::::::
    
        # Impact on population intercept
          bind_rows(
            
            as_draws_df(m00_dz3) |>
              mutate(model = 'M00'),
              
            as_draws_df(m00_dz3_rp1) |>
              mutate(model = 'M00_rp') 
            
          ) |>
        
          ggplot(aes(x = b_Intercept, fill = model)) +
            geom_density(alpha = 0.5) +
            scale_fill_manual(values = zcols[c(1,4)])
        
      # --- site-level intercept impacts
    
        bind_rows(
          
          m00_dz3 |> 
            spread_draws(b_Intercept, r_site[site,]) |>
            mutate(model = 'M00'),
          
          m00_dz3_rp1 |> 
            spread_draws(b_Intercept, r_site[site,]) |>
            mutate(model = 'M00_rp'),
         
        ) |>
          # add the grand mean to the group-specific deviations
        mutate(mu = b_Intercept + r_site) |>
        ggplot(aes(x = mu, y = reorder(site, mu), fill = model)) +
        geom_vline(xintercept = fixef(m00_dz3)[1, 1], color = "#000000", size = 1) +
        geom_vline(xintercept = fixef(m00_dz3)[1, 3:4], color = "#000000", linetype = 2) +
        stat_halfeye(.width = .5, size = 2/3, alpha = 0.25) +
        scale_fill_manual(values = zcols) +
        ylab("Site") +
        xlab(bquote(mu)) +
        theme(plot.title = element_text(size = 10, face = 'bold'),
              axis.text.x = element_text(size = 9),
              axis.text.y = element_text(size = 9)
        ) 
        
      # :::::::::::::::::::::
      # M2 vs M2_rp
      # :::::::::::::::::::::
        
      
        # --- mean slope & intercept
        
          bind_rows(
            
            as_draws_df(m2_dz3_rp) |>
              mutate(model = 'M2'),
            
            as_draws_df(m00_dz3_rp1) |>
              mutate(model = 'M2_rp') 
            
          ) |>
          select(model, b_Intercept, b_yearS) |>
          pivot_longer(-model, 
                       names_to = "metric") |>
          
          ggplot(aes(x = value, fill = model)) +
          geom_density(alpha = 0.5) +
          scale_fill_manual(values = zcols[c(1,4)]) +
          facet_grid(~metric, scales = 'free')
          
          
          
          
          
# ############################
# Appendix G. McElreath ex 14.1.3
# ############################ 
# https://bookdown.org/content/4857/adventures-in-covariance.html
          
    # ==========================
    # --- cafe visiting robots
    # ==========================
          
      # ::::::::::::::::::::::::
      # Simulate data
      # ::::::::::::::::::::::::  
          
        # ---------------------
        # correlations
        # ---------------------  
          
          a       <-  3.5  # average morning wait time
          b       <- -1    # average difference afternoon wait time
          sigma_a <-  1    # std dev in intercepts
          sigma_b <-  0.5  # std dev in slopes
          rho     <- -.7   # correlation between intercepts and slopes
                
          # the next three lines of code simply combine the terms, above
          mu     <- c(a, b)
                
          cov_ab <- sigma_a * sigma_b * rho
          sigma  <- matrix(c(sigma_a^2, cov_ab, 
                                   cov_ab, sigma_b^2), ncol = 2)
                
                    
          set.seed(22)
                
          N_visits <- 10
          afternoon <- rep(0:1, N_visits*N_cafes/2)
          
          sigmas <- c(sigma_a, sigma_b)          # standard deviations
          rho    <- matrix(c(1, rho,             # correlation matrix
                             rho, 1), nrow = 2)
          
          # now matrix multiply to get covariance matrix
          sigma <- diag(sigmas) %*% rho %*% diag(sigmas)
          
          # how many cafes would you like?
          N_cafes <- 20
          
          set.seed(5)  # used to replicate example
          
          vary_effects <- 
            MASS::mvrnorm(N_cafes, mu, sigma) %>% 
            data.frame() %>% 
            set_names("a_cafe", "b_cafe")            
       
        # ---------------------
        # data
        # ---------------------    
        
        N_visits <- 10
        sigma    <-  0.5  # std dev within cafes
        
        set.seed(22)  # used to replicate example
        
        d <-
          vary_effects %>% 
          mutate(cafe = 1:N_cafes) %>% 
          expand_grid(visit = 1:N_visits) %>% 
          mutate(afternoon = rep(0:1, times = n() / 2)) %>% 
          mutate(mu = a_cafe + b_cafe * afternoon) %>% 
          mutate(wait = rnorm(n = n(), mean = mu, sd = sigma)) %>% 
          select(cafe, everything()) 
        
        
      # ::::::::::::::::::::::::
      # model
      # ::::::::::::::::::::::::          
      
        b14.1 <- 
          brm(data = d, 
              family = gaussian,
              wait ~ 1 + afternoon + (1 + afternoon | cafe),
              prior = c(prior(normal(5, 2), class = Intercept),
                        prior(normal(-1, 0.5), class = b),
                        prior(exponential(1), class = sd),
                        prior(exponential(1), class = sigma),
                        prior(lkj(2), class = cor)),
              iter = 2000, warmup = 1000, chains = 4, cores = 4,
              seed = 867530,
              file = "fits/demos/b14.01")
        
        get_prior(b14.1)
        
        m2_dz3_rp <- brm(
          data = dz3,
          family = Beta,
          formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site),
          autocor = NULL,
          prior = c(prior(normal(-1, 0.5), class = b), 
                    prior(normal(0, 0.01), class = b, coef = yearS),
                    prior(gamma(4, 0.1), class = phi),
                    prior(exponential(1), class = sd),
                    prior(lkj(2), class = cor)),
          cores = 4,
          iter = CL,
          warmup = CL/2,
          seed = 1973,
          file = "fits/dz3/m2_dz3_rp")
        
        get_prior(m2_dz3_rp)