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
library(readxl)


# ###############################
# path/workspace
# ###############################


path = paste0(getwd(),'/')

WorkSpace = 'BUDM_Isl_NDVI_Models_3_21_25.RData' 


# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  


# ############################
# Appendices
# ############################
# Appendix A. Simulated data
# Appendix B. Test models
# Appendix C. Sean test data


# ############################
# Data
# ############################
# Appendix C. for test trials

  # ========================
  # Import ndvi data
  # ========================  


  # As of 3-21-25, Sean still has to process East Sand Island & Port of Ilwaco. I have some confusion as to what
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
          mutate(yearS = max(year) - year) |>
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
    
    # --- go back up and filter for NAs in NDVI values
    18/nrow(dz)
    # 0.04945055
    
    stringr::str_sort(unique(dz$zone))
    # "a" "b" "c" "d" "e" "f"

    dz |> filter(is.na(zone))
    
    # =======================
    # Visualize
    # =======================
   
    dz |>
      ggplot(aes(year, meanNDVI, col = site)) +
      geom_point() +
      geom_smooth(method = "lm", se=FALSE, lwd = 1) +
      geom_smooth(data = dz, aes(x=year, y=meanNDVI), method = "lm", color = 'black', linetype = 'dashed', se=FALSE)
    
    dz |>
      ggplot(aes(year, meanNDVI, col = zone)) +
      geom_point() +
      geom_smooth(method = "lm", se=FALSE, lwd = 1) +
      geom_smooth(data = dz, aes(x=year, y=meanNDVI), method = "lm", color = 'black', lwd = 2, linetype = 'dashed', se=FALSE)
    
    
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
    
  # =======================
  # Exploratory fits
  # =======================   
    
    # :::::::::::::::::::::
    # Using default priors
    # :::::::::::::::::::::
    me0 <- brm(
      data = dz,
      family = Beta,
      formula = meanNDVI ~ 0 + Intercept + yearS,
      # prior = prior(normal(0, 1), class = b) +
      #   prior(gamma(4, 0.1), class = phi),
      cores = 4, 
      seed = 1973,
      file = "fits/fit_me0"
    )
    # No warnings
    
    me1 <- brm(
              data = dz,
              family = Beta,
              formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | zone),
              # prior = prior(normal(0, 1), class = b) +
              #   prior(gamma(4, 0.1), class = phi),
              cores = 4, 
              seed = 1973,
              file = "fits/fit_me1"
            )
    # Warning messages:
    # Warning messages:
    # 1: There were 13 divergent transitions after warmup. See
    # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
    # to find out why this is a problem and how to eliminate them. 
    # 2: Examine the pairs() plot to diagnose sampling problems
    
    me2 <- brm(
      data = dz,
      family = Beta,
      formula = meanNDVI ~ 0 + Intercept + yearS + zone + (yearS | site),
      # prior = prior(normal(0, 1), class = b) +
      #   prior(gamma(4, 0.1), class = phi),
      cores = 4, 
      seed = 1973,
      file = "fits/fit_me2"
    )
    # No warnings
    
    me3 <- brm(
      data = dz,
      family = Beta,
      formula = meanNDVI ~ 0 + Intercept + yearS:zone + (yearS | site),
      # prior = prior(normal(0, 1), class = b) +
      #   prior(gamma(4, 0.1), class = phi),
      cores = 4, 
      seed = 1973,
      file = "fits/fit_me3"
    )
    # No warnings
    
      
      # --------------------
      # --- diagnostics
      # --------------------
      plot(me1)
    
      # ESS values seem pretty good (i.e., > 1e3)
      print(me1)
      
      # --- ESS values
      # Looks good. 'a useful heuristic is to worry about N_eff values < 0.1'
      # source: https://cran.r-project.org/web/packages/bayesplot/vignettes/visual-mcmc-diagnostics.html#rhat-potential-scale-reduction-statistic
      neff_me1 <- neff_ratio(me1)
      bayesplot::mcmc_neff(neff_me1, size = 2)
      
      # --- rhat values (look o.k.; all < 1.01)
      me1_rhats <- rhat(me1)
      bayesplot::mcmc_rhat(me1_rhats)
      
      # --- ppc (y a bit funky here, but not outlandish [compare to Solomon's Beta reg. ex.])
      pp_check(me1)
      
      pp_check(me1, type = "dens_overlay_grouped", group = "zone", ndraws = 100) +
        ggtitle("Beta") +
        scale_x_continuous(breaks = 0:2 / 2) +
        coord_cartesian(xlim = 0:1,
                        ylim = c(0, 20))
      
      # seems to have a hard time with zone b
      dz |> filter(zone == 'b') |> pull(site) |> unique()
      # "Miller"       "Pillar"       "Rice"         "Tennasillahe" "Welch"  
      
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
      
      
    
    
    
    
    
    
    
    # :::::::::::::::::::::
    # Prior Predictive sims
    # :::::::::::::::::::::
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
       
           
            
              
        