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
# WorkSpace = 'BUDM_Isl_NDVI_Models_4_11_25.RData' 
WorkSpace = 'BUDM_Isl_NDVI_Models_4_22_25.RData' 

# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  


# ############################
# Appendices
# ############################

# Appendix A. Data import & edits
# Appendix B. Initial models (w/ default priors)
# Appendix C. Prior predictive simulations
# Appendix D. Initial models (w/ restrictive priors; dvr)
# Appendix E.  M3 w/ zone index
# Appendix F. AR-1..3 evaluation 

# Appendix Z. Intercept comparison [TO DROP]

# ############################
# Vegetation Data (dv [ndvi])
# ############################

  # =======================
  # Initial data
  # ======================= 
    
  # =======================
  # Data 2: post model checks
  # ======================= 

    dz4 <- dz3[]

# ############################
# Final Models (initially dz4_rp models)
# ############################
    
  # =======================
  # Fits: w/ regularizing. priors
  # ======================= 
  
    # (final) Chain length
    CL = 1e4
    
    m0_dz4_rp <- brm(
      data = dz4,
      family = Beta,
      # [m0_dz4_rp]: formula = meanNDVI ~ 0 + Intercept,
      formula = meanNDVI ~ 0 + Intercept,
      autocor = NULL,
      prior = c(prior(normal(-1, 0.5), class = b),
                prior(gamma(4, 0.1), class = phi)),
      cores = 4,
      iter = CL,
      warmup = CL/2,
      seed = 1973,
      file = "fits/dz4/m0_dz4_rp")
    
    # No Warnings
    
    m00_dz4_rp <- brm(
      data = dz4,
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
      file = "fits/dz4/m00_dz4_rp")
    
    
    # No Warnings
    
    m1_dz4_rp <- brm(
      data = dz4,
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
      file = "fits/dz4/m1_dz4_rp"
    )
    # No Warnings
    get_prior(m1_dz4_rp)
    
    
    # adventures in co-variance !: https://bookdown.org/content/4857/adventures-in-covariance.html#varying-slopes-by-construction
    # https://stats.stackexchange.com/questions/614812/can-random-slopes-also-be-included-as-fixed-effects
    
    CL = 1e4
    m2_dz4_rp <- brm(
      data = dz4,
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
      file = "fits/dz4/m2_dz4_rp")
    
    # No Warnings
    
    
    CL = 1e4
    m3_dz4_rp <- brm(
      data = dz4,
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
      file = "fits/dz4/m3_dz4_rp")
    
    # No Warnings
    
    CL = 1e4
    m4_dz4_rp <- brm(
      data = dz4,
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
      file = "fits/dz4/m4_dz4_rp")
    
    # No Warnings
    
    get_variables(m4_dz4_rp)
    
    
    CL = 1e4
    m4b_dz4_rp <- brm(
      data = dz4,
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
      file = "fits/dz4/m4b_dz4_rp")
    
    


  # =======================
  # Diagnostics
  # =======================
    
    # :::::::::::::::::
    # Convergence
    # :::::::::::::::::
    
      fit <- m3_dz4_rp # m00_dz4_rp, m1_dz4_rp, m2_dz4_rp, m3_dz4_rp, m4_dz4_rp, m4b_dz4_rp
    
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
      # get_variables(fit)
      mcmc_acf(fit, pars = c('b_zonec', 'b_zoned', 'b_zonee', 'b_yearS'), type = "acf")
      
      d <- mcmc_acf(fit, pars = c('b_yearS'), type = "acf")
      d$data$Chain <- factor(d$data$Chain)
      ggplot(d$data, aes(Lag, AC, color = Chain, fill = Chain)) + 
        geom_smooth(alpha = 0.5) + 
        coord_cartesian(xlim = c(0,10), ylim = c(-0.1, 1)) + 
        geom_hline(yintercept = 0, linetype = 'dashed') +
        #scale_color_okabe_ito()
        scale_fill_npg(alpha = 0.5) +
        scale_color_npg() +
        scale_x_continuous(breaks = scales::breaks_pretty()) +
        ylab('ACF')
      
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
  # --- Model Comparisons
  # =======================
    
      # See the following discussion on elpd_diff: https://discourse.mc-stan.org/t/loo-comparison-in-reference-to-standard-error/4009  
      
      m00_dz4_rp  <- add_criterion(m00_dz4_rp, c("loo", "waic"))
      # 2 (0.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m1_dz4_rp   <- add_criterion(m1_dz4_rp, c("loo", "waic"))
      # 4 (1.4%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_dz4_rp   <- add_criterion(m2_dz4_rp, c("loo", "waic"))
      # 1: 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m3_dz4_rp   <- add_criterion(m3_dz4_rp, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead.  
      
      m4_dz4_rp   <- add_criterion(m4_dz4_rp, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m4b_dz4_rp   <- add_criterion(m4b_dz4_rp, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead.  
      
      # For publication
      w_loo_rp_dz4 <- loo_compare(m00_dz4_rp, m1_dz4_rp, m2_dz4_rp, m3_dz4_rp, m4_dz4_rp, m4b_dz4_rp, criterion = "loo") 
      
      w_loo_rp_pub_dz4 <- loo_compare(m00_dz4_rp, m1_dz4_rp, m2_dz4_rp, m3_dz4_rp, m4_dz4_rp, criterion = "loo") 
      
      # elpd_diff se_diff
      # M3   0.0       0.0  
      # M4  -0.3       0.3  
      # M2  -0.5       0.5  
      # M1 -33.0       9.0  
      # M0 -55.8      12.7  
      
      rownames(w_loo_rp_pub_dz4) <- c('M3', 'M4', 'M2', 'M1', 'M0')
      # w_loo_rp_dz4[, 1:2] %>% 
      #w_loo_rp_dz4[1:4, 1:2] %>% 
      
      
      m_dz4_elpd_diff_rp_pub <- w_loo_rp_pub_dz4[, 1:2] %>% 
        # zoom in on top 3
        w_loo_rp_pub_dz4[1:3, 1:2] %>% 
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
      
      
      ggsave(paste0(path,'figs/final/dz4_Models_Comps_DeltaELPD_sansTitle_rp.jpg'), m_dz4_elpd_diff_rp_pub, width = 3, height = 3, dpi = 300)
      
    
       
  # ==========================
  # Summaries
  # ==========================    
      
      # very handy:
      # m <- <model>
      # posterior::summarise_draws(m, "mean", "sd",  ~quantile(.x, probs = c(0.025, 0.975)))
      
      
      # :::::::::::::::::::::
      # Slope estimates: yearS (M2-M4)
      # :::::::::::::::::::::
      
      bind_rows(
        m2_dz4_rp |>
          as_draws_df() |>
          select(cor_site__Intercept__yearS) |>
          rename(rho = cor_site__Intercept__yearS) |>
          mutate(model = 'M2'),
        
        m3_dz4_rp |>
          as_draws_df() |>
          select(cor_site__Intercept__yearS) |>
          rename(rho = cor_site__Intercept__yearS) |>
          mutate(model = 'M3'),
        
        m4_dz4_rp |>
          as_draws_df() |>
          select(cor_site__Intercept__yearS) |>
          rename(rho = cor_site__Intercept__yearS) |>
          mutate(model = 'M4')
      ) |>
        
        ggplot(aes(x = rho, fill = model, color = model)) +
        stat_halfeye(.width = c(.68, .95), p_limits = c(.0001, .9999), alpha = 0.5) +
        scale_color_manual(values = zcols) +
        scale_fill_manual(values = zcols) 
      
      # :::::::::::::::::::::
      # Slope estimates: yearS (M2)
      # :::::::::::::::::::::
      
      m2_dz4_rp_pop_slope <- m2_dz4_rp |>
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
      
      ggsave(paste0(path,'figs/final/m2_dz4_rp_pop_slope.jpg'), m2_dz4_rp_pop_slope, width = 3, height = 3, dpi = 300)
            
      # :::::::::::::::::::::
      # Slope estimates: yearS x zone (M4b)
      # :::::::::::::::::::::
      
        m4b_dz4_rp_pop_slope <- m4b_dz4_rp |>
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
                                    scale_color_manual(values = zcols) +
                                    scale_fill_manual(values = zcols) +
                                    xlab(bquote(Beta[3]~(yearS))) +
                                    ylab('Density') +
                                    theme(legend.position = 'none',
                                          axis.title = element_text(size = 12),
                                          axis.text.x = element_text(size = 10),
                                          axis.text.y = element_text(size = 10, face = 'bold')
                                    ) 
        ggsave(paste0(path,'figs/final/m4b_dz4_rp_pop_slope_sansLeg.jpg'), m4b_dz4_rp_pop_slope, width = 3, height = 3.0, dpi = 250)
        
      
      # :::::::::::::::::::::
      # Random effects (M2, M3) 
      # :::::::::::::::::::::
        
        
        m2_dz4_rp_slope_Intercept_cor_sigmas_points <- m2_dz4_rp |>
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
                                                          scale_color_d3(palette = "category20", alpha = 0.75) +
                                                          xlab('Intercepts') +
                                                          ylab('Slopes') +
                                                          theme(legend.position = 'right',
                                                                axis.title = element_text(size = 12),
                                                                axis.text.x = element_text(size = 10),
                                                                axis.text.y = element_text(size = 10, face = 'bold')
                                                          )  
        
        ggsave(paste0(path,'figs/final/m2_dz4_rp_slope_Intercept_cor_sigmas_points.jpg'), m2_dz4_rp_slope_Intercept_cor_sigmas_points, width = 4.0, height = 3.0, dpi = 250)
        
        
      # :::::::::::::::::::::
      # M2 Intercept estimates (for SM)
      # :::::::::::::::::::::
      
        # ---  Slope estimates across: m2 vs m3: yearS 
        m2_dz4_rp_pop_intercepts_x_site <- m2_dz4_rp |>
                                                spread_draws(b_Intercept, r_site[site,term]) |>
                                                filter(term == 'Intercept') |>
                                                # add the grand mean to the group-specific deviations
                                                mutate(mu = b_Intercept + r_site) |>
                                                
                                            ggplot(aes(x = mu, y = reorder(site, mu))) +
                                                stat_halfeye(.width = c(.68, .95)) +
                                                geom_vline(xintercept = fixef(m3_dz3_rp)[1, 1], color = "#000000", size = 1) +
                                                geom_vline(xintercept = fixef(m3_dz3_rp)[1, 3:4], color = "#000000", linetype = 2) +
                                                scale_fill_manual(values = cbbPalette[10]) +
                                                xlab(bquote(alpha)) +
                                                ylab('Site') +
                                                theme(axis.title = element_text(size = 12),
                                                      axis.text.x = element_text(size = 10),
                                                      axis.text.y = element_text(size = 10)
                                                ) 
        
          ggsave(paste0(path,'figs/final/m2_dz4_rp_pop_intercepts_x_site.jpg'), m2_dz4_rp_pop_intercepts_x_site, width = 4.5, height = 6, dpi = 250)
 
            
                 
# ############################
# Appendix A. Data
# ############################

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
    
    
    # --- dropping zone (a) 
    dz2 <- dz |> filter(zone != 'a')
    
    # --- dropping zone (a) & (b)
    dz3 <- dz |> filter(!zone %in% c('a','f'))
    
  # =======================
  # Export model-ready dataset
  # ======================= 
    
    write_tsv(dz3, paste0(path, '../data/ndvi/ndvi_time_x_HGzone_data.tsv'))

    # test <- read_tsv(paste0(path, '../data/ndvi/ndvi_time_x_HGzone_data.tsv'))

    
    
# ############################
# Appendix B. Initial models (w/ default priors)
# ############################
   
  # =======================
  # Fits
  # =======================   
    
  # --- Chain length
  CL = 5e3
    
    # :::::::::::::::::::::
    # M0
    # ::::::::::::::::::::: 
    # bumping up the iteractions to 5e3 resolved the ESS warning. Doing the same with the above for an initial comparison.
      
      m0_v0 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ 1 + (1 | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/v0/m0_v0"
      )
    
    
    # :::::::::::::::::::::
    # M1
    # :::::::::::::::::::::
    
      m1_v0 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ yearS + (1 | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/v0/m1_v0"
      )
      # No Warning messages
    
    # :::::::::::::::::::::
    # M2
    # :::::::::::::::::::::
    # --- varying slopes and intercepts across sites
      
      m2_v0 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ yearS + (yearS | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/v0/m2_v0"
      )
      
    # No Warning messages
      
    # :::::::::::::::::::::
    # M3
    # :::::::::::::::::::::
      
      # --- + effect of hydrogeomorphic zone + varying slopes and intercepts across sites
      m3_v0 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ yearS + zone + (yearS | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/v0/m3_v0"
      )
      # No warnings
      
    # :::::::::::::::::::::
    # M4
    # :::::::::::::::::::::
      
      m4_v0 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ yearS * zone + (yearS | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/v0/m4_v0"
      )
      # No warnings
      
      m4b_v0 <- brm(
        data = dz3,
        family = Beta,
        formula = meanNDVI ~ yearS:zone + (yearS | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/v0/m4b_v0"
      )
      # No warnings
      
      
 
      
  # =======================
  # Diagnostics
  # =======================
      
      # :::::::::::::::::
      # Convergence
      # :::::::::::::::::
      
      fit <- m4b_v0 # m0_v0, m1_v0, m2_v0, m3_v0, m4_v0, m4b_v0
      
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
      # get_variables(fit)
      mcmc_acf(fit, pars = c('b_zonec', 'b_zoned', 'b_zonee', 'b_yearS'), type = "acf")
      
      d <- mcmc_acf(fit, pars = c('b_yearS'), type = "acf")
      d$data$Chain <- factor(d$data$Chain)
      ggplot(d$data, aes(Lag, AC, color = Chain, fill = Chain)) + 
        geom_smooth(alpha = 0.5) + 
        coord_cartesian(xlim = c(0,10), ylim = c(-0.1, 1)) + 
        geom_hline(yintercept = 0, linetype = 'dashed') +
        #scale_color_okabe_ito()
        scale_fill_npg(alpha = 0.5) +
        scale_color_npg() +
        scale_x_continuous(breaks = scales::breaks_pretty()) +
        ylab('ACF')
      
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
      # --- Model Comparisons
      # =======================
      
      
      # =======================
      # --- Pareto K - Warnings
      # =======================
      
      # --- When using the default, uninformative priors we get Pareto-k warnings for 4 points:
      
      bad_pts <- loo::loo(<original:m2_dz3>) |> 
                    loo::pareto_k_ids(threshold = 0.5)
      # 23 197 271 296
      
      dz3[bad_pts,]
      # site             id  year yearS meanNDVI zone
      # 
      # 1 Browns Island     1  2021    22    0.188 c
      # 2 Pillar            9  2021    22    0.140 b
      # 3 Tennasillahe     12  2021    22    0.139 b
      # 4 Welch            13  2021    22    0.148 b
      
      # --- We get Pareto-k warnings for 2-3 points after using regularizing priors
      
      
      bad_pts_m2_rp <- loo::loo(m2_dz3_rp) |> 
        loo::pareto_k_ids(threshold = 0.7)
      # 197 271 296
      
      bad_pts_m3_rp <- loo::loo(m3_dz3_rp) |> 
        loo::pareto_k_ids(threshold = 0.7)
      # 197 296
      
      bad_pts_m4_rp <- loo::loo(m4_dz3_rp) |> 
        loo::pareto_k_ids(threshold = 0.7)
      # 197 296
      
      # Assuming that each of these points is the result of satellite coverage issues.
      
      dz4 <- dz3[-c(23, 197, 271, 296),]
      
      
      # --- save
      write_tsv(dz4, )
      
      
      
# ############################
# Appendix C. Prior predictive simulations
# ############################

  # Solomon Kurz has a nice blog post on fitting a Beta model w/ brms:
  # https://solomonkurz.netlify.app/blog/2023-06-25-causal-inference-with-beta-regression/
  #
  # He likes using a Normal for the beta priors in Beta models. Below I toy 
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
      
      # Solomon's approach - very handy
      prior(gamma(4, 0.1)) %>%  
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


  
# ############################
# Appendix D. Initial models (w/ restrictive priors; dvr)
# ############################
  
  # =======================
  # Fits: w/ regularizing. priors
  # ======================= 
  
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
    
    fit <- m3_dz3_rp # m00_dz3_rp, m1_dz3_rp, m2_dz3_rp, m3_dz3_rp, m4_dz3_rp, m4b_dz3_rp
    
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
    
    d <- mcmc_acf(fit, pars = c('b_yearS'), type = "acf")
    
    d$data$Chain <- factor(d$data$Chain)
    
    ggplot(d$data, aes(Lag, AC, color = Chain, fill = Chain)) + 
      geom_smooth(alpha = 0.5) + 
      coord_cartesian(xlim = c(0,10), ylim = c(-0.1, 1)) + 
      geom_hline(yintercept = 0, linetype = 'dashed') +
      #scale_color_okabe_ito()
      scale_fill_npg(alpha = 0.5) +
      scale_color_npg() +
      scale_x_continuous(breaks = scales::breaks_pretty()) +
      ylab('ACF')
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
        # 197 271 296
      
      bad_pts_m3_rp <- loo::loo(m3_dz3_rp) |> 
        loo::pareto_k_ids(threshold = 0.7)
      # 197 296
      
      bad_pts_m4_rp <- loo::loo(m4_dz3_rp) |> 
        loo::pareto_k_ids(threshold = 0.7)
      # 197 296
      
      dz3[c(197, 271, 296),]
      
    
   
# ############################
# Appendix E. M3 w/ zone index
# ############################
            
    # https://bookdown.org/content/4857/god-spiked-the-integers.html
    # https://discourse.mc-stan.org/t/index-approach-for-categorical-predictors-in-a-multi-level-model-featuring-continuous-variables-in-brms/19924
    # https://solomonkurz.netlify.app/blog/2021-06-05-don-t-forget-your-inits/
          
  # --- create index for zone to model each intercept separately
  dz4b <- dz4 |>
            mutate(zone_t = case_when(
                                zone == 'b'~1,
                                zone == 'c'~2,
                                zone == 'd'~3,
                                zone == 'e'~4,
            ))
    
          dz4b$zone_t <- factor(dz4b$zone_t, levels = 1:4, labels = c('b','c','d','e')) 
          
          
          # --------------------
          # --- trouble setting priors m3c_dz4_rp:
          # --------------------
          # helpful
          m3_index_priors <- default_prior(data = dz4b,
                                           family = Beta,
                                           #formula = meanNDVI ~ 0 + Intercept + zone + yearS + (yearS | site),
                                           bf(meanNDVI ~ a + b + c,
                                              a ~ 0 + Intercept,
                                              b ~ 0 + zone_t,
                                              c ~ yearS + (yearS | site),
                                              nl = TRUE
                                           ),
                                           autocor = NULL)
          
          # --- To Do: Setting initial values for MCMC to help improve chain convergence. Values based on m3_dz4_rp values. Might help avoid tree warning?
          
          # inits <- list(
          #   Intercept = -1,
          #   sigma     = 150,
          #   beta      = 520
          # )
          
          
          CL = 1e4
          m3c_dz4_rp <- brm(
            data = dz4b,
            family = Beta,
            #formula = meanNDVI ~ 0 + Intercept + zone + yearS + (yearS | site),
            bf(meanNDVI ~ a + b + c,
              a ~ 0 + Intercept,
              b ~ 0 + zone_t,
              c ~ yearS + (yearS | site),
              nl = TRUE
            ),
            autocor = NULL,
            prior = c(prior(normal(-1, 0.5), nlpar = a, coef = Intercept), # I can't seem to have two class = sd ... why?
                      prior(normal(-1, 0.5), nlpar = b, coef = zone_tb),
                      prior(normal(-1, 0.5), nlpar = b, coef = zone_tc),
                      prior(normal(-1, 0.5), nlpar = b, coef = zone_td),
                      prior(normal(-1, 0.5), nlpar = b, coef = zone_te),
                      prior(normal(0, 0.01), nlpar = c, coef = yearS),
                      prior(gamma(4, 0.1), class = phi),
                      prior(exponential(1), class = sd, nlpar = c),
                      prior(lkj(2), class = cor)),
            cores = 4,
            iter = CL,
            warmup = CL/2,
            # inc_warmup = TRUE, throws an error: Error in checkForRemoteErrors(val) :  4 nodes produced errors; first error: passing unknown arguments: inc_warmup.
            seed = 1973,
            file = "fits/dz4/m3c_dz4_rp")
          
          # Warning messages:
          # 1: There were 430 transitions after warmup that exceeded the maximum treedepth. Increase max_treedepth above 10. See
          # https://mc-stan.org/misc/warnings.html#maximum-treedepth-exceeded 
          # 2: Examine the pairs() plot to diagnose sampling problems
        
  # =======================
  # Diagnostics
  # =======================
          
    # :::::::::::::::::
    # Convergence
    # :::::::::::::::::
          
      fit <- m3_dz4_rp # m3_dz4_rp vs m3c_dz4_rp
          
          # Visualize chains
          plot(fit)
          
          # Visualize chains for site intercepts
          # post_ranef <- posterior_samples(fit, add_chain = T) |>
          #   select(-lp__, -iter, -contains("b_"), -contains("sd_"), -contains("Intercept_"))
          # 
          # mcmc_trace(post_ranef)
          
          # --- Rhat values (all 1)
          rhat_vals <- brms::rhat(fit)
          bayesplot::mcmc_rhat_data(rhat_vals)
          
          bayesplot::mcmc_rhat(rhat_vals)
          
          # --- Effective sample ratio (effective sample size/chain length)   
          neff_vals <- neff_ratio(fit)
          bayesplot::mcmc_neff_data(neff_vals) |> print(n=35)
          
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
          preds <- fit %>%
            add_predicted_draws(fit)
          
          ggplot(preds) + 
            stat_pointinterval(aes(x = .row, y = .prediction)) +
            geom_point(aes(x = .row, y = Nfix), color = cbbPalette[7]) +
            facet_grid(fixation_location ~ rsf, scales = 'free_x')  
          
          
  # =======================
  # --- Model Comparisons
  # =======================
  
    m3c_dz4_rp  <- add_criterion(m3c_dz4_rp, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
          
          
    w_loo_rp_all_dz4 <- loo_compare(m00_dz4_rp, m1_dz4_rp, m2_dz4_rp, m3_dz4_rp, m3c_dz4_rp, m4_dz4_rp, criterion = "loo") 
          
    rownames(w_loo_rp_all_dz4) <- c('M3', 'M4', 'M3c','M2', 'M1', 'M0')
    # w_loo_rp_dz4[, 1:2] %>% 
    #w_loo_rp_dz4[1:4, 1:2] %>% 
          
          
          w_loo_rp_all_dz4[1:4, 1:2] %>% 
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
          
  # ==========================
  # Summaries
  # ==========================       
          
    # :::::::::::::::::::::::::: 
    # 	Parameter plots 
    # ::::::::::::::::::::::::::       
    # not sure that I will include the below plot in the SM 4/24/25   
          
          
      # ---  Intercept estimates m3 vs. m3c: zone
      get_variables(m3_dz4_rp)
          
          
          m3_dz4_rp |> 
            mcmc_plot(variable = c('b_zonec', 'b_zoned', 'b_zonee'), 
                      prob = 0.68,
                      prob_outer = 0.95,
                      regex = T) +
            geom_vline(xintercept = 0, linetype = 'dashed') +
            #scale_y_discrete(labels = rev(treat_labels), limits = rev) +
            ggtitle("Zone effects") +
            theme(axis.text.y = element_text(hjust = 0),
                  plot.title = element_text(size = 11, face = "bold"))       
      
      get_variables(m3c_dz4_rp)
          
          
          m3c_dz4_rp |> 
            mcmc_plot(variable = c('b_b_zone_tb', 'b_b_zone_tc', 'b_b_zone_td', 'b_b_zone_te'), 
                      prob = 0.68,
                      prob_outer = 0.95,
                      regex = T) +
            geom_vline(xintercept = 0, linetype = 'dashed') +
            #scale_y_discrete(labels = rev(treat_labels), limits = rev) +
            ggtitle("Zone effects") +
            theme(axis.text.y = element_text(hjust = 0),
                  plot.title = element_text(size = 11, face = "bold"))   
          
          # get_variables(m3c_dz4_rp)
          m3_dz4_index_BetaZones <- m3c_dz4_rp |>
                                        as_draws_df() |>
                                        select('b_a_Intercept',starts_with("b_b_zone")) |>
                                        rename(
                                          Intercept = 'b_a_Intercept',
                                          B = `b_b_zone_tb`,
                                          C = `b_b_zone_tc`,
                                          D = `b_b_zone_td`,
                                          E = `b_b_zone_te`
                                        ) |>
                                        pivot_longer(!Intercept,
                                                     names_to = 'zone',
                                                     values_to = 'beta') |>
                                        mutate(ndvi = plogis(Intercept + beta) - plogis(beta),
                                               p_Intercept = plogis(Intercept),
                                               p_beta = plogis(beta)) |>
                                      
                                        ggplot(aes(x = beta, color = zone, fill = zone)) +
                                        #ggplot(aes(x = p_beta, color = zone, fill = zone)) +
                                        stat_halfeye(.width = c(.68, .95), alpha = 0.3) +
                                        #geom_vline(xintercept = 0, linetype = 2) +
                                        #scale_y_continuous(NULL, breaks = NULL) +
                                        scale_fill_manual(values = zcols) +
                                        scale_color_manual(values = zcols) +
                                        # scale_fill_d3(alpha = 0.5) +
                                        xlab(bquote(Beta[2]~(yearS))) +
                                        #xlab(bquote(bar(NDVI))) +
                                        ylab('Density') +
                                        theme(legend.position = 'top',
                                              axis.title = element_text(size = 12),
                                              axis.text.x = element_text(size = 10),
                                              axis.text.y = element_text(size = 10)
                                        ) 
          
          ggsave(paste0(path,'figs/final/m3c_dz4_intercepts_zones.jpg'), m3_dz4_index_BetaZones, width = 3, height = 3.25, dpi = 300)
          
          ggsave(paste0(path,'figs/m4_dz3_pop_slope.jpg'), m4_dz3_pop_slope, width = 3, height = 3, dpi = 250)
 
          
          
          
          
          
# ############################
# Appendix F. AR-1..3 inclusion & model comparison
# ############################
          
  # =======================
  # Top models fits M3 & M2
  # =======================
          
    # :::::::::::::::::
    # M2 AR1..3 fits
    # :::::::::::::::::       
    # Note - need to add the <init = '0'> condition, otherwise the model fails to run due to poor initial values.
    # idea from: https://discourse.mc-stan.org/t/using-autoregressive-model-brms-with-logit-link-and-beta-distribution/32442
          
      CL = 1e4
      m2_dz4_rp_ar1 <- brm(
                          data = dz4,
                          family = Beta,
                          formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site) + ar(time = yearS, gr = site, p=1),
                          prior = c(prior(normal(-1, 0.5), class = b),
                                    prior(normal(0, 0.01), class = b, coef = yearS),
                                    prior(gamma(4, 0.1), class = phi),
                                    prior(exponential(1), class = sd),
                                    prior(lkj(2), class = cor)),
                          init = '0',
                          chains = 4,
                          cores = 4,
                          iter = CL,
                          warmup = CL/2,
                          seed = 1973,
                          file = "fits/ndvi/dz4/m2_dz4_rp_ar1")
          
      # No Warnings
      
      m2_dz4_rp_ar2 <- brm(
                        data = dz4,
                        family = Beta,
                        formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site) + ar(time = yearS, gr = site, p=2),
                        prior = c(prior(normal(-1, 0.5), class = b),
                                  prior(normal(0, 0.01), class = b, coef = yearS),
                                  prior(gamma(4, 0.1), class = phi),
                                  prior(exponential(1), class = sd),
                                  prior(lkj(2), class = cor)),
                        init = '0',
                        chains = 4,
                        cores = 4,
                        iter = CL,
                        warmup = CL/2,
                        seed = 1973,
                        file = "fits/ndvi/dz4/m2_dz4_rp_ar2")
        # No Warnings
      
        m2_dz4_rp_ar3 <- brm(
                        data = dz4,
                        family = Beta,
                        formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site) + ar(time = yearS, gr = site, p=3),
                        prior = c(prior(normal(-1, 0.5), class = b),
                                  prior(normal(0, 0.01), class = b, coef = yearS),
                                  prior(gamma(4, 0.1), class = phi),
                                  prior(exponential(1), class = sd),
                                  prior(lkj(2), class = cor)),
                        init = '0',
                        chains = 4,
                        cores = 4,
                        iter = CL,
                        warmup = CL/2,
                        seed = 1973,
                        file = "fits/ndvi/dz4/m2_dz4_rp_ar3") 
          
    # :::::::::::::::::
    # M2 AR1..3 Model Comps
    # :::::::::::::::::  
        
        m2_dz4_rp_ar1  <- add_criterion(m2_dz4_rp_ar1, c("loo", "waic"))
        # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m2_dz4_rp_ar2  <- add_criterion(m2_dz4_rp_ar2, c("loo", "waic"))
        # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m2_dz4_rp_ar3  <- add_criterion(m2_dz4_rp_ar3, c("loo", "waic"))
        # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        loo_compare(m2_dz4_rp, m2_dz4_rp_ar1, m2_dz4_rp_ar2, m2_dz4_rp_ar3, criterion = "loo") 
        #            elpd_diff se_diff
        # m2_dz4_rp      0.0       0.0   
        # m2_dz4_rp_ar1 -0.4       0.2   
        # m2_dz4_rp_ar3 -0.4       0.5   
        # m2_dz4_rp_ar2 -0.9       0.4   
      
      
    # :::::::::::::::::
    # M3 AR1..3 fits
    # :::::::::::::::::  
        
          m3_dz4_rp_ar1 <- brm(
                            data = dz4,
                            family = Beta,
                            formula = meanNDVI ~ 0 + Intercept + zone + yearS + (yearS | site) + ar(time = yearS, gr = site, p=1),
                            prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                                      prior(normal(0, 0.01), class = b, coef = yearS),
                                      prior(gamma(4, 0.1), class = phi),
                                      prior(exponential(1), class = sd),
                                      prior(lkj(2), class = cor)),
                            init = '0',
                            chains = 4,
                            cores = 4,
                            iter = CL,
                            warmup = CL/2,
                            seed = 1973,
                            file = "fits/ndvi/dz4/m3_dz4_rp_ar1") 
          
          m3_dz4_rp_ar2 <- brm(
                            data = dz4,
                            family = Beta,
                            formula = meanNDVI ~ 0 + Intercept + zone + yearS + (yearS | site) + ar(time = yearS, gr = site, p=2),
                            prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                                      prior(normal(0, 0.01), class = b, coef = yearS),
                                      prior(gamma(4, 0.1), class = phi),
                                      prior(exponential(1), class = sd),
                                      prior(lkj(2), class = cor)),
                            init = '0',
                            chains = 4,
                            cores = 4,
                            iter = CL,
                            warmup = CL/2,
                            seed = 1973,
                            file = "fits/ndvi/dz4/m3_dz4_rp_ar2") 
          
          m3_dz4_rp_ar3 <- brm(
                            data = dz4,
                            family = Beta,
                            formula = meanNDVI ~ 0 + Intercept + zone + yearS + (yearS | site) + ar(time = yearS, gr = site, p=3),
                            prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                                      prior(normal(0, 0.01), class = b, coef = yearS),
                                      prior(gamma(4, 0.1), class = phi),
                                      prior(exponential(1), class = sd),
                                      prior(lkj(2), class = cor)),
                            init = '0',
                            chains = 4,
                            cores = 4,
                            iter = CL,
                            warmup = CL/2,
                            seed = 1973,
                            file = "fits/ndvi/dz4/m3_dz4_rp_ar3") 
          
          
      # :::::::::::::::::
      # M3 AR1..3 Model Comps
      # :::::::::::::::::  
          
          m3_dz4_rp_ar1  <- add_criterion(m3_dz4_rp_ar1, c("loo", "waic"))
          # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
          
          m3_dz4_rp_ar2  <- add_criterion(m3_dz4_rp_ar2, c("loo", "waic"))
          # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
          
          m3_dz4_rp_ar3  <- add_criterion(m3_dz4_rp_ar3, c("loo", "waic"))
          # 13 (4.4%) p_waic estimates greater than 0.4. We recommend trying loo instead.
          
          
          loo_compare(m2_dz4_rp, m3_dz4_rp, m3_dz4_rp_ar1, m3_dz4_rp_ar2, m3_dz4_rp_ar3, criterion = "loo") 
          #             elpd_diff se_diff
          # m3_dz4_rp      0.0       0.0   
          # m3_dz4_rp_ar2 -0.6       0.4   
          # m3_dz4_rp_ar1 -0.7       0.2   
          # m3_dz4_rp_ar3 -0.8       0.5   
          
          
 
          
          
          
# ############################
# Appendix Z. Intercept notation checks
# ############################
          
  # =======================
  # Fits
  # =======================   
              
    m00_dz4_rp_iCheck <- brm(
                          data = dz4,
                          family = Beta,
                          formula = meanNDVI ~ 1  + (1 | site),
                          #autocor = NULL,
                          prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                                    prior(gamma(4, 0.1), class = phi),
                                    prior(exponential(1), class = sd)),
                          cores = 4,
                          iter = CL,
                          warmup = CL/2,
                          seed = 1973,
                          file = "fits/ndvi/dz4/tests/m00_dz4_rp_iCheck")
          
          
    # No Warnings
    m1_dz4_rp_iCheck <- brm(
            data = dz4,
            family = Beta,
            formula = meanNDVI ~ yearS + (1 | site),
            #autocor = NULL,
            prior = c(prior(normal(-1, 0.5), class = Intercept), 
                      prior(normal(0, 0.01), class = b, coef = yearS),
                      prior(gamma(4, 0.1), class = phi),
                      prior(exponential(1), class = sd)),
            cores = 4,
            iter = CL,
            warmup = CL/2,
            seed = 1973,
            file = "fits/ndvi/dz4/tests/m1_dz4_rp_iCheck"
          )

          # No Warnings
          get_prior(m1_dz4_rp)
    # No Warnings     
          
           
    m2_dz4_rp_iCheck <- brm(
                          data = dz4,
                          family = Beta,
                          formula = meanNDVI ~ yearS + (yearS | site),
                          autocor = NULL,
                          prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                                    prior(normal(0, 0.01), class = b, coef = yearS),
                                    prior(gamma(4, 0.1), class = phi),
                                    prior(exponential(1), class = sd),
                                    prior(lkj(2), class = cor)),
                          cores = 4,
                          iter = CL,
                          warmup = CL/2,
                          seed = 1973,
                          file = "fits/ndvi/dz4/tests/m2_dz4_rp_iCheck")
          
          # No Warnings
          
          
    m3_dz4_rp_iCheck <- brm(
                          data = dz4,
                          family = Beta,
                          formula = meanNDVI ~ zone + yearS + (yearS | site),
                          autocor = NULL,
                          prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                                    prior(normal(0, 0.01), class = b, coef = yearS),
                                    prior(gamma(4, 0.1), class = phi),
                                    prior(exponential(1), class = sd),
                                    prior(lkj(2), class = cor)),
                          cores = 4,
                          iter = CL,
                          warmup = CL/2,
                          seed = 1973,
                          file = "fits/ndvi/dz4/tests/m3_dz4_rp_iCheck")
          
          # No Warnings
          
          
    m4_dz4_rp_iCheck <- brm(
                          data = dz4,
                          family = Beta,
                          formula = meanNDVI ~ zone * yearS + (yearS | site),
                          autocor = NULL,
                          prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                                    prior(normal(0, 0.01), class = b, coef = yearS),
                                    prior(gamma(4, 0.1), class = phi),
                                    prior(exponential(1), class = sd),
                                    prior(lkj(2), class = cor)),
                          cores = 4,
                          iter = CL,
                          warmup = CL/2,
                          seed = 1973,
                          file = "fits/ndvi/dz4/tests/m4_dz4_rp_iCheck")
          
    # No Warnings
          
          
    m4b_dz4_rp_iCheck <- brm(
                          data = dz4,
                          family = Beta,
                          formula = meanNDVI ~ yearS:zone + (yearS | site),
                          autocor = NULL,
                          prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                                    prior(normal(0, 0.01), class = b),
                                    prior(gamma(4, 0.1), class = phi),
                                    prior(exponential(1), class = sd),
                                    prior(lkj(2), class = cor)),
                          cores = 4,
                          iter = CL,
                          warmup = CL/2,
                          seed = 1973,
                          file = "fits/ndvi/dz4/tests/m4b_dz4_rp_iCheck")
          
    # No Warnings 
    
    
  # =======================
  # Diagnostics
  # =======================
    
    # :::::::::::::::::
    # Convergence
    # :::::::::::::::::
    
    fit <- m3_dz4_rp # m00_dz4_rp_iCheck, m2_dz4_rp_iCheck, m2_dz4_rp_iCheck, m3_dz4_rp_iCheck, m4_dz4_rp_iCheck, m4b_dz4_rp_iCheck
    
    # Visualize chains
    plot(fit)
    
    # Visualize chains for site intercepts
    # post_ranef <- posterior_samples(fit, add_chain = T) |>
    #   select(-lp__, -iter, -contains("b_"), -contains("sd_"), -contains("Intercept_"))
    # 
    # mcmc_trace(post_ranef)
    
    # --- Rhat values (all 1)
    rhat_vals <- brms::rhat(fit)
    bayesplot::mcmc_rhat_data(rhat_vals)
    
    bayesplot::mcmc_rhat(rhat_vals)
    
    # --- Effective sample ratio (effective sample size/chain length)   
    neff_vals <- neff_ratio(fit)
    bayesplot::mcmc_neff_data(neff_vals) |> print(n=35)
    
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
    preds <- fit %>%
      add_predicted_draws(fit)
    
    ggplot(preds) + 
      stat_pointinterval(aes(x = .row, y = .prediction)) +
      geom_point(aes(x = .row, y = Nfix), color = cbbPalette[7]) +
      facet_grid(fixation_location ~ rsf, scales = 'free_x')  
    
    
    # =======================
    # --- Model Comparisons
    # =======================
    # , , m2_dz4_rp_iCheck, m3_dz4_rp_iCheck, m4_dz4_rp_iCheck, m4b_dz4_rp_iCheck
    m00_dz4_rp_iCheck  <- add_criterion(m00_dz4_rp_iCheck, c("loo", "waic"))
    # 2 (0.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m1_dz4_rp_iCheck  <- add_criterion(m1_dz4_rp_iCheck, c("loo", "waic"))
    # 4 (1.4%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m2_dz4_rp_iCheck  <- add_criterion(m2_dz4_rp_iCheck, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m3_dz4_rp_iCheck  <- add_criterion(m3_dz4_rp_iCheck, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m4_dz4_rp_iCheck  <- add_criterion(m4_dz4_rp_iCheck, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m4b_dz4_rp_iCheck  <- add_criterion(m4b_dz4_rp_iCheck, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    
   loo_compare(m00_dz4_rp_iCheck, m1_dz4_rp_iCheck, m2_dz4_rp_iCheck, m3_dz4_rp_iCheck, m4_dz4_rp_iCheck, m4b_dz4_rp_iCheck, criterion = "loo") 
   #                 elpd_diff se_diff
   # m4b_dz4_rp_iCheck   0.0       0.0  
   # m4_dz4_rp_iCheck    0.0       0.2  
   # m3_dz4_rp_iCheck   -0.2       0.6  
   # m2_dz4_rp_iCheck   -0.4       0.6  
   # m1_dz4_rp_iCheck  -32.7       8.8  
   # m00_dz4_rp_iCheck -55.6      12.6  
   
   loo_compare(m00_dz4_rp_iCheck, m1_dz4_rp_iCheck, m2_dz4_rp_iCheck, m3_dz4_rp_iCheck, m4_dz4_rp_iCheck, criterion = "loo") 
   #                  elpd_diff se_diff
   # m4_dz4_rp_iCheck    0.0       0.0  
   # m3_dz4_rp_iCheck   -0.2       0.5  
   # m2_dz4_rp_iCheck   -0.3       0.6  
   # m1_dz4_rp_iCheck  -32.7       9.0  
   # m00_dz4_rp_iCheck -55.5      12.8  
    
  # ==========================
  # Summaries
  # ==========================    
  
    # :::::::::::::::::::::
    # Slope estimates: yearS (M2:4)
    # :::::::::::::::::::::
    #get_variables(m2_dz4_rp_iCheck)
   
     bind_rows(
       m2_dz4_rp_iCheck |>
         as_draws_df() |>
         select(b_yearS) |>
         mutate(model = 'M2'),
       
       m3_dz4_rp_iCheck |>
         as_draws_df() |>
         select(b_yearS) |>
         #rename(rho = cor_site__Intercept__yearS) |>
         mutate(model = 'M3'),
       
       m4_dz4_rp_iCheck |>
         as_draws_df() |>
         select(b_yearS) |>
         mutate(model = 'M4')
      ) |>
     
     ggplot(aes(x = b_yearS, fill = model, color = model)) +
       stat_halfeye(.width = c(.68, .95), p_limits = c(.0001, .9999), alpha = 0.5) +
       scale_color_manual(values = zcols) +
       scale_fill_manual(values = zcols) 
   
   
   # :::::::::::::::::::::
   # Slope estimates: yearS (M2)
   # :::::::::::::::::::::
   
      m2_dz4_rp_iCheck_pop_slope <- m2_dz4_rp_iCheck |>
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
     
      # ggsave(paste0(path,'figs/final/m2_dz4_rp_pop_slope.jpg'), m2_dz4_rp_pop_slope, width = 3, height = 3, dpi = 300)
     
      
   # :::::::::::::::::::::
   # Slope estimates: yearS x zone
   # :::::::::::::::::::::
   
      m4b_dz4_rp_iCheck_zone_x_slope <- m4b_dz4_rp_iCheck |>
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
                                            scale_color_manual(values = zcols) +
                                            scale_fill_manual(values = zcols) +
                                            xlab(bquote(Beta[3]~(yearS))) +
                                            ylab('Density') +
                                            theme(legend.position = 'none',
                                                  axis.title = element_text(size = 12),
                                                  axis.text.x = element_text(size = 10),
                                                  axis.text.y = element_text(size = 10, face = 'bold')
                                            ) 
      
      
      
# ##############################
# ERRATA
# ##############################
      
      
      
      
      
      
      
      
      # ==========================
      # Summaries
      # ==========================       
      
      # :::::::::::::::::::::::::: 
      # 	Parameter plots 
      # :::::::::::::::::::::::::: 
      
      # ------------------------
      # --- M2: intercept x slope cor
      # ------------------------ 
      
      bind_rows(
        m2_dz4_rp |>
          as_draws_df() |>
          select(cor_site__Intercept__yearS) |>
          rename(rho = cor_site__Intercept__yearS) |>
          mutate(model = 'M2'),
        
        m3_dz4_rp |>
          as_draws_df() |>
          select(cor_site__Intercept__yearS) |>
          rename(rho = cor_site__Intercept__yearS) |>
          mutate(model = 'M3'),
        
        m4_dz4_rp |>
          as_draws_df() |>
          select(cor_site__Intercept__yearS) |>
          rename(rho = cor_site__Intercept__yearS) |>
          mutate(model = 'M4')
      ) |>
        
        ggplot(aes(x = rho, fill = model, color = model)) +
        stat_halfeye(.width = c(.68, .95), p_limits = c(.0001, .9999), alpha = 0.5) +
        scale_color_manual(values = zcols) +
        scale_fill_manual(values = zcols) 
      
      
      m3_dz4_rp |>
        as_draws_df() |>
        select(cor_site__Intercept__yearS) |>
        rename(rho = cor_site__Intercept__yearS) |>
        summarise(median = median(rho),
                  mad   = mad(rho),
                  `2.5%`  = quantile(rho, probs = .025),
                  `97.5%` = quantile(rho, probs = .975))
      # median   mad `2.5%` `97.5%`
      # <dbl> <dbl>  <dbl>   <dbl>
      # 1 -0.742 0.162 -0.940  -0.234      
      
      
      
      # ------------------------
      # --- M2 vs M3: year slope
      # ------------------------ 
      
      #m2_dz4_rp_pop_slope <- m2_dz4_rp |>
      m3_dz4_rp_pop_slope <- m3_dz4_rp |>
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
      
      ggsave(paste0(path,'figs/final/m2_dz4_rp_pop_slope.jpg'), m2_dz4_rp_pop_slope, width = 3, height = 3, dpi = 300)
      # 
      ggsave(paste0(path,'figs/final/m3_dz4_rp_pop_slope.jpg'), m3_dz4_rp_pop_slope, width = 3, height = 3, dpi = 250)
      
      
      # ------------------------
      # --- M4: zone intercept (Go to Appendix )
      # ------------------------ 
      
      # ------------------------
      # --- M4: zone slope [this is showing the slopes, not the intercepts !]
      # ------------------------ 
      
      
      
      
      # :::::::::::::::::::::
      # Posterior predictions
      # :::::::::::::::::::::
      
      # -------------------  
      # year X site trends
      # -------------------        
      # ! USE ND3 DATA TO HIGHLIGHT THE POINTS W/ ELEVATED PSIS SCORES
      
      
      nd3 <- crossing(
        site = unique(dz3$site),
        yearS = seq(0, 24))
      
      
      # --- year trends
      m2_dz3_rp_post_pred <- fitted(m2_dz3_rp, newdata = nd3) |>
        bind_cols(nd4) |>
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
        geom_point(data = dz3[bad_pts,], aes(yearS, meanNDVI), color = cbbPalette[6], shape = 1, size = 5, stroke = 1) +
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
      
      
      ggsave(paste0(path,'figs/final/m2_dz3_post_pred_PSIS_Pts_Circled_300dpi.tiff'), m2_dz3_rp_post_pred, width = 8, height = 8, dpi = 300)
      
      
      # -------------------  
      # year X zone trends
      # -------------------  
      
      # This is admittedly tricky on different fronts.
      
      sites_b <- dz4 |> filter(zone == 'b') |> pull(site) |> unique()
      sites_c <- dz4 |> filter(zone == 'c') |> pull(site) |> unique()
      sites_d <- dz4 |> filter(zone == 'd') |> pull(site) |> unique()
      sites_e <- dz4 |> filter(zone == 'e') |> pull(site) |> unique()
      
      nd4xs <- crossing(
        # zone = unique(dz3$zone),
        site = unique(dz4$site),
        yearS = seq(0, 24),
      ) |>
        mutate(
          zone = case_when(
            site %in%  sites_b ~'b',
            site %in%  sites_c ~'c',
            site %in%  sites_d ~'d',
            site %in%  sites_e ~'e')
        )
      
      
      
      m4b_dz4_rp_fit <- fitted(m4b_dz4_rp, newdata = nd4xs) |>
        bind_cols(nd4xs)
      
      m4b_dz4_rp_post_pred <- m4b_dz4_rp_fit |>
        #filter(zone == 'b') |>
        #group_by(zone) |>
        ggplot(aes(x = yearS, y = Estimate, group = site, color = zone, fill = zone)) +
        # geom_hline(yintercept = 0:1, color = "white") +
        # geom_vline(xintercept = 0:1, color = "white") +
        geom_point(data = dz4, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.25) +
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
      
      
      ggsave(paste0(path,'figs/final/m4b_dz4_rp_post_pred_LegTop_300dpi.tiff'),m4b_dz4_rp_post_pred, width = 8, height = 3, dpi = 300)
      
      
   
   