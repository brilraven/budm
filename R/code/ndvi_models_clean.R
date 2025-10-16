
# ############################
# libraries
# ############################

library(tidyverse)
library(brms)
library(tidybayes)
library(bayesplot)
library(readxl)
library(see) # color palettes
library(ggsci)


theme_set(theme_bw())
cbbPalette <- c("#cccccc", "#000000", "#F0E442", "#E69F00", "#D55E00", "#a50f15", "#56B4E9", "#0072B2", "#009E73", "#006d2c", "#CC79A7","#756bb1")

zcols <- c("#006d2c","#756bb1", "#0072B2","#E69F00")

# ###############################
# path/workspace
# ###############################


path = paste0(getwd(),'/')

WorkSpace = 'workspaces/BUDM_Isl_NDVI_Models_final.RData' 

# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  


# ############################
# Sections
# ############################
# I.    Data
# II.   Models (w/ default priors)
# III.  Prior predictive simulations
# IV.   Models (w/ informed priors)
# V.    Final Models (w/ informed priors & w/out bad data)

# ############################
# Appendices
# ############################

# Appendix A. Model Diagnostics
# Appendix B. AR-1..4 evaluations 

# ############################
# I.    Data
# ############################


  d_v <- read_tsv(paste0(path, '../data/ndvi/ndvi_time_x_HGzone_data.tsv')) %>%
            select(zone, site, year, yearS, meanNDVI) %>%
            rename(reach = zone)  # hydrogeomorphic name changed to reach
           



  # several sites seem to share a similar pattern whereby there's an 'outlier' in yearS = 21

  d_v |>
    ggplot(aes(yearS, meanNDVI, color = reach)) +
    geom_point() +
    geom_smooth(method = "lm", se=FALSE, lwd = 1) +
    see::scale_color_social() +
    facet_wrap(~site)
  


# ############################
# II.   Models (w/ default priors)
# ############################
   
  
  # =======================
  # Model fits
  # ======================= 
  
    # --- Chain length
     CL = 5e3
      # CL = 1e4
    
    # :::::::::::::::::::::
    # M0
    # ::::::::::::::::::::: 
    # bumping up the iteractions to 5e3 resolved the ESS warning. Doing the same with the above for an initial comparison.
    # --- Null model, w/ varying intercepts across sites

      m0_v0 <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + (1 | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/mrkdwn/ndvi/v0/m0_v0")

      # No Warnings
      
      
    # :::::::::::::::::::::
    # M1
    # :::::::::::::::::::::
    # --- yearS + varying intercepts across sites

      m1_v0 <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + yearS + (1 | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/mrkdwn/ndvi/v0/m1_v0")

      # No Warnings
     
    # :::::::::::::::::::::
    # M2
    # :::::::::::::::::::::
    # --- m1 + varying slopes and intercepts across sites
      
      m2_v0 <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/mrkdwn/ndvi/v0/m2_v0")

      # No Warnings
    
    # :::::::::::::::::::::
    # M3
    # :::::::::::::::::::::
    # --- m2 + effect of hydrogeomorphic zone 
      
      m3_v0 <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + reach + yearS + (yearS | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/mrkdwn/ndvi/v0/m3_v0")

      # No Warnings
      
    # :::::::::::::::::::::
    # M4
    # :::::::::::::::::::::
    # --- m3 + yearS x zone interaction
      
      m4_v0 <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + reach * yearS + (yearS | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/mrkdwn/ndvi/v0/m4_v0")

      # No Warnings
      
      
      # Just the interaction
      m4b_v0 <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + reach:yearS + (yearS | site),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/mrkdwn/ndvi/v0/m4b_v0")

      # No Warnings
        
  # =======================
  # Diagnostics (See Appendix A)
  # =======================  
  
  # =======================
  # --- Model Comparison
  # =======================
  
      
    m0_v0  <- add_criterion(m0_v0, c("loo", "waic"))
    # 6 (2.0%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
    m1_v0  <- add_criterion(m1_v0, c("loo", "waic"))
    # Warning: Found 1 observations with a pareto_k > 0.7 in model 'm1_v0'
    # 6 (2.0%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
    m2_v0  <- add_criterion(m2_v0, c("loo", "waic"))
    # 1: Found 3 observations with a pareto_k > 0.7 in model 'm2_v0'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2: 8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
    m3_v0  <- add_criterion(m3_v0, c("loo", "waic"))
    # 1: Found 1 observations with a pareto_k > 0.7 in model 'm3_v0'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2:  8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
    m4_v0  <- add_criterion(m4_v0, c("loo", "waic"))
    # 1: Found 3 observations with a pareto_k > 0.7 in model 'm3_v0'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2:  8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m4b_v0  <- add_criterion(m4b_v0, c("loo", "waic"))
    # 1: Found 3 observations with a pareto_k > 0.7 in model 'm3_v0'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2:  8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    



  # =======================
  # --- Pareto K - Warnings 
  # ======================= 
    
    loo::loo(m1_v0) |> 
      loo::pareto_k_ids(threshold = 0.5)
    # 271 296
    
    loo::loo(m2_v0) |> 
      loo::pareto_k_ids(threshold = 0.5)
    # 23 197 271 296
    
    loo::loo(m3_v0) |> 
      loo::pareto_k_ids(threshold = 0.5)
    # 23 197 271 296
    
    loo::loo(m4_v0) |> 
      loo::pareto_k_ids(threshold = 0.5)
    # 23 197 271 296
    
    
# ############################
# III.  Prior predictive simulations
# ############################
# Solomon Kurz has a nice blog post on fitting a Beta model w/ brms:
# https://solomonkurz.netlify.app/blog/2023-06-25-causal-inference-with-beta-regression/

# Reasoning for priors given in main text
  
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
    
    # Good visual representation related to Martin's point about intercept and slope. Given the logistic link, 
    # ndvi values could easily display rapid growth despite their initial levels (biological constraints aside)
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
    
    
  # =======================
  # Beta <- Gamma
  # =======================   
    
    # :::::::::::::::::::
    # Beta
    # :::::::::::::::::::
    # what we're aiming for
    
    crossing(mu = c(.2, .3, .5),
             phi = c(1, 5, 50, 75)) |> 
      expand(nesting(mu, phi),
             beta = seq(from = .001, to = .999, length.out = 300)) %>% 
      mutate(d   = dbeta(beta, shape1 = mu * phi, shape2 = phi - (mu * phi)),
             mu  = str_c("mu==", mu),
             phi = str_c("phi==", phi)) |>
      
      ggplot(aes(x = beta, y = d)) +
      geom_area() +
      scale_x_continuous(breaks = 0:2 / 2, labels = c("0", ".5", "1")) +
      scale_y_continuous("density", breaks = NULL) +
      ggtitle(expression("Beta given different combinations of "*mu*" and "*phi)) +
      #coord_cartesian(ylim = c(0, 14)) +
      facet_grid(mu ~ phi, labeller = label_parsed) +
      theme(panel.grid = element_blank()) 
    
    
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
# IV.   Models (w/ informed priors)
# ############################
# models w/ informed/regularizing priors 
    
  # =======================
  # Model fits
  # ======================= 
    
    # --- Chain length
    # CL = 5e3
    CL = 1e4

    # :::::::::::::::::::::
    # M0
    # :::::::::::::::::::::   
    # --- Null model, w/ varying intercepts across sites

      m0_vr <- brm(
                data = d_v,
                family = Beta,
                formula = meanNDVI ~ 0 + Intercept + (1 | site),
                prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                          prior(gamma(4, 0.1), class = phi),
                          prior(exponential(1), class = sd)),
                chains = 4,
                cores = 4,
                iter = CL,
                warmup = CL/2,
                seed = 1973,
                file = "fits/mrkdwn/ndvi/vr/m0_vr")
      
      # No Warnings
      
    # :::::::::::::::::::::
    # M1
    # ::::::::::::::::::::: 
    # --- yearS + varying intercepts across sites  
      
      m1_vr <- brm(
                data = d_v,
                family = Beta,
                formula = meanNDVI ~ 0 + Intercept + yearS + (1 | site),
                prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                          prior(normal(0, 0.01), class = b, coef = yearS),
                          prior(gamma(4, 0.1), class = phi),
                          prior(exponential(1), class = sd)),
                chains = 4,
                cores = 4,
                iter = CL,
                warmup = CL/2,
                seed = 1973,
                file = "fits/mrkdwn/ndvi/vr/m1_vr")
      
      # No Warnings
      
    # :::::::::::::::::::::
    # M2
    # ::::::::::::::::::::: 
    # --- m1 + varying slopes and intercepts across sites

      m2_vr <- brm(
                data = d_v,
                family = Beta,
                formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site),
                prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                          prior(normal(0, 0.01), class = b, coef = yearS),
                          prior(gamma(4, 0.1), class = phi),
                          prior(exponential(1), class = sd),
                          prior(lkj(2), class = cor)),
                chains = 4,
                cores = 4,
                iter = CL,
                warmup = CL/2,
                seed = 1973,
                file = "fits/mrkdwn/ndvi/vr/m2_vr")
    
      # No Warnings
      
    # :::::::::::::::::::::
    # M3
    # ::::::::::::::::::::: 
    # --- m2 + effect of hydrogeomorphic zone 

      m3_vr <- brm(
                data = d_v,
                family = Beta,
                formula = meanNDVI ~ 0 + Intercept + reach + yearS + (yearS | site),
                prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                          prior(normal(0, 0.01), class = b),
                          prior(gamma(4, 0.1), class = phi),
                          prior(exponential(1), class = sd),
                          prior(lkj(2), class = cor)),
                chains = 4,
                cores = 4,
                iter = CL,
                warmup = CL/2,
                seed = 1973,
                file = "fits/mrkdwn/ndvi/vr/m3_vr")  

      # No Warnings
      
    # :::::::::::::::::::::
    # M4
    # ::::::::::::::::::::: 
    # --- m3 + yearS x zone interaction

      m4_vr <- brm(
                data = d_v,
                family = Beta,
                formula = meanNDVI ~ 0 + Intercept + reach * yearS + (yearS | site),
                prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                          prior(normal(0, 0.01), class = b),
                          prior(gamma(4, 0.1), class = phi),
                          prior(exponential(1), class = sd),
                          prior(lkj(2), class = cor)),
                chains = 4,
                cores = 4,
                iter = CL,
                warmup = CL/2,
                seed = 1973,
                file = "fits/mrkdwn/ndvi/vr/m4_vr")
      
      # No Warnings


      # --- only the interaction
      m4b_vr <- brm(
                  data = d_v,
                  family = Beta,
                  formula = meanNDVI ~ 0 + Intercept + zone:yearS + (yearS | site),
                  prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                            prior(normal(0, 0.01), class = b),
                            prior(gamma(4, 0.1), class = phi),
                            prior(exponential(1), class = sd),
                            prior(lkj(2), class = cor)),
                  chains = 4,
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/ndvi/vr/m4b_vr")
                
      


  # =======================
  # Diagnostics (See Appendix A)
  # =======================  
      
  # =======================
  # --- Model Comparison
  # =======================    
      
      
      m0_vr  <- add_criterion(m0_vr, c("loo", "waic"))
      # 4 (1.3%) p_waic estimates greater than 0.4. We recommend trying loo instead.  
      
      m1_vr  <- add_criterion(m1_vr, c("loo", "waic"))
      # 4 (1.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_vr  <- add_criterion(m2_vr, c("loo", "waic"))
      # 1: Found 2 observations with a pareto_k > 0.7 in model 'm2_vr'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
      # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m3_vr  <- add_criterion(m3_vr, c("loo", "waic"))
      # 1: Found 4 observations with a pareto_k > 0.7 in model 'm3_vr'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
      # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m4_vr  <- add_criterion(m4_vr, c("loo", "waic"))
      # 1: Found 3 observations with a pareto_k > 0.7 in model 'm4_vr'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
      # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead.  
      
      m4b_vr  <- add_criterion(m4b_vr, c("loo", "waic"))
      # 1: Found 3 observations with a pareto_k > 0.7 in model 'm4b_vr'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
      # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      # All 5 models (M4 & M4b)
      loo_compare(m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, m4b_vr, criterion = "loo") 
      #      elpd_diff se_diff
      # m4b_vr   0.0       0.0  
      # m4_vr    0.0       0.4  
      # m2_vr   -0.1       1.1  
      # m3_vr   -1.0       0.6  
      # m1_vr  -10.8       7.9  
      # m0_vr  -17.1      11.9  
      
      
      # Excluding M4b:
      w_loo_vr <- loo_compare(m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, criterion = "loo") 
      #     elpd_diff se_diff
      # m4_vr   0.0       0.0  
      # m2_vr   0.0       1.1  
      # m3_vr  -0.9       0.7  
      # m1_vr -10.8       8.2  
      # m0_vr -17.0      12.1  
      
      
    # =======================
    # --- Pareto K - Warnings 
    # =======================  
      
      loo::loo(m2_vr) |> 
        loo::pareto_k_ids(threshold = 0.5)    
      # 23 197 271 296
      
      loo::loo(m3_vr) |> 
        loo::pareto_k_ids(threshold = 0.5)    
      # 23 197 271 296
      
      loo::loo(m4_vr) |> 
        loo::pareto_k_ids(threshold = 0.5)    
      # 23 197 271 296
      
      # --- influential points
      inf_pts <- c(23, 197, 271, 296)
      
      d_v[inf_pts,]
      # A tibble: 4 × 6
      # site             id  year yearS meanNDVI zone 
      # <chr>         <dbl> <dbl> <dbl>    <dbl> <chr>
      # 1 Browns Island     1  2021    22    0.188 c    
      # 2 Pillar            9  2021    22    0.140 b    
      # 3 Tennasillahe     12  2021    22    0.139 b    
      # 4 Welch            13  2021    22    0.148 b    
      
    # =====================
    # Posterior predictions (to show inf pts relative to other data and model predictions)
    # =====================
      
      # :::::::::::::::::::
      # m2_vr w/ d_v data
      # :::::::::::::::::::
      
      nd <- crossing(
        site = unique(d_v$site),
        yearS = seq(0, 24)) |> 
        filter(!(site == 'Miller' & yearS == 14) & ! (site == 'Rice' & yearS == 14))
      
      # the original data have two missing site/yearS, which leads to 298 rows, while the above crossing creates the full
      # 12*25 = 300. You cannot bind nd to the fitted model without filtering out those rows above. 
      
      p_d_v <- d_v %>%
                mutate(site = case_when(
                  site == 'Crimms' ~ 'Crims',
                  site == 'Sand Island' ~ 'Sandy',
                  site == 'Browns Island' ~ 'Brown',
                  site == 'Deer Island' ~ 'Lower Deer',
                  site == 'Miller' ~ 'Miller Sands',
                  site == 'Pillar' ~ 'Pillar Rock',
                  TRUE ~ site))
      
      # --- year trends
      m2_v2_post_pred <- fitted(m2_vr, newdata = nd) %>%
                            bind_cols(d_v) %>%
                            mutate(site = case_when(
                              site == 'Crimms' ~ 'Crims',
                              site == 'Sand Island' ~ 'Sandy',
                              site == 'Browns Island' ~ 'Brown',
                              site == 'Deer Island' ~ 'Lower Deer',
                              site == 'Miller' ~ 'Miller Sands',
                              site == 'Pillar' ~ 'Pillar Rock',
                              TRUE ~ site)) %>%
                            ggplot(aes(x = yearS, y = Estimate)) +
                            
                            geom_point(data = p_d_v, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.5) +
                            geom_point(data = p_d_v[inf_pts,], aes(yearS, meanNDVI), color = cbbPalette[6], shape = 1, size = 5, stroke = 1) +
                            geom_ribbon(aes(ymin = Q2.5, ymax = Q97.5), fill = cbbPalette[10],
                                        linewidth = 0, alpha = 1/2) +
                            geom_line() +
                            facet_wrap(~site) +
                            coord_cartesian(ylim = c(0, 0.5)) +
                            xlab("Year (standardized)") +
                            ylab(bquote(bar(NDVI))) +
                            theme(legend.position = 'right',
                                  axis.text.x = element_text(size = 12),
                                  axis.text.y = element_text(size = 12)
                            ) 
      
      
      ggsave(paste0(path,'figs/final/ndvi/m2_vr_post_pred_PSIS_Pts_Circled_300dpi.jpeg'), m2_v2_post_pred, width = 8, height = 8, dpi = 300)
      

# ############################
# V.    Final Models (w/ informed priors & w/out bad data)
# ############################
# Sean corroborated that the satellite images related to the 4 inf_pts had large swaths missing - presumably due to cloud cover.
# These regions are in the lower estuary where the marine layer often creates issues w/ satellite images. These
# data gaps resulted in artificially low values when the NDVI cells were averaged across the entire site.
      
   
  # --- remove spurious values  
  d_v2 <- d_v[-inf_pts,]
      
      
  # =======================
  # Model fits
  # =======================       
     
    # --- Chain length
    CL = 5e3
    # CL = 1e4

    # :::::::::::::::::::::
    # M0
    # ::::::::::::::::::::: 
      
      m0_vr2 <- brm(
                  data = d_v2,
                  family = Beta,
                  formula = meanNDVI ~ 0 + Intercept  + (1 | site),
                  prior = c(prior(normal(-1, 0.5), class = b), 
                            prior(gamma(4, 0.1), class = phi),
                            prior(exponential(1), class = sd)),
                  chains = 4,
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/ndvi/vr2/m0_vr2")
      
      
    # :::::::::::::::::::::
    # M1
    # ::::::::::::::::::::: 
      
      m1_vr2 <- brm(
                  data = d_v2,
                  family = Beta,
                  formula = meanNDVI ~ 0 + Intercept + yearS + (1 | site),
                  prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                            prior(normal(0, 0.01), class = b),
                            prior(gamma(4, 0.1), class = phi),
                            prior(exponential(1), class = sd)),
                  chains = 4,
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/ndvi/vr2/m1_vr2")  
      
      
    # :::::::::::::::::::::
    # M2
    # ::::::::::::::::::::: 
      
      m2_vr2 <- brm(
                  data = d_v2,
                  family = Beta,
                  formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site),
                  prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                            prior(normal(0, 0.01), class = b),
                            prior(gamma(4, 0.1), class = phi),
                            prior(exponential(1), class = sd),
                            prior(lkj(2), class = cor)),
                  chains = 4,
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/ndvi/vr2/m2_vr2")  
      
      
    # :::::::::::::::::::::
    # M3
    # ::::::::::::::::::::: 
      
      m3_vr2 <- brm(
                  data = d_v2,
                  family = Beta,
                  formula = meanNDVI ~ 0 + Intercept + zone + yearS + (yearS | site),
                  prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                            prior(normal(0, 0.01), class = b),
                            prior(gamma(4, 0.1), class = phi),
                            prior(exponential(1), class = sd),
                            prior(lkj(2), class = cor)),
                  chains = 4,
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/ndvi/vr2/m3_vr2")
      
    # :::::::::::::::::::::
    # M4
    # ::::::::::::::::::::: 
      
      m4_vr2 <- brm(
                  data = d_v2,
                  family = Beta,
                  formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site),
                  prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                            prior(normal(0, 0.01), class = b),
                            prior(gamma(4, 0.1), class = phi),
                            prior(exponential(1), class = sd),
                            prior(lkj(2), class = cor)),
                  chains = 4,
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/ndvi/vr2/m4_vr2") 
      
      # --- interaction only
      m4b_vr2 <- brm(
                  data = d_v2,
                  family = Beta,
                  formula = meanNDVI ~ 0 + Intercept + reach:yearS + (yearS | site),
                  prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                            prior(normal(0, 0.01), class = b),
                            prior(gamma(4, 0.1), class = phi),
                            prior(exponential(1), class = sd),
                            prior(lkj(2), class = cor)),
                  chains = 4,
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/ndvi/vr2/m4b_vr2")
      
      
  # =======================
  # Diagnostics (See Appendix A)
  # =======================  
      
  # =======================
  # --- Model Comparison
  # ======================= 
      
      m0_vr2  <- add_criterion(m0_vr2, c("loo", "waic"))
      # 2 (0.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m1_vr2  <- add_criterion(m1_vr2, c("loo", "waic"))
      # 4 (1.4%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_vr2  <- add_criterion(m2_vr2, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m3_vr2  <- add_criterion(m3_vr2, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead.
      
      m4_vr2  <- add_criterion(m4_vr2, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m4b_vr2  <- add_criterion(m4b_vr2, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead.
      
      loo_compare(m0_vr2, m1_vr2, m2_vr2, m3_vr2, m4_vr2, m4b_vr2, criterion = "loo") 
      #          elpd_diff se_diff
      # m4b_vr2   0.0       0.0  
      # m4_vr2   -0.1       0.4  
      # m2_vr2   -0.3       0.6  
      # m3_vr2   -0.3       0.6  
      # m1_vr2  -32.8       8.9  
      # m0_vr2  -55.5      12.6  
      
      # excluding 4b (M4 & M4b)
      m_vr2_loo <- loo_compare(m0_vr2, m1_vr2, m2_vr2, m3_vr2, m4_vr2, criterion = "loo") 
      
      #rownames(m_vr2_loo) <- c('M4', 'M2', 'M3', 'M1', 'M0')
      rownames(m_vr2_loo) <- str_sub(rownames(m_vr2_loo),1,2) %>% toupper()
      
      m_vr2_elpd_diff_pub <- m_vr2_loo[, 1:2] %>% 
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
      
      
      ggsave(paste0(path,'figs/final/ndvi/m_vr2_elpd_diff_pub.jpg'), m_vr2_elpd_diff_pub, width = 3, height = 3, dpi = 300)
      
      
  # ==========================
  # Parameter summaries
  # ==========================       
      
      # very handy:
      # m <- <model>
      # posterior::summarise_draws(m, "mean", "sd",  ~quantile(.x, probs = c(0.025, 0.975)))
      
      
    # :::::::::::::::::::::
    # Slope estimates: yearS (M2-M4)
    # :::::::::::::::::::::  
      
      bind_rows(
        m2_vr2 |>
          as_draws_df() |>
          select(b_yearS) |>
          mutate(model = 'M2'),
        
        m3_vr2 |>
          as_draws_df() |>
          select(b_yearS) |>
          mutate(model = 'M3'),
        
        m4_vr2 |>
          as_draws_df() |>
          select(b_yearS) |>
          mutate(model = 'M4')
      ) |>
        
        ggplot(aes(x = b_yearS, fill = model, color = model)) +
        stat_halfeye(.width = c(.68, .95), p_limits = c(.0001, .9999), alpha = 0.5) +
        scale_color_manual(values = zcols) +
        scale_fill_manual(values = zcols) 
      
    # :::::::::::::::::::::
    # Slope estimates: M2
    # :::::::::::::::::::::
      
      m2_vr2_pop_slope <- m2_vr2 |>
        as_draws_df() |>
        select(b_yearS) |>
        
        ggplot(aes(x = b_yearS)) +
        stat_halfeye(.width = c(.68, .95)) +
        geom_vline(xintercept = 0, linetype = 2) +
        scale_fill_manual(values = cbbPalette[10]) +
        xlab(bquote(Beta[1]~(yearS))) +
        ylab('Density') +
        theme(axis.title = element_text(size = 12),
              axis.text.x = element_text(size = 10),
              axis.text.y = element_text(size = 10)
        ) 
      
      ggsave(paste0(path,'figs/final/ndvi/m2_vr2_pop_slope.jpg'), m2_vr2_pop_slope, width = 3, height = 3, dpi = 300)
      
      # -- values for text
      broom.mixed::tidy(m2_vr2, conf.level = c(0.95))
      # A tibble: 5 × 8
      # effect   component group term                   estimate std.error conf.low conf.high
      # <chr>    <chr>     <chr> <chr>                     <dbl>     <dbl>    <dbl>     <dbl>
      # 1 fixed    cond      NA    (Intercept)            -1.21      0.164   -1.52     -0.878  
      # 2 fixed    cond      NA    yearS                   0.00889   0.00370  0.00120   0.0159 
      # 3 ran_pars cond      site  sd__(Intercept)         0.594     0.132    0.395     0.899  
      # 4 ran_pars cond      site  sd__yearS               0.0130    0.00345  0.00778   0.0215 
      # 5 ran_pars cond      site  cor__(Intercept).yearS -0.522     0.220   -0.851    -0.00713
      
    # :::::::::::::::::::::
    # Slope estimates: yearS x zone (M4b)
    # :::::::::::::::::::::
      
      get_variables(m4b_vr2)
      
      m4b_vr2_slope_x_zone <- m4b_vr2 |>
        as_draws_df() |>
        select(starts_with("b_reach")) |>
        rename(
          B = `b_reachb:yearS`,
          C = `b_reachc:yearS`,
          D = `b_reachd:yearS`,
          E = `b_reache:yearS`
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
      
      ggsave(paste0(path,'figs/final/ndvi/m4b_vr2_slope_x_zone.jpg'), m4b_vr2_slope_x_zone, width = 3, height = 3.0, dpi = 250)
    
      
    # :::::::::::::::::::::
    # Random effects (M2: slope-intercept cor) 
    # :::::::::::::::::::::
      
      
      m2_vr2_slope_Intercept_cor_sigmas_points <- m2_vr2 |>
                                                      spread_draws(r_site[group,term]) |>
                                                      summarise_draws() |>
                                                      select(-c(variable, median, sd, mad, rhat, ess_bulk, ess_tail)) |>
                                                      pivot_wider(
                                                        names_from = c(term),
                                                        values_from = c(mean, q5, q95)) |>
                                                      rename(site = group) |>
                                                      mutate(site = str_replace(site, "[.]", " ")) |>
                                                      # --- post-analysis corrections in site names
                                                      mutate(site = case_when(
                                                        site == 'Crimms' ~ 'Crims',
                                                        site == 'Sand Island' ~ 'Sandy',
                                                        site == 'Browns Island' ~ 'Brown',
                                                        site == 'Deer Island' ~ 'Lower Deer',
                                                        site == 'Miller' ~ 'Miller Sands',
                                                        site == 'Pillar' ~ 'Pillar Rock',
                                                        TRUE ~ site)) %>%
                                                      
                                                      ggplot(aes(x = mean_Intercept, y = mean_yearS, color = site)) +
                                                      geom_point(size = 3, position = position_dodge2(width = -.1)) +
                                                      geom_errorbar(aes(ymin = q5_yearS, ymax = q95_yearS), linewidth = 1) +
                                                      geom_errorbarh(aes(xmin = q5_Intercept, xmax = q95_Intercept), linewidth = 1) +
                                                      geom_smooth(method = 'lm', linetype = 'dashed') +
                                                      ggsci::scale_color_d3(palette = "category20", alpha = 0.75) +
                                                      xlab('Intercepts') +
                                                      ylab('Slopes') +
                                                      theme(legend.position = 'right',
                                                            axis.title = element_text(size = 12),
                                                            axis.text.x = element_text(size = 10),
                                                            axis.text.y = element_text(size = 10, face = 'bold')
                                                      )  
      
      ggsave(paste0(path,'figs/final/ndvi/m2_vr2_slope_Intercept_cor_sigmas_points.jpg'), m2_vr2_slope_Intercept_cor_sigmas_points, width = 4.0, height = 3.0, dpi = 250)
      
      # --------------------------------
      # M2 correlation slopes-intercepts 
      # --------------------------------
      
      
      m2_vr2_ree <- bind_rows(
        
        ranef(m2_vr2)$site[,,'Intercept'] |>
          as_tibble() |>
          mutate(
            parameter = 'Intercept',
            site = rownames(ranef(m2_vr2)$site[,,'Intercept'])
          ),
        
        ranef(m2_vr2)$site[,,'yearS'] |>
          as_tibble() |>
          mutate(
            parameter = 'yearS',
            site = rownames(ranef(m2_vr2)$site[,,'yearS'])
          ))
      
      cor(m2_vr2_ree[m2_vr2_ree$parameter == 'Intercept',]$Estimate,
          m2_vr2_ree[m2_vr2_ree$parameter == 'yearS',]$Estimate)  
      # -0.7007354
      
    # :::::::::::::::::::::
    # M2 Intercept estimates (for SM)
    # :::::::::::::::::::::
      
      # ---  Slope estimates across: m2 vs m3: yearS 
      m2_vr2_pop_intercepts_x_site <- m2_vr2 |>
                                            spread_draws(b_Intercept, r_site[site,term]) |>
                                            filter(term == 'Intercept') |>
                                            # add the grand mean to the group-specific deviations
                                            mutate(mu = b_Intercept + r_site) |>
                                              # --- post-analysis corrections in site names
                                              mutate(site = case_when(
                                                site == 'Crimms' ~ 'Crims',
                                                site == 'Sand.Island' ~ 'Sandy',
                                                site == 'Browns.Island' ~ 'Brown',
                                                site == 'Deer.Island' ~ 'Lower Deer',
                                                site == 'Miller' ~ 'Miller Sands',
                                                site == 'Pillar' ~ 'Pillar Rock',
                                                TRUE ~ site)) %>%
                                            
                                            ggplot(aes(x = mu, y = reorder(site, mu))) +
                                            stat_halfeye(.width = c(.68, .95)) +
                                            geom_vline(xintercept = fixef(m2_vr2)[1, 1], color = "#000000", size = 1) +
                                            geom_vline(xintercept = fixef(m2_vr2)[1, 3:4], color = "#000000", linetype = 2) +
                                            scale_fill_manual(values = cbbPalette[10]) +
                                            xlab(bquote(alpha)) +
                                            ylab('Site') +
                                            theme(axis.title = element_text(size = 12),
                                                  axis.text.x = element_text(size = 10),
                                                  axis.text.y = element_text(size = 10)
                                            ) 
      
      ggsave(paste0(path,'figs/final/ndvi/m2_vr2_pop_intercepts_x_site.jpg'), m2_vr2_pop_intercepts_x_site, width = 6, height = 6, dpi = 300)
      
      
  # =====================
  # Posterior predictions
  # =====================

    
    # :::::::::::::::::::
    # year X zone trends
    # :::::::::::::::::::

      # This is admittedly tricky on different fronts.
    
      # patch until I rerun everything. reviewers wanted reaches to be capitalized
      d_v2_p <- d_v2 %>%
        mutate(reach = toupper(reach))
      
      sites_b <- d_v2 |> filter(reach == 'b') |> pull(site) |> unique()
      sites_c <- d_v2 |> filter(reach == 'c') |> pull(site) |> unique()
      sites_d <- d_v2 |> filter(reach == 'd') |> pull(site) |> unique()
      sites_e <- d_v2 |> filter(reach == 'e') |> pull(site) |> unique()

      d_v2_x_s <- crossing(
        # zone = unique(dz3$zone),
        site = unique(d_v2$site),
        yearS = seq(0, 24),
      ) |>
        mutate(
          reach = case_when(
            site %in%  sites_b ~'b',
            site %in%  sites_c ~'c',
            site %in%  sites_d ~'d',
            site %in%  sites_e ~'e')
        ) |> 
        filter(
          !(site == 'Miller' & yearS == 14) & 
            !(site == 'Rice' & yearS == 14) & 
            !(site == 'Browns Island' & yearS == 22) & 
            !(site == 'Pillar' & yearS == 22) & 
            !(site == 'Tennasillahe' & yearS == 22) & 
            !(site == 'Welch' & yearS == 22))


# the original data have two missing site/yearS, which leads to 298 rows, while the above crossing creates the full
# 12*25 = 300. I cannot bind nd to the fitted model without filtering out those rows above. See Appendix A. Then,
# I have to remove those 4 influential pts that stemmed from the images w/ bad satellite coverage (d_v[inf_pts,]).

      
      
      
    get_variables(m4b_vr2)
  
    m4b_vr2_fit <- fitted(m4b_vr2, newdata = d_v2_x_s) |>
                    bind_cols(d_v2)

    m4b_vr2_fit_post_pred <- m4b_vr2_fit %>%
                                mutate(
                                  reach = toupper(reach)
                                ) %>%
      
      ggplot(aes(x = yearS, y = Estimate, group = site, color = reach, fill = reach)) +
      geom_point(data = d_v2_p, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.25) +
      geom_ribbon(aes(ymin = Q2.5, ymax = Q97.5), linewidth = 0, alpha = 0.5) + #fill = cbbPalette[9]
      
      geom_line(linewidth = 0.5) +
      scale_fill_manual(values = zcols, name = 'Reach') +
      scale_color_manual(values = zcols, name = 'Reach') +
      facet_grid(~reach, space = 'free') +
      coord_cartesian(ylim = c(0, 0.5)) +
      xlab("Year (standardized)") +
      #ylab(bquote(bar(NDVI))) +
      ylab("NDVI") +
      theme(legend.position = 'top',
            axis.title = element_text(size = 12),
            axis.text.x = element_text(size = 10),
            axis.text.y = element_text(size = 10, face = 'bold')
      )  


      ggsave(paste0(path,'figs/final/ndvi/m4b_vr2_fit_post_pred_LegTop_300dpi.tiff'),m4b_vr2_fit_post_pred, width = 8, height = 3, dpi = 300)




# ############################
# Appendix A. Model Diagnostics
# ############################
      
  # :::::::::::::::::
  # Convergence
  # :::::::::::::::::
      
      fit <- m4_vr2   # m0_v0, m1_v0, m2_v0, m3_v0, m4_v0, m4b_v0
                          # m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, m4b_vr
                          # m0_vr2, m1_vr2, m2_vr2, m3_vr2, m4_vr2, m4b_vr2
                          # m2_vr2_ar1. m2_vr2_ar2, m2_vr2_ar3, m2_vr2_ar4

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
      
      # --- pairs plot
      mcmc_plot(fit, type = "pairs")
      
      mcmc_acf(fit, pars = 'b_yearS', type = "acf")
      
      d <- mcmc_acf(fit, pars = c('b_yearS'))
      
      d$data$Chain <- factor(d$data$Chain)
      
      ggplot(d$data, aes(Lag, AC, color = Chain, fill = Chain)) + 
        geom_smooth(alpha = 0.25) + 
        coord_cartesian(xlim = c(0,10), ylim = c(-0.1, 1)) + 
        geom_hline(yintercept = 0, linetype = 'dashed') +
        see::scale_fill_social() +
        see::scale_color_social() +
        scale_x_continuous(breaks = scales::breaks_pretty()) +
        ylab('ACF')
      
      
      
      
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
      
      
  

# ############################
# Appendix B. AR evaluations     
# ############################



    # =======================
    # Top models fits M3 & M2
    # =======================
    
    # :::::::::::::::::
    # M2 AR1..4 fits 
    # ::::::::::::::::: 
    # The acf plots in the diagnostics for the top 2 parsimonious models (),
    # suggest exploring up to ar 4. As none of these were ranked as more informative by 
    # the delta ELPD, I only included 1-3 in the paper.

      # Note - need to add the <init = '0'> condition, otherwise the model fails to run due to poor initial values.
      # idea from: https://discourse.mc-stan.org/t/using-autoregressive-model-brms-with-logit-link-and-beta-distribution/32442
      
      
      # --- Chain length
      CL = 5e3
      # CL = 1e4


      m2_vr2_ar1 <- brm(
                      data = d_v2,
                      family = Beta,
                      formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site) + ar(time = yearS, gr = site, p=1),
                      prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept),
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
                      file = "fits/mrkdwn/ndvi/ar/m2_vr2_ar1")
      
      # No Warnings
      
      m2_vr2_ar2 <- brm(
                      data = d_v2,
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
                      file = "fits/mrkdwn/ndvi/ar/m2_vr2_ar2")
      # No Warnings
      
      m2_vr2_ar3 <- brm(
                      data = d_v2,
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
                      file = "fits/mrkdwn/ndvi/ar/m2_vr2_ar3")
      

      m2_vr2_ar4 <- brm(
                      data = d_v2,
                      family = Beta,
                      formula = meanNDVI ~ 0 + Intercept + yearS + (yearS | site) + ar(time = yearS, gr = site, p=4),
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
                      file = "fits/mrkdwn/ndvi/ar/m2_vr2_ar4")
      


    # :::::::::::::::::
    # M2 AR1..4 Model Comps
    # ::::::::::::::::: 

      m2_vr2_ar1  <- add_criterion(m2_vr2_ar1, c("loo", "waic"))
      # 15 (5.1%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_vr2_ar2  <- add_criterion(m2_vr2_ar2, c("loo", "waic"))
      # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_vr2_ar3  <- add_criterion(m2_vr2_ar3, c("loo", "waic"))
      # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_vr2_ar4  <- add_criterion(m2_vr2_ar4, c("loo", "waic"))
      # 1: Found 1 observations with a pareto_k > 0.7 in model 'm2_vr2_ar4'. 
      #   We recommend to set 'moment_match = TRUE' in order to perform moment matching for 
      #   problematic observations.
      # 
      # 2: 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 


      m2_vr2_ar1..4 <- loo_compare(m2_vr2, m2_vr2_ar1, m2_vr2_ar2, m2_vr2_ar3, m2_vr2_ar4, criterion = "loo") 


      loo_compare(m2_vr2, m2_vr2_ar1, m2_vr2_ar2, m2_vr2_ar3, criterion = "loo") 


      m2_vr2_ar1..4[, 1:2] %>% 
        data.frame() %>% 
        rownames_to_column("model") %>% 
        mutate(model = fct_reorder(model, elpd_diff, .desc = T)) %>% 
        
        ggplot(aes(x = elpd_diff, y = model, 
                   xmin = elpd_diff - se_diff, 
                   xmax = elpd_diff + se_diff)) +
        geom_pointrange(shape = 19) +
        ylab('Models') +
        xlab(bquote(Delta~ELPD))


    # :::::::::::::::::
    # M4 AR1..3 fits
    # ::::::::::::::::: 


      m4_vr2_ar1 <- brm(
                      data = d_v2,
                      family = Beta,
                      formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site) + ar(time = yearS, gr = site, p=1),
                      prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                                prior(normal(0, 0.01), class = b),
                                prior(gamma(4, 0.1), class = phi),
                                prior(exponential(1), class = sd),
                                prior(lkj(2), class = cor)),
                      init = '0',
                      chains = 4,
                      cores = 4,
                      iter = CL,
                      warmup = CL/2,
                      seed = 1973,
                      file = "fits/mrkdwn/ndvi/ar/m4_vr2_ar1") 
      

      m4_vr2_ar2 <- brm(
                      data = d_v2,
                      family = Beta,
                      formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site) + ar(time = yearS, gr = site, p=2),
                      prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                                prior(normal(0, 0.01), class = b),
                                prior(gamma(4, 0.1), class = phi),
                                prior(exponential(1), class = sd),
                                prior(lkj(2), class = cor)),
                      init = '0',
                      chains = 4,
                      cores = 4,
                      iter = CL,
                      warmup = CL/2,
                      seed = 1973,
                      file = "fits/mrkdwn/ndvi/ar/m4_vr2_ar2") 


      m4_vr2_ar3 <- brm(
                      data = d_v2,
                      family = Beta,
                      formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site) + ar(time = yearS, gr = site, p=3),
                      prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                                prior(normal(0, 0.01), class = b),
                                prior(gamma(4, 0.1), class = phi),
                                prior(exponential(1), class = sd),
                                prior(lkj(2), class = cor)),
                      init = '0',
                      chains = 4,
                      cores = 4,
                      iter = CL,
                      warmup = CL/2,
                      seed = 1973,
                      file = "fits/mrkdwn/ndvi/ar/m4_vr2_ar3") 


      m4_vr2_ar4 <- brm(
                      data = d_v2,
                      family = Beta,
                      formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site) + ar(time = yearS, gr = site, p=4),
                      prior = c(prior(normal(-1, 0.5), class = b, coef = Intercept), 
                                prior(normal(0, 0.01), class = b),
                                prior(gamma(4, 0.1), class = phi),
                                prior(exponential(1), class = sd),
                                prior(lkj(2), class = cor)),
                      init = '0',
                      chains = 4,
                      cores = 4,
                      iter = CL,
                      warmup = CL/2,
                      seed = 1973,
                      file = "fits/mrkdwn/ndvi/ar/m4_vr2_ar4") 


    # :::::::::::::::::
    # M4 AR1..4 Model Comps
    # ::::::::::::::::: 

      m4_vr2_ar1  <- add_criterion(m4_vr2_ar1, c("loo", "waic"))
      # 15 (5.1%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m4_vr2_ar2  <- add_criterion(m4_vr2_ar2, c("loo", "waic"))
      # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m4_vr2_ar3  <- add_criterion(m4_vr2_ar3, c("loo", "waic"))
      # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m4_vr2_ar4  <- add_criterion(m4_vr2_ar4, c("loo", "waic"))
     

      loo_compare(m4_vr2, m4_vr2_ar1, m4_vr2_ar2, m4_vr2_ar3, m4_vr2_ar4, criterion = "loo") 





