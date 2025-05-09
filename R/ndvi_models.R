# ############################
# Notes
# ############################

# In the final models, I adopted the y ~ 1 + var1 + ... syntax over using ~ y ~ 0 + Intercept + var1 + ...
# syntax. I went with the latter because zero has value in my continuous variable is years, which is
# recoded as the yearS. However, the notation may be confusing and is brms
# specific, so I compared both approaches. See Appendix G. There were no substantive differences. Model fits
# were both fine, minor differences in ranking (but top three remained indistinguishable from one another), and the
# population slope estimate remained veeery similar. Keeping original approach.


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

#WorkSpace = 'BUDM_Isl_NDVI_Models_5_1_25.RData' 
WorkSpace = 'BUDM_Isl_NDVI_Models_final.RData' 

# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  


# ############################
# Appendices
# ############################

# Appendix A. Data import & edits
# Appendix B. Initial models (w/ default priors)
# Appendix C. Prior predictive simulations
# Appendix D. Initial models (w/ restrictive priors; dvr)
# Appendix E. AR-1..3 evaluation 
# Appendix F. ~ 1 + ... vs 0 + Intercept + ... 


  # ############################
  # Data
  # ############################


    d_v <- read_tsv(paste0(path, '../data/ndvi/ndvi_time_x_HGzone_data.tsv'))
    
    
    d_v |>
      ggplot(aes(yearS, meanNDVI, col = site)) +
      geom_point() +
      geom_smooth(method = "lm", se=FALSE, lwd = 1) +
      geom_smooth(data = d_vi, aes(x=yearS, y=meanNDVI), method = "lm", color = 'black', linetype = 'dashed', se=FALSE) +
      scale_color_manual(values = cbbPalette) +
      facet_wrap(~site)
    
    
    # --- global mean
    coef(lm(meanNDVI ~ yearS, data = d_v))
    # (Intercept)       yearS 
    # 0.234995523 0.001326653 
    
    mean(d_v$meanNDVI)
    # 0.2508976
    sd(d_v$meanNDVI)
    # 0.07592556

    # ::::::::::::::::::::::::::
    # Exploration
    # ::::::::::::::::::::::::::
      # --- of the (b) zone sites, which has the strongest trend
      d_v |> 
        filter(zone == 'b') |> 
        group_by(site) |>
        summarise(min = min(meanNDVI),
                  max = max(meanNDVI)) |>
        arrange(max)
      
      
      d_v |> group_by(zone, site) |>
        distinct(site) |>
        arrange(zone)

  # ############################
  # Final Models
  # ############################

  # Influential points identified using Pareto k warnings (0.5 threshold). These points are notably outside the typical 
  # range of variability. Image checks verified poor satellite coverage over those ROIs in that year. In this section I
  # report the final models fit to the data lacking these offending points. See appendix B. and D for the initial model
  # fits using uninformed and restrictive priors, respectively, and the relevant pareto-k warnings.

 
    # =======================
    # Vegetation data
    # ======================= 

      d_v2 <- d_v[-inf_pts,] # See Appendix D
      
      d_v2
      # A tibble: 294 × 6
      # site             id  year yearS meanNDVI zone 
      # <chr>         <dbl> <dbl> <dbl>    <dbl> <chr>
      # 1 Browns Island     1  1999     0    0.253 c    
      # 2 Browns Island     1  2000     1    0.260 c    
      # 3 ...
      
      d_v2 |> group_by(zone, site) |> distinct(site) |> arrange(zone)
      # A tibble: 12 × 2
      # Groups:   zone, site [12]
      # zone  site         
      # <chr> <chr>        
      # 1 b     Miller       
      # 2 b     Pillar       
      # 3 b     Rice         
      # 4 b     Tennasillahe 
      # 5 b     Welch        
      # 6 c     Browns Island
      # 7 c     Crimms       
      # 8 c     Lord         
      # 9 d     Cottonwood   
      # 10 d     Howard       
      # 11 e     Deer Island  
      # 12 e     Sand Island  
      
      summary(d_v2)
      # site                 id              year          yearS          meanNDVI           zone          
      # Length:294          Min.   : 1.000   Min.   :1999   Min.   : 0.00   Min.   :0.04435   Length:294        
      # Class :character    1st Qu.: 3.250   1st Qu.:2005   1st Qu.: 6.00   1st Qu.:0.21531   Class :character  
      # Mode  :character    Median : 7.000   Median :2011   Median :12.00   Median :0.25465   Mode  :character  
      #                     Mean   : 7.133   Mean   :2011   Mean   :11.85   Mean   :0.25222                     
      #                     3rd Qu.:10.000   3rd Qu.:2017   3rd Qu.:18.00   3rd Qu.:0.30952                     
      #                     Max.   :13.000   Max.   :2023   Max.   :24.00   Max.   :0.38407                

    # =======================
    # Fits
    # =======================   
    # The 'i' suffix was to remind myself that I compared two ways of modeling the intercept: 
    # regular way: Y ~ 1 ... predictors or simply Y ~ predictors. 
    #   - With this approach brms automatically centers the predictors, but yearS of zero has meaning. Then again, centering
    #     shouldn't necessarily take away from that.
    # non-centered: Y ~ 0 + Intercept - models w/ this notation have the 'i' suffix
      
      # --- Chain length
      CL = 1e4
      
      # :::::::::::::::::::::
      # M0
      # ::::::::::::::::::::: 
      
        m0_vr2i <- brm(
          data = d_v2,
          family = Beta,
          formula = meanNDVI ~ 0 + Intercept  + (1 | site),
          prior = c(prior(normal(-1, 0.5), class = b), # I can't seem to have two class = sd ... why?
                    prior(gamma(4, 0.1), class = phi),
                    prior(exponential(1), class = sd)),
          chains = 4,
          cores = 4,
          iter = CL,
          warmup = CL/2,
          seed = 1973,
          file = "fits/ndvi/vr/m0_vr2i")
      
      # No Warnings
      
      # :::::::::::::::::::::
      # M1
      # ::::::::::::::::::::: 
      
        m1_vr2i <- brm(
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
          file = "fits/ndvi/vr/m1_vr2i"
        )  
      
      # No Warnings
      # :::::::::::::::::::::
      # M2
      # ::::::::::::::::::::: 
      
        m2_vr2i <- brm(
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
          file = "fits/ndvi/vr/m2_vr2i")  
      
      # No Warnings
      
      # :::::::::::::::::::::
      # M3
      # ::::::::::::::::::::: 
      
        m3_vr2i <- brm(
          data = d_v2,
          family = Beta,
          formula = meanNDVI ~ 0 + Intercept + yearS + zone + (yearS | site),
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
          file = "fits/ndvi/vr/m3_vr2i")
      
      # No Warnings
      
      # :::::::::::::::::::::
      # M4
      # ::::::::::::::::::::: 
      
        m4_vr2i <- brm(
          data = d_v2,
          family = Beta,
          formula = meanNDVI ~ 0 + Intercept + yearS * zone + (yearS | site),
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
          file = "fits/ndvi/vr/m4_vr2i") 
      
      # No Warnings 
      
      # --- interaction only  (for plotting each zone:slope). While this omits the effect of zone alone, the Delta ELPD comparisons
      #     show that there's no predictive difference between m4 and m4b.
        
        m4b_vr2i <- brm(
          data = d_v2,
          family = Beta,
          formula = meanNDVI ~ 0 + Intercept + yearS:zone + (yearS | site),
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
          file = "fits/ndvi/vr/m4b_vr2i")
        
        # No Warnings

  # =======================
  # Diagnostics
  # =======================  
  
    # :::::::::::::::::
    # Convergence
    # :::::::::::::::::

      fit <- m4_vr2i # m0_vr2i, m1_vr2i, m2_vr2i, m3_vr2i, m4_vr2i, m4b_vr2i
      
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
      
      d <- mcmc_acf(fit, pars = c('b_yearS'))
      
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

    m0_vr2i  <- add_criterion(m0_vr2i, c("loo", "waic"))
    # 2 (0.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m1_vr2i  <- add_criterion(m1_vr2i, c("loo", "waic"))
    # 4 (1.4%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m2_vr2i  <- add_criterion(m2_vr2i, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m3_vr2i  <- add_criterion(m3_vr2i, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead.
    
    m4_vr2i  <- add_criterion(m4_vr2i, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m4b_vr2i  <- add_criterion(m4b_vr2i, c("loo", "waic"))
    # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 


    # All 5 models (M4 & M4b)
    loo_compare(m0_vr2i, m1_vr2i, m2_vr2i, m3_vr2i, m4_vr2i, m4b_vr2i, criterion = "loo") 
    #        elpd_diff se_diff
    # m4b_vr2i   0.0       0.0  
    # m4_vr2i   -0.1       0.4  
    # m2_vr2i   -0.3       0.6  
    # m3_vr2i   -0.4       0.6  
    # m1_vr2i  -32.8       8.9  
    # m0_vr2i  -55.5      12.6  
  
    # excluding 4b (M4 & M4b)
    m_vr2i_loo <- loo_compare(m0_vr2i, m1_vr2i, m2_vr2i, m3_vr2i, m4_vr2i, criterion = "loo") 
    #       elpd_diff se_diff
    # m4_vr2i   0.0       0.0  
    # m2_vr2i  -0.2       0.4  
    # m3_vr2i  -0.2       0.4  
    # m1_vr2i -32.7       8.8  
    # m0_vr2i -55.6      12.6  
  
    rownames(m_vr2i_loo) <- c('M4', 'M2', 'M3', 'M1', 'M0')
    
    
    m_vr2i_elpd_diff_pub <- m_vr2i_loo[, 1:2] %>% 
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
  
  
    ggsave(paste0(path,'figs/final/m_vr2i_elpd_diff_pub.jpg'), m_vr2i_elpd_diff_pub, width = 3, height = 3, dpi = 300)
  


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
        m2_vr2i |>
          as_draws_df() |>
          select(b_yearS) |>
          mutate(model = 'M2'),
        
        m3_vr2i |>
          as_draws_df() |>
          select(b_yearS) |>
          mutate(model = 'M3'),
        
        m4_vr2i |>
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

      m2_vr2i_pop_slope <- m2_vr2i |>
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
      
      ggsave(paste0(path,'figs/final/ndvi/m2_vr2i_pop_slope.jpg'), m2_vr2i_pop_slope, width = 3, height = 3, dpi = 300)


    # :::::::::::::::::::::
    # Slope estimates: yearS x zone (M4b)
    # :::::::::::::::::::::
  
      get_variables(m4b_vr2i)
      
      m4b_vr2i_slope_x_zone <- m4b_vr2i |>
        as_draws_df() |>
        select(starts_with("b_yearS")) |>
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
      
      ggsave(paste0(path,'figs/final/m4b_vr2i_slope_x_zone.jpg'), m4b_vr2i_slope_x_zone, width = 3, height = 3.0, dpi = 250)
  


  # :::::::::::::::::::::
  # Random effects (M2: slope-intercept cor) 
  # :::::::::::::::::::::


    m2_vr2i_slope_Intercept_cor_sigmas_points <- m2_vr2i |>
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
    
    ggsave(paste0(path,'figs/final/m2_vr2i_slope_Intercept_cor_sigmas_points.jpg'), m2_vr2i_slope_Intercept_cor_sigmas_points, width = 4.0, height = 3.0, dpi = 250)

      # --------------------------------
      # M2 correlation slopes-intercepts 
      # --------------------------------
    
    
        m2_vr2i_ree <- bind_rows(
          
          ranef(m2_vr2i)$site[,,'Intercept'] |>
            as_tibble() |>
            mutate(
              parameter = 'Intercept',
              site = rownames(ranef(m2_vr2i)$site[,,'Intercept'])
            ),
          
          ranef(m2_vr2i)$site[,,'yearS'] |>
            as_tibble() |>
            mutate(
              parameter = 'yearS',
              site = rownames(ranef(m2_vr2i)$site[,,'yearS'])
            ))
        
        cor(m2_vr2i_ree[m2_vr2i_ree$parameter == 'Intercept',]$Estimate,
            m2_vr2i_ree[m2_vr2i_ree$parameter == 'yearS',]$Estimate)  
        # -0.7007354
    
    # :::::::::::::::::::::
    # M2 Intercept estimates (for SM)
    # :::::::::::::::::::::

      # ---  Slope estimates across: m2 vs m3: yearS 
      m2_vr2i_pop_intercepts_x_site <- m2_vr2i |>
        spread_draws(b_Intercept, r_site[site,term]) |>
        filter(term == 'Intercept') |>
        # add the grand mean to the group-specific deviations
        mutate(mu = b_Intercept + r_site) |>
        
        ggplot(aes(x = mu, y = reorder(site, mu))) +
        stat_halfeye(.width = c(.68, .95)) +
        geom_vline(xintercept = fixef(m2_vr2i)[1, 1], color = "#000000", size = 1) +
        geom_vline(xintercept = fixef(m2_vr2i)[1, 3:4], color = "#000000", linetype = 2) +
        scale_fill_manual(values = cbbPalette[10]) +
        xlab(bquote(alpha)) +
        ylab('Site') +
        theme(axis.title = element_text(size = 12),
              axis.text.x = element_text(size = 10),
              axis.text.y = element_text(size = 10)
        ) 
      
      ggsave(paste0(path,'figs/final/ndvi/m2_vr2i_pop_intercepts_x_site.jpg'), m2_vr2i_pop_intercepts_x_site, width = 6, height = 6, dpi = 300)


  # =====================
  # Posterior predictions
  # =====================


    # :::::::::::::::::::
    # year X zone trends
    # :::::::::::::::::::

      # This is admittedly tricky on different fronts.
      
      sites_b <- d_v2 |> filter(zone == 'b') |> pull(site) |> unique()
      sites_c <- d_v2 |> filter(zone == 'c') |> pull(site) |> unique()
      sites_d <- d_v2 |> filter(zone == 'd') |> pull(site) |> unique()
      sites_e <- d_v2 |> filter(zone == 'e') |> pull(site) |> unique()

      d_v2_x_s <- crossing(
        # zone = unique(dz3$zone),
        site = unique(d_v2$site),
        yearS = seq(0, 24),
      ) |>
        mutate(
          zone = case_when(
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



  
    m4b_vr2i_fit <- fitted(m4b_vr2i, newdata = d_v2_x_s) |>
      bind_cols(d_v2)

    m4b_vr2i_fit_post_pred <- m4b_vr2i_fit |>
      
      ggplot(aes(x = yearS, y = Estimate, group = site, color = zone, fill = zone)) +
      geom_point(data = d_v2, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.25) +
      geom_ribbon(aes(ymin = Q2.5, ymax = Q97.5), linewidth = 0, alpha = 0.5) + #fill = cbbPalette[9]
      
      geom_line(linewidth = 0.5) +
      scale_fill_manual(values = zcols, name = 'Reaches') +
      scale_color_manual(values = zcols, name = 'Reaches') +
      facet_grid(~zone, space = 'free') +
      coord_cartesian(ylim = c(0, 0.5)) +
      xlab("Year (standardized)") +
      ylab(bquote(bar(NDVI))) +
      theme(legend.position = 'top',
            axis.title = element_text(size = 12),
            axis.text.x = element_text(size = 10),
            axis.text.y = element_text(size = 10, face = 'bold')
      )  


      ggsave(paste0(path,'figs/final/ndvi/m4b_vr2i_fit_post_pred_LegTop_300dpi.tiff'),m4b_vr2i_fit_post_pred, width = 8, height = 3, dpi = 300)


        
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
    # A tibble: 14 × 2
    # site             zone 
    # <chr>            <chr>
    # 1 West Sand Island a    
    # 2 Miller           b    
    # 3 Pillar           b    
    # 4 Rice             b    
    # 5 Tennasillahe     b    
    # 6 Welch            b    
    # 7 Browns Island    c    
    # 8 Crimms           c    
    # 9 Lord             c    
    # 10 Cottonwood       d    
    # 11 Howard           d    
    # 12 Deer Island      e    
    # 13 Sand Island      e    
    # 14 Gateway          f    
    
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
    # 0.2431799138 0.0007255236
    
    mean(dz$meanNDVI)
    # 0.2518
    sd(dz$meanNDVI)
    # 0.07322623
    
    dz |> group_by(zone, site) |> distinct(site) |> arrange(zone)
    # A tibble: 14 × 2
    # Groups:   zone, site [14]
    #   zone  site            
    # <chr> <chr>           
    # 1 a     West Sand Island
    # 2 b     Miller          
    # 3 b     Pillar          
    # 4 b     Rice            
    # 5 b     Tennasillahe    
    # 6 b     Welch           
    # 7 c     Browns Island   
    # 8 c     Crimms          
    # 9 c     Lord            
    # 10 d     Cottonwood      
    # 11 d     Howard          
    # 12 e     Deer Island     
    # 13 e     Sand Island     
    # 14 f     Gateway         
    
    
    # --- dropping zones (a & f) - only 1 site in each of these 
    dz2 <- dz |> filter(!zone %in% c('a','f'))
    
    
    
    # --- Missing 2 years of data (1 @ Rice & 1 @ Miller)
    table(dz2[,c('site','yearS')])
    
    dz2 |> filter(site == 'Miller') |> print(n = 24)
    dz2 |> filter(site == 'Rice') |> print(n = 24)
    
    
    # tmp1 <- tibble(site = 'Miller', id = 8, year = 2013, yearS = 14, meanNDVI = NA, zone = 'b')
    # tmp2 <- tibble(site = 'Rice', id = 10, year = 2013, yearS = 14, meanNDVI = NA, zone = 'b')
    # 
    # dz3 <- bind_rows(dz2, tmp1, tmp2) |>
    #         arrange(zone, site, year)

  # =======================
  # Export model-ready dataset
  # ======================= 

    write_tsv(dz2, paste0(path, '../data/ndvi/ndvi_time_x_HGzone_data.tsv'))



    rm(dz, dz2, dz3)







# ############################
# Appendix B. Initial models (w/ default priors)
# ############################

  # =======================
  # Data
  # =======================   

    d_v <- read_tsv(paste0(path, '../data/ndvi/ndvi_time_x_HGzone_data.tsv'))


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
          data = d_v,
          family = Beta,
          formula = meanNDVI ~ 0 + Intercept + (1 | site),
          chains = 4,
          cores = 4,
          iter = CL,
          warmup = CL/2,
          seed = 1973,
          file = "fits/ndvi/v0/m0_v0"
        )
        # No Warning messages
        
      # :::::::::::::::::::::
      # M1
      # :::::::::::::::::::::
      
        m1_v0 <- brm(
          data = d_v,
          family = Beta,
          formula = meanNDVI ~ yearS + (1 | site),
          chains = 4,
          cores = 4,
          iter = CL,
          warmup = CL/2,
          seed = 1973,
          file = "fits/ndvi/v0/m1_v0"
        )
        # No Warning messages
    
      # :::::::::::::::::::::
      # M2
      # :::::::::::::::::::::
      # --- varying slopes and intercepts across sites
    
        m2_v0 <- brm(
          data = d_v,
          family = Beta,
          formula = meanNDVI ~ yearS + (yearS | site),
          chains = 4,
          cores = 4,
          iter = CL,
          warmup = CL/2,
          seed = 1973,
          file = "fits/ndvi/v0/m2_v0"
        )
    
    # No Warning messages
    
      # :::::::::::::::::::::
      # M3
      # :::::::::::::::::::::
    
        # --- + effect of hydrogeomorphic zone + varying slopes and intercepts across sites
        m3_v0 <- brm(
          data = d_v,
          family = Beta,
          formula = meanNDVI ~ yearS + zone + (yearS | site),
          chains = 4,
          cores = 4,
          iter = CL,
          warmup = CL/2,
          seed = 1973,
          file = "fits/ndvi/v0/m3_v0"
        )
        # No warnings
    
      # :::::::::::::::::::::
      # M4
      # :::::::::::::::::::::
      
        m4_v0 <- brm(
          data = d_v,
          family = Beta,
          formula = meanNDVI ~ yearS * zone + (yearS | site),
          chains = 4,
          cores = 4,
          iter = CL,
          warmup = CL/2,
          seed = 1973,
          file = "fits/ndvi/v0/m4_v0"
        )
        # No warnings
    
        # Just the interaction
        m4b_v0 <- brm(
          data = d_v,
          family = Beta,
          formula = meanNDVI ~ yearS:zone + (yearS | site),
          chains = 4,
          cores = 4,
          iter = CL,
          warmup = CL/2,
          seed = 1973,
          file = "fits/ndvi/v0/m4b_v0"
          )
        
    # No warnings


    
  # =======================
  # --- Model Comparison
  # =======================      
    
    m0_v0  <- add_criterion(m0_v0, c("loo", "waic"))
    # 6 (2.0%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m1_v0  <- add_criterion(m1_v0, c("loo", "waic"))
    # 4 (1.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m2_v0  <- add_criterion(m2_v0, c("loo", "waic"))
    # 1: Found 3 observations with a pareto_k > 0.7 in model 'm2_v0'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2: 8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m3_v0  <- add_criterion(m3_v0, c("loo", "waic"))
    # 1: Found 2 observations with a pareto_k > 0.7 in model 'm3_v0'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2:  8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m4_v0  <- add_criterion(m4_v0, c("loo", "waic"))
    # 1: Found 2 observations with a pareto_k > 0.7 in model 'm4_v0'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2: 8 (2.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    
  # =======================
  # --- Pareto K - Warnings 
  # =======================  
    
    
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
# Appendix C. Prior predictive simulations
# ############################
    
    
    # Solomon Kurz has a nice blog post on fitting a Beta model w/ brms:
    # https://solomonkurz.netlify.app/blog/2023-06-25-causal-inference-with-beta-regression/
    #
    # He likes using a Normal for the beta priors in Beta models. Below I toy 
    # around with the normal and then together with a log normal (went w/ Normal)
    
    # USGS site on NDVI levels and vegetation classes:
    # https://www.usgs.gov/special-topics/remote-sensing-phenology/science/ndvi-foundation-remote-sensing-phenology
    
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
# Appendix D. Initial models 
# (w/ restrictive priors)
# ############################
# See if restrictive priors resolves the pareto-k warnings  
      
  # =======================
  # Fits
  # =======================   
      
    # --- Chain length
    CL = 5e3
      
    # :::::::::::::::::::::
    # M0
    # ::::::::::::::::::::: 
      
      m0_vr <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ 1  + (1 | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m0_vr")
      
      # No Warnings
      # Rows containing NAs were excluded from the model. 
      
    # :::::::::::::::::::::
    # M1
    # ::::::::::::::::::::: 
      
      m1_vr <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ yearS + (1 | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m1_vr"
      )
      
      # Warning message:
      # Rows containing NAs were excluded from the model. 
      
    # :::::::::::::::::::::
    # M2
    # ::::::::::::::::::::: 
    
      m2_vr <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ yearS + (yearS | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), 
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m2_vr")
      
      # Warning message:
      # Rows containing NAs were excluded from the model. 
      
    # :::::::::::::::::::::
    # M3
    # ::::::::::::::::::::: 
      
      m3_vr <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ zone + yearS + (yearS | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), 
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m3_vr")
      
      # Warning message:
      # Rows containing NAs were excluded from the model. 
      
    # :::::::::::::::::::::
    # M4
    # ::::::::::::::::::::: 
      
      m4_vr <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ zone * yearS + (yearS | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), 
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m4_vr")
      
      # Warning message:
      # Rows containing NAs were excluded from the model. 
      
      m4b_vr <- brm(
        data = d_v,
        family = Beta,
        formula = meanNDVI ~ zone:yearS + (yearS | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), 
                  prior(normal(0, 0.01), class = b),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m4b_vr")
      
      # Warning messages:
      # 1: There were 1 divergent transitions after warmup. See
      # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
      # to find out why this is a problem and how to eliminate them. 
      # 2: Examine the pairs() plot to diagnose sampling problems
      
      
  # =======================
  # Diagnostics
  # =======================
      
    # :::::::::::::::::
    # Convergence
    # :::::::::::::::::
      
      fit <- m4b_vr # m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, m4b_vr
      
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
      
    m0_vr  <- add_criterion(m0_vr, c("loo", "waic"))
    # 4 (1.3%) p_waic estimates greater than 0.4. We recommend trying loo instead.  
      
    m1_vr  <- add_criterion(m1_vr, c("loo", "waic"))
    # 4 (1.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m2_vr  <- add_criterion(m2_vr, c("loo", "waic"))
    # 1: Found 3 observations with a pareto_k > 0.7 in model 'm2_vr'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m3_vr  <- add_criterion(m3_vr, c("loo", "waic"))
    # 1: Found 3 observations with a pareto_k > 0.7 in model 'm3_vr'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
    m4_vr  <- add_criterion(m4_vr, c("loo", "waic"))
    # 1: Found 2 observations with a pareto_k > 0.7 in model 'm4_vr'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead.  
    
    m4b_vr  <- add_criterion(m4b_vr, c("loo", "waic"))
    # 1: Found 2 observations with a pareto_k > 0.7 in model 'm4b_vr'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
    # 2: 7 (2.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
     
    # All 5 models (M4 & M4b)
    loo_compare(m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, m4b_vr, criterion = "loo") 
    #       elpd_diff se_diff
    # m2_vr    0.0       0.0  
    # m3_vr   -0.4       0.5  
    # m4b_vr  -0.4       1.5  
    # m4_vr   -0.4       1.2  
    # m1_vr  -10.6       7.6  
    # m0_vr  -17.0      11.2  
    
    
    # Excluding M4b for publication:
    w_loo_vr <- loo_compare(m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, criterion = "loo") 
    #     elpd_diff se_diff
    # m2_vr   0.0       0.0  
    # m3_vr  -0.4       0.5  
    # m4_vr  -0.4       1.2  
    # m1_vr -10.6       7.6  
    # m0_vr -17.0      11.2  
    
    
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
    
    loo::loo(m4b_vr) |> 
      loo::pareto_k_ids(threshold = 0.5)
    # 23 197 271 296
    
    # --- influential points
    inf_pts <- c(23, 197, 271, 296)
    
    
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
      
      # the original data have to missing site/yearS, which leads to 298 rows, while the above crossing creates the full
      # 12*25 = 300. I cannot bind nd to the fitted model without filtering out those rows above. See Appendix A.
      
       
      # --- year trends
      m2_v2_post_pred <- fitted(m2_vr, newdata = nd) |>
                                bind_cols(d_v) |>
        
                                ggplot(aes(x = yearS, y = Estimate)) +
                                
                                geom_point(data = d_v, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.5) +
                                geom_point(data = d_v[inf_pts,], aes(yearS, meanNDVI), color = cbbPalette[6], shape = 1, size = 5, stroke = 1) +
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
      
      
      ggsave(paste0(path,'figs/final/ndvi/m2_vr_post_pred_PSIS_Pts_Circled_300dpi.tiff'), m2_v2_post_pred, width = 8, height = 8, dpi = 300)
      
    # :::::::::::::::::::
    # m2_vr2i w/ d_v data
    # :::::::::::::::::::
      
    nd <- crossing(
      site = unique(d_v2$site),
      yearS = seq(0, 24)) |> 
      filter(!(site == 'Miller' & yearS == 14) & ! (site == 'Rice' & yearS == 14))
    
    # the original data have to missing site/yearS, which leads to 298 rows, while the above crossing creates the full
    # 12*25 = 300. I cannot bind nd to the fitted model without filtering out those rows above. See Appendix A.
    
     
    # --- year trends
    m2_vr2i_post_pred <- fitted(m2_vr2i, newdata = nd) |>
                              bind_cols(d_v) |>
      
                              ggplot(aes(x = yearS, y = Estimate)) +
                              
                              geom_point(data = d_v, aes(yearS, meanNDVI), color = cbbPalette[2], alpha = 0.5) +
                              geom_point(data = d_v[inf_pts,], aes(yearS, meanNDVI), color = cbbPalette[6], shape = 1, size = 5, stroke = 1) +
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
    
    
    ggsave(paste0(path,'figs/final/ndvi/m2_vr2i_post_pred_PSIS_Pts_Circled_300dpi.tiff'), m2_vr2i_post_pred, width = 8, height = 8, dpi = 300)
    ggsave(paste0(path,'figs/final/ndvi/m2_vr2i_post_pred_PSIS_Pts_Circled_300dpi.jpeg'), m2_vr2i_post_pred, width = 8, height = 8, dpi = 300)
    
    
    
  # =====================
  # Posterior predictions (to show inf pts relative to other data and model predictions)
  # =====================
    
    # :::::::::::::::::::
    # year X site trends
    # :::::::::::::::::::
    
    
    # ! USE ND3 DATA TO HIGHLIGHT THE POINTS W/ ELEVATED PSIS SCORES
    
    
    nd <- crossing(
      site = unique(d_v$site),
      yearS = seq(0, 24)) |>
      
    
    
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
    
    
    ggsave(paste0(path,'figs/final/ndvi/m2_dz3_post_pred_PSIS_Pts_Circled_300dpi.tiff'), m2_dz3_rp_post_pred, width = 8, height = 8, dpi = 300)
    
    # ############################
    # Appendix E. AR-1..3 inclusion & model comparison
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
      m2_vr2i_ar1 <- brm(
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
                      file = "fits/ndvi/vr/m2_vr2i_ar1")
      
      # No Warnings
      
      m2_vr2i_ar2 <- brm(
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
                      file = "fits/ndvi/vr/m2_vr2i_ar2")
      # No Warnings
      
      m2_vr2i_ar3 <- brm(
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
        file = "fits/ndvi/vr/m2_vr2i_ar3")
      
    # :::::::::::::::::
    # M2 AR1..3 Model Comps
    # :::::::::::::::::  
      
      m2_vr2i_ar1  <- add_criterion(m2_vr2i_ar1, c("loo", "waic"))
      # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_vr2i_ar2  <- add_criterion(m2_vr2i_ar2, c("loo", "waic"))
      # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_vr2i_ar3  <- add_criterion(m2_vr2i_ar3, c("loo", "waic"))
      # 14 (4.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      loo_compare(m2_vr2i, m2_vr2i_ar1, m2_vr2i_ar2, m2_vr2i_ar3, criterion = "loo") 
      #           elpd_diff se_diff
      # m2_vr2i      0.0       0.0   
      # m2_vr2i_ar1 -0.4       0.2   
      # m2_vr2i_ar3 -0.6       0.5   
      # m2_vr2i_ar2 -0.7       0.4   
      
    
    # :::::::::::::::::
    # M4 AR1..3 fits
    # ::::::::::::::::: 
      
      
      m4_vr2i_ar1 <- brm(
                      data = d_v2,
                      family = Beta,
                      formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site) + ar(time = yearS, gr = site, p=1),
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
                      file = "fits/ndvi/vr/m4_vr2i_ar1") 
      
      m4_vr2i_ar2 <- brm(
        data = d_v2,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site) + ar(time = yearS, gr = site, p=2),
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
        file = "fits/ndvi/vr/m4_vr2i_ar2") 
      
      m4_vr2i_ar3 <- brm(
        data = d_v2,
        family = Beta,
        formula = meanNDVI ~ 0 + Intercept + zone * yearS + (yearS | site) + ar(time = yearS, gr = site, p=3),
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
        file = "fits/ndvi/vr/m4_vr2i_ar3") 
      
      
      
# ############################
# Appendix F ~ 1 vs. 0 + Intercept
#       (d_vr2 models only)
# ############################
 
    # The syntax <0 + Intercept> forces brms to NOT mean center the predictors. Here, this (presumably) impacts 
    # yearS. Why do this? Because the zero value in yearS is relevant.
    
       # =======================
      # Fits
      # =======================   
      
      # --- Chain length
      CL = 1e4
      
      # :::::::::::::::::::::
      # M0
      # ::::::::::::::::::::: 
      
      m0_vr2 <- brm(
        data = d_v2,
        family = Beta,
        formula = meanNDVI ~ 1  + (1 | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m0_vr2")
      
      # No Warnings
      
      # :::::::::::::::::::::
      # M1
      # ::::::::::::::::::::: 
      
      m1_vr2 <- brm(
        data = d_v2,
        family = Beta,
        formula = meanNDVI ~ yearS + (1 | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), # I can't seem to have two class = sd ... why?
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m1_vr2"
      )  
      
      # No Warnings
      # :::::::::::::::::::::
      # M2
      # ::::::::::::::::::::: 
      
      m2_vr2 <- brm(
        data = d_v2,
        family = Beta,
        formula = meanNDVI ~ yearS + (yearS | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), 
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m2_vr2")  
      
      # No Warnings
      
      # :::::::::::::::::::::
      # M3
      # ::::::::::::::::::::: 
      
      m3_vr2 <- brm(
        data = d_v2,
        family = Beta,
        formula = meanNDVI ~ zone + yearS + (yearS | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), 
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m3_vr2")
      
      # No Warnings
      
      # :::::::::::::::::::::
      # M4
      # ::::::::::::::::::::: 
      
      m4_vr2 <- brm(
        data = d_v2,
        family = Beta,
        formula = meanNDVI ~ zone * yearS + (yearS | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), 
                  prior(normal(0, 0.01), class = b, coef = yearS),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m4_vr2") 
      
      # No Warnings 
      
      m4b_vr2 <- brm(
        data = d_v2,
        family = Beta,
        formula = meanNDVI ~ zone:yearS + (yearS | site),
        prior = c(prior(normal(-1, 0.5), class = Intercept), 
                  prior(normal(0, 0.01), class = b),
                  prior(gamma(4, 0.1), class = phi),
                  prior(exponential(1), class = sd),
                  prior(lkj(2), class = cor)),
        chains = 4,
        cores = 4,
        iter = CL,
        warmup = CL/2,
        seed = 1973,
        file = "fits/ndvi/vr/m4b_vr2")
      
      # No Warnings
      
      # =======================
      # Diagnostics
      # =======================
      
      # :::::::::::::::::
      # Convergence
      # :::::::::::::::::
      
      fit <- m4b_vr2 # m0_vr2, m1_vr2, m2_vr2, m3_vr2, m4_vr2, m4b_vr2
      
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
      
      m0_vr2  <- add_criterion(m0_vr2, c("loo", "waic"))
      # 2 (0.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m1_vr2  <- add_criterion(m1_vr2, c("loo", "waic"))
      # 4 (1.4%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m2_vr2  <- add_criterion(m2_vr2, c("loo", "waic"))
      # 211 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m3_vr2  <- add_criterion(m3_vr2, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead.
      
      m4_vr2  <- add_criterion(m4_vr2, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m4b_vr2  <- add_criterion(m4b_vr2, c("loo", "waic"))
      # 11 (3.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      
      # All 5 models (M4 & M4b)
      loo_compare(m0_vr2, m1_vr2, m2_vr2, m3_vr2, m4_vr2, m4b_vr2, criterion = "loo") 
      #       elpd_diff se_diff
      # m4b_vr2   0.0       0.0  
      # m4_vr2    0.0       0.2  
      # m3_vr2   -0.2       0.6  
      # m2_vr2   -0.4       0.6  
      # m1_vr2  -32.7       8.8  
      # m0_vr2  -55.6      12.6  
      
      # sans M4b
      
      w_loo_vr2 <- loo_compare(m0_vr2, m1_vr2, m2_vr2, m3_vr2, m4_vr2, criterion = "loo") 
      #       elpd_diff se_diff
      # m4_vr2   0.0       0.0  
      # m3_vr2  -0.2       0.5  
      # m2_vr2  -0.3       0.6  
      # m1_vr2 -32.7       9.0  
      # m0_vr2 -55.5      12.8  
      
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
      
      
      
      