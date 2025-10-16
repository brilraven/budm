# ############################
# libraries
# ############################

library(tidyverse)
library(brms)
library(tidybayes)
library(bayesplot)
library(readxl)
library(see) # color palettes


theme_set(theme_bw())

cbbPalette <- c("#cccccc", "#000000", "#F0E442", "#E69F00", "#D55E00", "#a50f15", "#56B4E9", "#0072B2", "#009E73", "#006d2c", "#CC79A7","#756bb1")

zcols <- c("#006d2c","#756bb1", "#0072B2","#E69F00")


# ###############################
# path/workspace
# ###############################


path = paste0(getwd(),'/')

WorkSpace = 'workspaces/BUDM_Isl_Lark_Models_final.RData' 

# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  

# ############################
# Sections
# ############################
# I.    Data
# II.   Models (w/ default priors)
# III.  Prior predictive simulations
# IV.   Models (w/ informed priors)
# V.    Lark-placement dynamics


# ############################
# Appendices
# ############################

# Appendix A. Model Diagnostics
# Appendix B. AR evaluations 



# ############################
# V.    Lark-placement dynamics
# ############################


# ::::::::::::::::::::::::::
# Placement dates vs counts
# ::::::::::::::::::::::::::

# =======================
# dredge placement events
# =======================

dps_up <- read_excel(paste0(path,'../data/kyle_sean_analysis/SHLA_placement_x_year.xlsx')) %>%
  #filter(Island %in% c('Miller Sands', 'Brown', 'Howard')) %>%
  rename(site = 'Island') %>%
  select(c(Reach, site, ends_with('Up'))) %>%
  rename_with(.fn = ~str_sub(.,end = -4), .cols = ends_with('Up')) %>%
  pivot_longer(
    cols = starts_with('2'),
    #cols = "2014":"2022",
    names_to = 'year',
    values_to = 'volume'
    
  ) %>%
  mutate(deposition = 'Upland')


dps_shore <- read_excel(paste0(path,'../data/kyle_sean_analysis/SHLA_placement_x_year.xlsx')) %>%
  #filter(Island %in% c('Miller Sands', 'Brown', 'Howard')) %>%
  rename(site = 'Island') %>%
  select(c(Reach, site, ends_with('Shore'))) %>%
  rename_with(.fn = ~str_sub(.,end = -7), .cols = ends_with('Shore')) %>%
  pivot_longer(
    cols = starts_with('2'),
    #cols = "2014":"2022",
    names_to = 'year',
    values_to = 'volume'
  )  %>%
  mutate(deposition = 'Shoreline')


# --- site used as examples for timeline effects
p_examples <- c('Brown', 'Rice', 'Miller Sands')
p_examples <- c('Brown', 'Howard', 'Miller Sands')


dps <- bind_rows(dps_up, dps_shore) %>%
  mutate(year = as.numeric(year)) %>%
  mutate(yearS = year - 2004) %>%
  drop_na(volume) %>%
  # mutate(site = case_when(
  #   site == 'Miller' ~ 'Miller Sands',
  #   TRUE ~ site)) %>%
  filter(site %in% p_examples) 


unique(dps$site)
# "Brown"        "Howard"       "Miller Sands"

dps$site = factor(dps$site, levels = c('Miller Sands', 'Brown','Howard'))
#dps$site = factor(dps$site, levels = c('Rice', 'Miller Sands', 'Brown'))


# --- export
write_tsv(dps, file=paste0(path,'../data/kyle_sean_analysis/SHLA_Placements_x_year_LongFormat.xlsx'))

# =======================
# lark model predictions
# =======================

# unique(dps$Island)

unique(larks$site)

p_larks <- larks %>% 
  #mutate(re = str_to_upper(reach)) %>%
  mutate(site = case_when(
    site == 'Miller' ~ 'Miller Sands',
    site == 'Browns Island' ~ 'Brown',
    TRUE ~ site)) %>%
  filter(site %in% p_examples) 

unique(p_larks$site)

p_larks$site = factor(p_larks$site, levels = c('Miller Sands', 'Brown','Howard'))
# p_larks$site = factor(p_larks$site, levels = c('Rice', 'Brown','Howard'))
#p_larks$site = factor(p_larks$site, levels = c('Rice', 'Miller Sands', 'Brown'))

p_m4b_vr_larks_fit <- m4b_vr_larks_fit %>%
  #mutate(zone = str_to_upper(reach)) %>%
  mutate(site = case_when(
    site == 'Miller' ~ 'Miller Sands',
    site == 'Browns Island' ~ 'Brown',
    TRUE ~ site)) %>%
  filter(site %in% p_examples) 

unique(p_m4b_vr_larks_fit$site)

p_m4b_vr_larks_fit$site <- factor(p_m4b_vr_larks_fit$site, levels = c('Miller Sands', 'Brown','Howard'))
# p_m4b_vr_larks_fit$site <- factor(p_m4b_vr_larks_fit$site, levels = c('Rice', 'Brown','Howard'))
#p_m4b_vr_larks_fit$site <- factor(p_m4b_vr_larks_fit$site, levels = c('Rice', 'Miller Sands', 'Brown'))

# =======================
# Site plots (together)
# =======================

larks_periodic_dps <- p_larks %>%
  ggplot(aes(yearS, counts, fill = reach)) +
  geom_point() +
  geom_smooth(data = p_m4b_vr_larks_fit,  aes(yearS, Estimate, color = reach)) +
  geom_ribbon(data = p_m4b_vr_larks_fit, aes(yearS, Estimate, ymin = Q2.5, ymax = Q97.5), linewidth = 0, alpha = 0.5) + #fill = cbbPalette[9]
  #geom_line(linewidth = 0.5) +
  scale_fill_manual(values = zcols, name = 'Reaches') +
  scale_color_manual(values = zcols, name = 'Reaches') +
  geom_vline(data = subset(dps,deposition == 'Upland'), aes(xintercept = yearS)) +
  facet_grid(~factor(site)) +
  theme(legend.position = 'top',
        axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12)
  ) 

ggsave(paste0(path,'figs/final/larks/larks_periodic_dps.jpeg'), larks_periodic_dps, width = 7, height = 3, dpi = 300)

# =======================
# Site plots (separate)
# =======================
library(lubridate)

# ---------------------
# Miller Sands
# ---------------------

# --- lark observations
pl <- p_larks %>%
  filter(site == 'Miller Sands') %>% 
  mutate(year = lubridate::year(ymd(paste0(as.integer(year),"01-01")))) 

# --- lark predictions
plp <- p_m4b_vr_larks_fit %>%
  filter(site == 'Miller Sands') %>% 
  mutate(year = yearS + 2004) 
# --- dlp events
pdlp <- dps %>%
  filter(site == 'Miller Sands' & deposition == 'Upland')


larks_periodic_dps_MillerSands <- pl %>%
  ggplot(aes(year, counts, fill = reach)) +
  geom_point() +
  geom_smooth(data = plp,  aes(year, Estimate, color = reach)) +
  geom_ribbon(data = plp, aes(year, Estimate, ymin = Q2.5, ymax = Q97.5), linewidth = 0, alpha = 0.5) + #fill = cbbPalette[9]
  #geom_line(linewidth = 0.5) +
  scale_fill_manual(values = zcols[1], name = 'Reaches') +
  scale_color_manual(values = zcols[1], name = 'Reaches') +
  scale_x_continuous(breaks = seq(2004,2023,2)) +
  geom_vline(data =pdlp, aes(xintercept = year)) +
  ylab('Lark counts') +
  xlab('Year') +
  theme(legend.position = 'none',
        axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
        axis.text.y = element_text(size = 9)
  ) 
ggsave(paste0(path,'figs/final/larks/larks_periodic_dps_MillerSands.jpeg'), larks_periodic_dps_MillerSands, width = 3, height = 3, dpi = 300)

# ---------------------
# Brown
# ---------------------

# --- lark observations
pl <- p_larks %>%
  filter(site == 'Brown') #%>% 
#mutate(year = lubridate::year(ymd(paste0(as.integer(year),"01-01")))) 

# --- lark predictions
plp <- p_m4b_vr_larks_fit %>%
  filter(site == 'Brown') %>% 
  mutate(year = yearS + 2004) 

# --- dlp events
pdlp <- dps %>%
  filter(site == 'Brown' & deposition == 'Upland') %>%
  bind_rows(
    tibble(Reach = 'C', site = 'Brown', year = 2006, volume = NA, deposition = 'Upland', yearS = NA),
    tibble(Reach = 'C', site = 'Brown', year = 2011, volume = NA, deposition = 'Upland', yearS = NA)
  )


larks_periodic_dps_Brown <- pl %>%
  ggplot(aes(year, counts, fill = reach)) +
  geom_point() +
  geom_smooth(data = plp,  aes(year, Estimate, color = reach)) +
  geom_ribbon(data = plp, aes(year, Estimate, ymin = Q2.5, ymax = Q97.5), linewidth = 0, alpha = 0.5) + #fill = cbbPalette[9]
  #geom_line(linewidth = 0.5) +
  scale_fill_manual(values = zcols[2], name = 'Reaches') +
  scale_color_manual(values = zcols[2], name = 'Reaches') +
  scale_x_continuous(breaks = seq(2004,2023,2)) +
  geom_vline(data =pdlp, aes(xintercept = year), linetype = 'dashed') +
  ylab('Lark counts') +
  xlab('Year') +
  theme(legend.position = 'none',
        axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
        axis.text.y = element_text(size = 9)
  ) 
ggsave(paste0(path,'figs/final/larks/larks_periodic_dps_Brown.jpeg'), larks_periodic_dps_Brown, width = 3, height = 3, dpi = 300)

# ---------------------
# Howard
# ---------------------

# --- lark observations
pl <- p_larks %>%
  filter(site == 'Howard') 

# --- lark predictions
plp <- p_m4b_vr_larks_fit %>%
  filter(site == 'Howard') %>% 
  mutate(year = yearS + 2004) 

# --- dlp events
pdlp <- dps %>%
  filter(site == 'Howard' & deposition == 'Upland')


larks_periodic_dps_Howard <- pl %>%
  ggplot(aes(year, counts, fill = reach)) +
  geom_point() +
  geom_smooth(data = plp,  aes(year, Estimate, color = reach)) +
  geom_ribbon(data = plp, aes(year, Estimate, ymin = Q2.5, ymax = Q97.5), linewidth = 0, alpha = 0.5) + #fill = cbbPalette[9]
  #geom_line(linewidth = 0.5) +
  scale_fill_manual(values = zcols[3], name = 'Reaches') +
  scale_color_manual(values = zcols[3], name = 'Reaches') +
  scale_x_continuous(breaks = seq(2004,2023,2)) +
  geom_vline(data =pdlp, aes(xintercept = year), linetype = 'dashed') +
  ylab('Lark counts') +
  xlab('Year') +
  theme(legend.position = 'none',
        axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
        axis.text.y = element_text(size = 9)
  ) 
ggsave(paste0(path,'figs/final/larks/larks_periodic_dps_Howard.jpeg'), larks_periodic_dps_Howard, width = 3, height = 3, dpi = 300)



# ::::::::::::::::::::::::::
# count - placement times
# ::::::::::::::::::::::::::

lark_dps_times <- read_excel(paste0(path,'../data/kyle_sean_analysis/Lark_Distribution_x_time_x_DepositionAge_V3.xlsx')) %>%
  rename(Soil = 'Soil_Age') %>%
  filter(Year > 2009) #%>%
  #mutate(Year = as.character(Year))
  
  
  #,
    #'Soil Age' = as.character(Soil),
    #deposition = ifelse(!is.na(Comment), TRUE, FALSE)) %>%
  #relocate(deposition, .after = Soil) 
  

  lark_dps_events <-  lark_dps_times %>%
                              filter(Placement == TRUE) 
  lark_dps_events[lark_dps_events$Year == 2015,]$Year <- 2015.5
  

# lark_dps_times %>% print(n=30)

lark_dps_times.s <- lark_dps_times %>%
  group_by(Year, Soil) %>%
  summarise(N = n()) %>%
  ungroup() %>%
  mutate(Year = as.numeric(Year),
         Soil = as.numeric(Soil))

# d_events <- lark_dps_times %>%
#               filter(deposition == TRUE) %>%
#               distinct(Year, .keep_all = TRUE) %>%
#               mutate(Year = as.numeric(Year))

# --- dlp events
# pdlp <- dps %>%
#   filter(site == 'Brown' & deposition == 'Upland') %>%
#   bind_rows(
#     tibble(Reach = 'C', site = 'Brown', year = 2006, volume = NA, deposition = 'Upland', yearS = NA),
#     tibble(Reach = 'C', site = 'Brown', year = 2011, volume = NA, deposition = 'Upland', yearS = NA)
#   ) %>%
#   rename(Year = year) %>%
#   
#   # --- shift deposition event dates based on month relative to lark survey for that year (+ or - 0.5)          
#   pdlp[pdlp$Year == 2011,]$Year <- 2011.5 # after
# pdlp[pdlp$Year == 2014,]$Year <- 2015.5
# pdlp[pdlp$Year == 2019,]$Year <- 2019.5


pdlp <- lark_dps_events

lark_dps_times.s_p <- lark_dps_times.s %>%
  ggplot(aes(Year, Soil, color = N)) +
  geom_point() +
  geom_vline(data = pdlp, aes(xintercept = Year), linetype = 'dashed') +
  scale_x_continuous(breaks = seq(2004,2023,2)) +
  ylab('Soil Age') +
  xlab('Year') +
  scale_size(breaks = c(1,seq(1,70,10))) +
  #scale_size_binned()
  theme(axis.text.x = element_text(size = 9, angle = 45, hjust = 1))

ggsave(paste0(path,'figs/final/larks/lark_dps_times.s_p.jpeg'), lark_dps_times.s_p, width = 4, height = 3, dpi = 300)

# --- null distribution



# ############################
# I.    Data
# ############################

	larks <- read_tsv('../data/larks_out.tsv') %>%
	            rename(reach = reach) %>%
              mutate(reach = toupper(reach))
	  
	  larks |>
	    group_by(site) |>
	    summarize(min = min(counts, na.rm = T),
	              max = max(counts, na.rm = T))

	  
	  table(larks[,c('reach','site')])
	  
	  
	  # some clear temporal strucutre @ a few sites (Browns, Miller, Rice), but little to none otherwise
	  larks |>
	    ggplot(aes(yearS, counts, col = site)) +
	    geom_point() +
	    geom_smooth(method = "lm", se=FALSE, lwd = 1) +
	    geom_smooth(data = larks, aes(x=yearS, y=counts), method = "lm", color = 'black', linetype = 'dashed', se=FALSE) +
	    scale_color_social() +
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

    	m0 <- brm(
                data = larks,
                family = poisson,
                formula = counts ~ 0 + Intercept  + (1 | site),
                cores = 4,
                iter = CL,
                warmup = CL/2,
                seed = 1973,
                file = "fits/mrkdwn/larks/v0/m0")

    	# Warning message:
			# 	Rows containing NAs were excluded from the model. 

    # :::::::::::::::::::::
   	# M1
    # ::::::::::::::::::::: 
        
        m1 <- brm(
                data = larks,
                family = poisson,
                formula = counts ~ 0 + Intercept + yearS + (1 | site),
                cores = 4,
                iter = CL,
                warmup = CL/2,
                seed = 1973,
                file = "fits/mrkdwn/larks/v0/m1")

        # Warning messages:
				# 	1: Rows containing NAs were excluded from the model. 
				# 	2: There were 1 divergent transitions after warmup. See
				# 	https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
				# 	to find out why this is a problem and how to eliminate them. 
				# 	3: Examine the pairs() plot to diagnose sampling problems


    # :::::::::::::::::::::
  	# M2
   	# ::::::::::::::::::::: 
        
    	m2 <- brm(
		          data = larks,
		          family = poisson,
		          formula = counts ~ 0 + Intercept + yearS + (yearS | site),
		          cores = 4,
		          iter = CL,
		          warmup = CL/2,
		          seed = 1973,
		          file = "fits/mrkdwn/larks/v0/m2")

    	# Warning messages:
			# 	1: Rows containing NAs were excluded from the model. 
			# 	2: There were 22 divergent transitions after warmup. See
			# 	https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
			# 	to find out why this is a problem and how to eliminate them. 
			# 	3: Examine the pairs() plot to diagnose sampling problems

    # :::::::::::::::::::::
 		# M3
  	# :::::::::::::::::::::
        
     	m3 <- brm(
			          data = larks,
			          family = poisson,
			          formula = counts ~ 0 + Intercept + reach + yearS + (yearS | site),
			          cores = 4,
			          iter = CL,
			          warmup = CL/2,
			          seed = 1973,
			          file = "fits/mrkdwn/larks/v0/m3")

     	# Warning messages:
			# 	1: Rows containing NAs were excluded from the model. 
			# 	2: There were 6 divergent transitions after warmup. See
			# 	https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
			# 	to find out why this is a problem and how to eliminate them. 
			# 	3: Examine the pairs() plot to diagnose sampling problems

    # :::::::::::::::::::::
  	# M4
 		# :::::::::::::::::::::
  
    	m4 <- brm(
			          data = larks,
			          family = poisson,
			          formula = counts ~ 0 + Intercept + reach * yearS + (yearS | site),
			          cores = 4,
			          iter = CL,
			          warmup = CL/2,
			          seed = 1973,
			          file = "fits/mrkdwn/larks/v0/m4")

    	# Warning messages:
			# 	1: Rows containing NAs were excluded from the model. 
			# 	2: There were 17 divergent transitions after warmup. See
			# 	https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
			# 	to find out why this is a problem and how to eliminate them. 
			# 	3: Examine the pairs() plot to diagnose sampling problems


    	m4b <- brm(
                  data = larks,
                  family = poisson,
                  formula = counts ~ 0 + Intercept + reach:yearS + (yearS | site),
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/larks/v0/m4b")

    	# Warning messages:
			# 	1: Rows containing NAs were excluded from the model. 
			# 	2: There were 42 divergent transitions after warmup. See
			# 	https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
			# 	to find out why this is a problem and how to eliminate them. 
			# 	3: Examine the pairs() plot to diagnose sampling problems

     
	# =======================
  # Diagnostics (See Appendix A)
  # =======================  
  


  # =======================
  # --- Model Comparison
  # =======================

  		m0  <- add_criterion(m0, c("loo", "waic"))      
      # 7 (5.0%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m1  <- add_criterion(m1, c("loo", "waic")) 
      # 5 (3.6%) p_waic estimates greater than 0.4. We recommend trying loo instead.
      
      m2  <- add_criterion(m2, c("loo", "waic")) 
      # 8 (5.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m3  <- add_criterion(m3, c("loo", "waic")) 
      # 8 (5.8%) p_waic estimates greater than 0.4. We recommend trying loo instead.
      
      m4  <- add_criterion(m4, c("loo", "waic")) 
      # 1: Found 1 observations with a pareto_k > 0.7 in model 'm4'. 
      #	We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations. 
      # 2: 10 (7.2%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
      
      m4b  <- add_criterion(m4b, c("loo", "waic")) 
      # 9 (6.5%) p_waic estimates greater than 0.4. We recommend trying loo instead.


      w_loo <- loo_compare( m0, m1, m2, m3, m4, m4b, criterion = "loo") 

   


  # =======================
  # --- Pareto K - Warnings 
  # =======================   

   loo::loo(m4) |> 
      loo::pareto_k_ids(threshold = 0.5)
        # 36  38  60  61 129


# ############################
# III.  Prior predictive simulations
# ############################

	# =======================
	# prior sims
	# =======================
	# Sources:
 	# 	Pearson (2016) - Fig. 3, visual detection counts peak ~ 30 birds
	# 	Pearson & Altman (2005) - Tables in Appendices I. & II. counts don't exceed 70 in LCR (higher in Willamette valley)
      
  	# :::::::::::::::::
  	# alpha (intercept)
  	# :::::::::::::::::
    
      set.seed(2025)
        
       tibble(mu = rlnorm(n = 1e5, mean = 2, sd = 0.5)) |>
          pivot_longer(everything(), names_to = "metric") |> 
          
          ggplot(aes(x = value)) +
          stat_halfeye(.width = c(.68, .95)) +
          facet_grid(~metric, scale = 'free_x') +
          scale_y_continuous(NULL, breaks = NULL) 


    # :::::::::::::::::
  	# Beta (slope)
  	# :::::::::::::::::
   	# Normal(0,0.01) were used for Beta in the NDVI models
        
       n <- 100
        
       tibble(i = 1:n,
               a = rnorm(n, mean = 2, sd = 0.5)) |> 
          mutate(`beta%~%Normal(0*', '*0.1)` = rnorm(n, mean = 0 , sd = 0.05)) |> 
          pivot_longer(contains("beta"),
                       values_to = "b",
                       names_to = "prior") |>
          expand_grid(x = seq(from = 0, to = 19)) |> 
          
          # plot
          ggplot(aes(x = x, y = exp(a + b * x), group = i)) +
          geom_line(linewidth = 1/4, alpha = 2/3) +
          labs(x = "yearS",
               y = "lark counts") +
          coord_cartesian(ylim = c(0, 100)) +
          facet_wrap(~ prior, labeller = label_parsed)
        
    
# ############################
# IV.   Models (w/ informed priors)
# ############################
# models w/ informed/regularizing priors 

#	Note - 	The order in which the terms are coded should not matter, but it does (albeit not significantly).
#					If I write ... reach + yearS ..., then reach * yearS, then m3 > m2 but only slightly
#					If I switch these and put yearS first, then m2 > m3. 
#
#	I don't think this matters as the models appear to be effectively identical in terms of predictive performance
# I've come across a few interpretations for meaningful differences between models to arise once
#	delta ELPD SE >= 4, but even then this seems to be more of a heuristic:
# See: https://discourse.mc-stan.org/t/if-elpd-diff-se-diff-2-is-this-noteworthy/20549

# Tuomas Sivula, Måns Magnusson, and Aki Vehtari (2020). Uncertainty in Bayesian leave-one-out cross-validation based model comparison. arXiv preprint arXiv:2008.10296.

	
	# =======================
  # Model fits
  # ======================= 

		# :::::::::::::::::::::
   	# M0
   	# ::::::::::::::::::::: 
    
    	# --- Chain length
		 	# CL = 5e3
		 	CL = 1e4

       	m0_vr <- brm(
                    data = larks,
                    family = poisson,
                    formula = counts ~ 0 + Intercept + (1 | site),
                    prior = c(prior(normal(2, 0.5), class = b),
                              prior(exponential(1), class = sd)),
                    chains = 4,
                    cores = 4,
                    iter = CL,
                    warmup = CL/2,
                    seed = 1973,
                    file = "fits/mrkdwn/larks/vr/m0_vr"
                  ) 
       	# Warning message:
				# 	Rows containing NAs were excluded from the model. 

		# :::::::::::::::::::::
 		# M1
   	# ::::::::::::::::::::: 

        m1_vr <- brm(
				            data = larks,
				            family = poisson,
				            formula = counts ~ 0 + Intercept + yearS + (1 | site),
				            prior = c(prior(normal(2, 0.5), class = b, coef = Intercept),
				                      prior(normal(0, 0.05), class = b, coef = yearS),
				                      prior(exponential(1), class = sd)),
				            chains = 4,
				            cores = 4,
				            iter = CL,
				            warmup = CL/2,
				            seed = 1973,
				            file = "fits/mrkdwn/larks/vr/m1_vr") 

        # Warning messages:
				# 	1: Rows containing NAs were excluded from the model. 
				# 	2: There were 2 divergent transitions after warmup. See
				# 	https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
				# 	to find out why this is a problem and how to eliminate them. 
				# 	3: Examine the pairs() plot to diagnose sampling problems

		# :::::::::::::::::::::
   	# M2
  	# ::::::::::::::::::::: 
        
        m2_vr <- brm(
                    data = larks,
                    family = poisson,
                    formula = counts ~ 0 + Intercept + yearS + (yearS | site),
                    prior = c(prior(normal(2, 0.5), class = b, coef = Intercept), 
                              prior(normal(0, 0.05), class = b, coef = yearS),
                              prior(exponential(1), class = sd),
                              prior(lkj(2), class = cor)),
                    chains = 4,
                    cores = 4,
                    iter = CL,
                    warmup = CL/2,
                    seed = 1973,
                    file = "fits/mrkdwn/larks/vr/m2_vr")

        # Warning messages:
				# 	1: Rows containing NAs were excluded from the model. 
				# 	2: There were 3 divergent transitions after warmup. See
				# 	https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
				# 	to find out why this is a problem and how to eliminate them. 
				# 	3: Examine the pairs() plot to diagnose sampling problems


    # :::::::::::::::::::::
   	# M3
   	# :::::::::::::::::::::   
    		m3_vr <- brm(
                  data = larks,
                  family = poisson,
                  formula = counts ~ 0 + Intercept + reach + yearS + (yearS | site),
                  prior = c(prior(normal(2, 0.5), class = b, coef = Intercept), 
                            prior(normal(0, 0.05), class = b),
                            prior(exponential(1), class = sd),
                            prior(lkj(2), class = cor)),
                  chains = 4,
                  cores = 4,
                  iter = CL,
                  warmup = CL/2,
                  seed = 1973,
                  file = "fits/mrkdwn/larks/vr/m3_vr") 

    		

    # :::::::::::::::::::::
  	# M4
   	# :::::::::::::::::::::   
        
        m4_vr <- brm(
                    data = larks,
                    family = poisson,
                    formula = counts ~ 0 + Intercept + reach*yearS + (yearS | site),
                    prior = c(prior(normal(2, 0.5), class = b, coef = Intercept), 
                              prior(normal(0, 0.05), class = b),
                              prior(exponential(1), class = sd),
                              prior(lkj(2), class = cor)),
                    chains = 4,
                    cores = 4,
                    iter = CL,
                    warmup = CL/2,
                    seed = 1973,
                    file = "fits/mrkdwn/larks/vr/m4_vr")

        # Warning messages:
				# 	1: Rows containing NAs were excluded from the model. 
				# 	2: There were 9 divergent transitions after warmup. See
				# 	https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
				# 	to find out why this is a problem and how to eliminate them. 
				# 	3: Examine the pairs() plot to diagnose sampling problems


        m4b_vr <- brm(
                    data = larks,
                    family = poisson,
                    formula = counts ~ 0 + Intercept + reach:yearS + (yearS | site),
                    prior = c(prior(normal(2, 0.5), class = b, coef = Intercept), 
                              prior(normal(0, 0.05), class = b),
                              prior(exponential(1), class = sd),
                              prior(lkj(2), class = cor)),
                    chains = 4,
                    cores = 4,
                    iter = CL,
                    warmup = CL/2,
                    seed = 1973,
                    file = "fits/mrkdwn/larks/vr/m4b_vr")

        # Warning messages:
        # 1: Rows containing NAs were excluded from the model. 
        # 2: There were 9 divergent transitions after warmup. See
        # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
        # to find out why this is a problem and how to eliminate them. 
        # 3: Examine the pairs() plot to diagnose sampling problems


	# =======================
  # Diagnostics (See Appendix A)
  # =======================  
      

  # =======================
  # --- Model Comparison
  # =======================    

  		m0_vr  <- add_criterion(m0_vr, c("loo", "waic"))
      # 7 (5.0%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
      m1_vr   <- add_criterion(m1_vr, c("loo", "waic"))
      # 6 (4.3%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
      m2_vr   <- add_criterion(m2_vr, c("loo", "waic"))
      # 8 (5.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
      m3_vr   <- add_criterion(m3_vr, c("loo", "waic"))
      # 8 (5.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    	
    	m3b_vr   <- add_criterion(m3b_vr, c("loo", "waic"))

      m4_vr   <- add_criterion(m4_vr, c("loo", "waic"))
      # 8 (5.8%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
    
      m4b_vr   <- add_criterion(m4b_vr, c("loo", "waic"))
      # 8 (5.8%) p_waic estimates greater than 0.4. We recommend trying loo instead.
    
    	# All 5 models (M4 & M4b)
      loo_compare( m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, m4b_vr, criterion = "loo") 
			#      elpd_diff se_diff
      # m2_vr    0.0       0.0  
      # m3_vr   -0.3       0.1  
      # m4_vr   -0.6       0.2  
      # m4b_vr  -0.8       0.3  
      # m1_vr  -22.5       8.8  
      # m0_vr  -48.8      17.0  

      # Excluding M4b for publication
      w_loo_vr <- loo_compare( m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, criterion = "loo") 
			#   	elpd_diff se_diff
			# m2_vr   0.0       0.0  
      # m3_vr  -0.3       0.1  
      # m4_vr  -0.6       0.2  
      # m1_vr -22.5       8.8  
      # m0_vr -48.8      17.0  

      rownames(w_loo_vr) <- c('M2', 'M3', 'M4', 'M1', 'M0')


			vr_elpd_diff 	<-	w_loo_vr[, 1:2] |>
                            data.frame() |>
                            rownames_to_column("model") |>
                            mutate(model = fct_reorder(model, elpd_diff, .desc = T)) |>
                            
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
    
    	ggsave(paste0(path,'figs/final/larks/Lark_Models_lvi_Comps_DeltaELPD.jpg'), vr_elpd_diff, width = 3, height = 3, dpi = 300)
    

	# ==========================
  # Parameter summaries
  # ==========================    
    
    # :::::::::::::::::::::::::: 
    # 	M2 -> M4: slope (modest)
    # :::::::::::::::::::::::::: 
    
      bind_rows(
        m2_vr |>
          as_draws_df() |>
          select(b_yearS) |>
          mutate(model = 'M2'),
        
        m3_vr |>
          as_draws_df() |>
          select(b_yearS) |>
          mutate(model = 'M3'),
        
        m4_vr |>
          as_draws_df() |>
          select(b_yearS) |>
          mutate(model = 'M4') 
        
      ) |>
        
        ggplot(aes(x = b_yearS, color = model, fill = model)) +
        stat_halfeye(.width = c(.68, .95),alpha = 0.5) +
        geom_vline(xintercept = 0, linetype = 2) +
        scale_fill_social()  

		# :::::::::::::::::::::
	  # Slope estimates: M2
	  # :::::::::::::::::::::
    
    	m2_vr_pop_slope <- m2_vr |>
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
    
    	ggsave(paste0(path,'figs/final/larks/m2_vr_pop_slope.jpg'), m2_vr_pop_slope, width = 3, height = 3, dpi = 300)


		# :::::::::::::::::::::
    # M4: reach slope 
    # :::::::::::::::::::::

	    get_variables(m4b_vr)

	    m4b_vr_slopes <- m4b_vr |>
	                        as_draws_df() |>
	                        select(starts_with("b_reach")) |>
	                        rename(
	                          B = `b_reachB:yearS`,
	                          C = `b_reachC:yearS`,
	                          D = `b_reachD:yearS`,
	                          E = `b_reachE:yearS`
	                        ) |>
	                        pivot_longer(everything(),
	                                     names_to = 'reach',
	                                     values_to = 'beta') |>
	                        ggplot(aes(x = beta, color = reach, fill = reach)) +
	                        stat_halfeye(.width = c(.68, .95), alpha = 0.5) +
	                        geom_vline(xintercept = 0, linetype = 2) +
	                        scale_color_manual(values = zcols) +
	                        scale_fill_manual(values = zcols) +
	                        xlab(bquote(Beta[3]~(yearS))) +
	                        ylab('Density') +
	                        theme(legend.position = 'none',
	                              axis.title = element_text(size = 12),
	                              axis.text.x = element_text(size = 10),
	                              axis.text.y = element_text(size = 10, face = 'bold')
	                        ) 
	    
	      ggsave(paste0(path,'figs/final/larks/m4b_vr_slopes_x_reach.tiff'), m4b_vr_slopes, width = 3.5, height = 3, dpi = 300)
	        

		# :::::::::::::::::::::
		# Posterior predictions
		# :::::::::::::::::::::
    
      # -------------------  
      # year X reach trends
      # -------------------  
                      
      # This is admittedly tricky on different fronts.
                      
        sites_b <- larks |> filter(reach == 'B') |> pull(site) |> unique()
        sites_c <- larks |> filter(reach == 'C') |> pull(site) |> unique()
        sites_d <- larks |> filter(reach == 'D') |> pull(site) |> unique()
        sites_e <- larks |> filter(reach == 'E') |> pull(site) |> unique()
                      
        range(larks$yearS)
                      
        nd_larks <- crossing(
                      # reach = unique(dz3$reach),
                      site = unique(larks$site),
                      yearS = seq(0, 19),
                      ) |>
                        mutate(
                          reach = case_when(
                            site %in%  sites_b ~'B',
                            site %in%  sites_c ~'C',
                            site %in%  sites_d ~'D',
                            site %in%  sites_e ~'E')
                        )
          # # adjust range of yearS by reach to avoid plotting over areas w/out data           
          nd_larks[nd_larks$reach == 'D' & nd_larks$yearS < 12,]$yearS <- NA
          nd_larks[nd_larks$reach == 'E' & nd_larks$yearS < 10,]$yearS <- NA
                      
          m4b_vr_larks_fit <- fitted(m4b_vr, newdata = nd_larks) |>
                                      bind_cols(nd_larks)
                      
          m4b_vr_larks_c_x_years <- m4b_vr_larks_fit |>
                                        ggplot(aes(x = yearS, y = Estimate, group = site, color = reach, fill = reach)) +
                                        geom_point(data = larks, aes(yearS, counts), color = cbbPalette[2], alpha = 0.25) +
                                        geom_ribbon(aes(ymin = Q2.5, ymax = Q97.5), linewidth = 0, alpha = 0.5) + #fill = cbbPalette[9]
                                        geom_line(linewidth = 0.5) +
                                        scale_fill_manual(values = zcols, name = 'Reach') +
                                        scale_color_manual(values = zcols, name = 'Reach') +
                                        facet_grid(~reach, space = 'free') +
                                        xlab("Year (standardized)") +
                                        ylab('Lark counts') +
                                        theme(legend.position = 'top',
                                              axis.title = element_text(size = 12),
                                              axis.text.x = element_text(size = 10),
                                              axis.text.y = element_text(size = 10, face = 'bold')
                                        )  
                      
          ggsave(paste0(path,'figs/final/larks/m4b_vr_larks_fit.tiff'), m4b_vr_larks_c_x_years, width = 8, height = 3, dpi = 300)
              

				# ------------------
      	# m2_lri x site
       	# ------------------
          
          larks2 <- larks 
          larks2[larks2$reach == 'D' & larks2$yearS < 12,]$yearS <- NA
          larks2[larks2$reach == 'E' & larks2$yearS < 10,]$yearS <- NA
          
          
          
          # --- post-analysis change in site names
          p_larks <- larks2 %>%
            mutate(site = case_when(
              site == 'Sand Island' ~ 'Sandy',
              site == 'Browns Island' ~ 'Brown',
              site == 'Deer Island' ~ 'Lower Deer',
              site == 'Miller' ~ 'Miller Sands',
              site == 'Pillar' ~ 'Pillar Rock',
              TRUE ~ site))
          
          # --- year trends
          m2_vr_post_pred <- fitted(m2_vr, newdata = larks2) |>
                                bind_cols(larks2) |>
                                # --- post-analysis change in site names
                                mutate(site = case_when(
                                  site == 'Sand Island' ~ 'Sandy',
                                  site == 'Browns Island' ~ 'Brown',
                                  site == 'Deer Island' ~ 'Lower Deer',
                                  site == 'Miller' ~ 'Miller Sands',
                                  site == 'Pillar' ~ 'Pillar Rock',
                                  TRUE ~ site)) %>%
            
                                ggplot(aes(x = yearS, y = Estimate)) +
                                
                                geom_point(data = p_larks, aes(yearS, counts), color = cbbPalette[2], alpha = 0.5) +
                                geom_ribbon(aes(ymin = Q2.5, ymax = Q97.5), fill = cbbPalette[12],
                                            linewidth = 0, alpha = 1/2) +
                                geom_line() +
                                #facet_wrap(~site) +
                                facet_wrap(~site, scales = "free_y") +
                                #coord_cartesian(ylim = c(0, 0.5)) +
                                xlab("Year (standardized)") +
                                ylab('lark counts') +
                                theme(legend.position = 'right',
                                      axis.text.x = element_text(size = 12),
                                      axis.text.y = element_text(size = 12)
                                ) 
          
          
          ggsave(paste0(path,'figs/final/larks/m2_vr_post_pred_counts_x_site_300dpi.jpeg'), m2_vr_post_pred, width = 8, height = 8, dpi = 300)
          
          


# ############################
# Appendix A. Model Diagnostics
# ############################
      
  # :::::::::::::::::
  # Convergence
  # :::::::::::::::::

  	fit <- m3_vr   				# m0, m1, m2, m3, m4, m4b
  												# m0_vr, m1_vr, m2_vr, m3_vr, m4_vr, m4b_vr
  												# m2_vr_ar1, m2_vr_ar2, m2_vr_ar3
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
        geom_smooth(alpha = 0.25) + 
        coord_cartesian(xlim = c(0,10), ylim = c(-0.1, 1)) + 
        geom_hline(yintercept = 0, linetype = 'dashed') +
        see::scale_fill_social() +
        see::scale_color_social() +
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
      
      



 

# ############################
# Appendix B. AR evaluations     
# ############################

	# --- Chain length
	CL = 5e3
	# CL = 1e4

	# ==========================
	# M2
	# ==========================
	
		# :::::::::::::::::
    # M2 AR1 
    # :::::::::::::::::
        
      m2_vr_ar1 <- brm(
                    	data = larks,
                    	family = poisson,
                     	formula = counts ~ 0 + Intercept + yearS + (yearS | site) + ar(time = yearS, gr = site, p=1),
                     	prior = c(prior(normal(2, 0.5), class = b, coef = Intercept), 
                                  prior(normal(0, 0.05), class = b, coef = yearS),
                                  prior(exponential(1), class = sd),
                                  prior(lkj(2), class = cor)),
                    	chains = 4,
                     	cores = 4,
                    	iter = CL,
                    	warmup = CL/2,
                     	seed = 1973,
                     	file = "fits/mrkdwn/larks/ar/m2_vr_ar1")

      # Warning: There were 3 divergent transitions after warmup. See
      # https://mc-stan.org/misc/warnings.html#divergent-transitions-after-warmup
      # to find out why this is a problem and how to eliminate them.
      # Warning: Examine the pairs() plot to diagnose sampling problems 
        
                      
      # :::::::::::::::::
      # M2 AR2
      # :::::::::::::::::
      
      m2_vr_ar2 <- brm(
                    data = larks,
                    family = poisson,
                    formula = counts ~ 0 + Intercept + yearS + (yearS | site) + ar(time = yearS, gr = site, p=2),
                    prior = c(prior(normal(2, 0.5), class = b, coef = Intercept), 
                              prior(normal(0, 0.05), class = b, coef = yearS),
                              prior(exponential(1), class = sd),
                              prior(lkj(2), class = cor)),
                    chains = 4,
                    cores = 4,
                    iter = CL,
                    warmup = CL/2,
                    seed = 1973,
                    file = "fits/mrkdwn/larks/ar/m2_vr_ar2")  

      # Warning message:
			# 	Rows containing NAs were excluded from the model. 
      
      # :::::::::::::::::
      # M2 AR3
      # :::::::::::::::::
      
      m2_vr_ar3 <- brm(
                      data = larks,
                      family = poisson,
                      formula = counts ~ 0 + Intercept + yearS + (yearS | site) + ar(time = yearS, gr = site, p=3),
                      prior = c(prior(normal(2, 0.5), class = b, coef = Intercept), 
                                prior(normal(0, 0.05), class = b, coef = yearS),
                                prior(exponential(1), class = sd),
                                prior(lkj(2), class = cor)),
                      chains = 4,
                      cores = 4,
                      iter = CL,
                      warmup = CL/2,
                      seed = 1973,
                      file = "fits/mrkdwn/larks/ar/m2_vr_ar3") 

      # Warning message:
			# 	Rows containing NAs were excluded from the model. 
   
	# =======================
  # Diagnostics (See Appendix A)
  # =======================  
  

	# =======================
  # --- Model Comparisons
  # =======================
        
        # See the following discussion on elpd_diff: https://discourse.mc-stan.org/t/loo-comparison-in-reference-to-standard-error/4009  
        
        m2_vr_ar1   <- add_criterion(m2_vr_ar1, c("loo", "waic"))
        # 1: Found 5 observations with a pareto_k > 0.7 in model 'm2_rp_ar1'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        # 2:  17 (12.2%) p_waic estimates greater than 0.4. We recommend trying loo instead.
        
        m2_vr_ar2   <- add_criterion(m2_vr_ar2, c("loo", "waic"))
        # 1: Found 7 observations with a pareto_k > 0.7 in model 'm2_rp_ar2'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        # 2: 19 (13.7%) p_waic estimates greater than 0.4. We recommend trying loo instead. 
        
        m2_vr_ar3   <- add_criterion(m2_vr_ar3, c("loo", "waic"))
        # Found 14 observations with a pareto_k > 0.7 in model 'm2_rp_ar3'. We recommend to set 'moment_match = TRUE' in order to perform moment matching for problematic observations.  
        #2: 20 (14.4%) p_waic estimates greater than 0.4. We recommend trying loo instead.
        
        
        loo_compare(m2_vr, m2_vr_ar1, m2_vr_ar2, m2_vr_ar3, criterion = "loo") 
       	#       elpd_diff se_diff
				# m2_vr       0.0       0.0  
				# m2_vr_ar1  -3.6       1.7  
				# m2_vr_ar2 -10.3       3.3  
				# m2_vr_ar3 -22.9       9.2  


