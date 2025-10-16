# ############################
# libraries
# ############################

library(tidyverse)
library(readxl)


theme_set(theme_bw())

cbbPalette <- c("#cccccc", "#000000", "#F0E442", "#E69F00", "#D55E00", "#a50f15", "#56B4E9", "#0072B2", "#009E73", "#006d2c", "#CC79A7","#756bb1")

zcols <- c("#006d2c","#756bb1", "#0072B2","#E69F00")

# ###############################
# Sections
# --------------
# Section I. Lark-NDVI violins
# Section II. Brown Island

# ###############################


# ###############################
# Section I. Lark-NDVI violins
# ###############################

  # ::::::::::::::::::::::::::::
  # path/workspace
  # ::::::::::::::::::::::::::::
    path = paste0(getwd(),'/')
    
    WorkSpace = 'workspaces/BUDM_Lark-NDVI_Violins.RData'
    
    # load(paste0(path,WorkSpace))
    
    
    # save.image(paste0(path,WorkSpace))  


library(readxl)


d <- read_xlsx(paste0(path,'../data/kyle_sean_analysis/SHLA_NDVI_values.xlsx'))

# --- global mean +/- SD & range
d %>%
  summarize(mean = mean(NDVI),
            sd = sd(NDVI),
            min = min(NDVI),
            max = max(NDVI))
  
#      mean    sd       min   max
#     <dbl> <dbl>     <dbl> <dbl>
#   1 0.160 0.129 -0.000614 0.563

# --- Table 1
d.s <- d %>%
          group_by(Reach) %>%
          summarize(mean = mean(NDVI),
                    sd = sd(NDVI),
                    min = min(NDVI),
                    max = max(NDVI),
                    median = median(NDVI),
                    mad = mad(NDVI))

# Reach   mean     sd       min    max median    mad
# <chr>  <dbl>  <dbl>     <dbl>  <dbl>  <dbl>  <dbl>
# 1 B     0.175  0.140   0.0171   0.525  0.129  0.127 
# 2 C     0.158  0.112   0.0298   0.563  0.129  0.0752
# 3 D     0.0845 0.0460  0.0335   0.240  0.0795 0.0252
# 4 E     0.0406 0.0444 -0.000614 0.0877 0.0348 0.0525



Fig4_LarkNDVI_Violins <- d %>%
  
                          ggplot(aes(Reach, NDVI, fill = Reach)) +
                            geom_violin(aes(color = Reach), alpha = 0.5, linewidth = 0.2, trim = FALSE) +
                            geom_linerange(data = d.s, aes(x = Reach, y = mean, ymin = mean-sd, ymax = mean+sd, color = Reach), linewidth = 0.52) +
                            geom_point(data = d.s, aes(x = Reach, y = mean, color = Reach), size = 1.5) +
                            # geom_linerange(data = d.s, aes(x = Reach, y = median, ymin = median-mad, ymax = median+mad, color = Reach), linewidth = 0.52) +
                            # geom_point(data = d.s, aes(x = Reach, y = median, color = Reach), size = 1.5) +
                            scale_fill_manual(values = zcols) +
                            scale_color_manual(values = zcols) +
                            ylim(0,0.6) +
                            ylab(bquote(NDVI[italic(L)])) +
                            coord_flip() + 
                          theme(legend.position = 'top',
                                axis.title = element_text(size = 12),
                                axis.text.x = element_text(size = 10),
                                axis.text.y = element_text(size = 10)
                          ) 

  
ggsave(paste0(path,'figs/final/larks-ndvi/Fig4_LarkNDVI_Violins_10_8_25.tiff'), Fig4_LarkNDVI_Violins, width = 4, height = 3, dpi = 300)



          
# ###############################
# Section II. Brown Island
# ###############################


  # ::::::::::::::::::::::::::::
  # path/workspace
  # ::::::::::::::::::::::::::::
  
    path = paste0(getwd(),'/')
    
    WorkSpace = 'workspaces/BUDM_Lark-NDVI_BrownIsland.RData'
    
    # load(paste0(path,WorkSpace))
    
    
    # save.image(paste0(path,WorkSpace))  
    
    
    library(tidyverse)
    library(readxl)
    library(viridis)
    
    # ==========================
    # Data probe
    # ==========================
    
    # --- placement times
    dps <- read_tsv(file=paste0(path,'../data/kyle_sean_analysis/SHLA_Placements_x_year_LongFormat.xlsx'))
    
    
    # --- initial file 
    # d <- full_join(
    #       read_xlsx(paste0(path,'../data/brown_island/fwbrownislandlarkndvianalysis/Lark_Brown_Island_NDVI_Landsat_8.xlsx'), 
    #                sheet = '2013') %>%
    #       select(index:AREA) %>%
    #       select(-c(AREA)) %>%
    #       #mutate(index)
    #       rowwise() %>%
    #       mutate(NDVI = max(c_across(-index))),
    #       
    #       read_xlsx(paste0(path,'../data/brown_island/fwbrownislandlarkndvianalysis/Lark_Brown_Island_NDVI_Landsat_8.xlsx'), 
    #                 sheet = '2013'), 
    #       by = 'index') %>%
    #       ungroup() %>%
    #       select(index, AREA, TSP, NDVI, Easting, Northing) %>%
    #       rename_all(tolower) %>%
    #       mutate(bird = 1:n()) %>%
    #       select(bird, area, tsp, ndvi, easting, northing)
    
    
    
    # ==========================
    # Iteratively read in sheets (for loop)
    # ==========================
    
    # --- batch import (loop version)
    sheet_names <- excel_sheets(paste0(path,'../data/brown_island/fwbrownislandlarkndvianalysis/Lark_Brown_Island_NDVI_Landsat_8.xlsx'))
    
    
    for(i in 1:length(sheet_names)){
      
      #d <- process_sheets(sheet_names[i])
      
      d <- read_xlsx(paste0(path,'../data/brown_island/fwbrownislandlarkndvianalysis/Lark_Brown_Island_NDVI_Landsat_8.xlsx'), 
                  sheet = sheet_names[i]) %>%
            select(index:AREA) %>%
            select(-c(AREA)) 
      
      if(ncol(d) > 1){
            
        d <- d %>%
              rowwise() %>%
              mutate(NDVI = max(c_across(-index)))
      }else{
        
        d <- d %>%
              mutate(NDVI = 0)
      }
      
      d2 <- full_join(d,
              d2 <- read_xlsx(paste0(path,'../data/brown_island/fwbrownislandlarkndvianalysis/Lark_Brown_Island_NDVI_Landsat_8.xlsx'), 
                  sheet = sheet_names[i]), by = 'index') %>%
              ungroup() %>%
              #select(index, AREA, TSP, NDVI, Easting, Northing) %>% # not all sheets have easting & northing
              select(index, Patch, AREA, TSP, NDVI) %>%
              rename_all(tolower) %>%
              mutate(bird = 1:n()) %>%
              #select(bird, area, tsp, ndvi, easting, northing) %>%
              select(bird, patch, area, tsp, ndvi) %>%
              #filter(easting > 0 & northing > 0) %>%
              mutate(year = sheet_names[i]) %>%
              relocate(year)
      
      
      if(i == 1){
        dd <- d2 %>% mutate(patch = as.numeric(patch))
      }else{
        dd <- bind_rows(dd, d2)
      }
      
    } # --- end of sheet loop
      
    
    brownisl_lark_s_x_t <- dd %>% mutate(year = as.numeric(year))
    
    
    summary(brownisl_lark_s_x_t)
    #     year           bird           patch            area            tsp              ndvi       
    # Min.   :2012   Min.   : 1.00   Min.   :1.000   Min.   : 0.00   Min.   : 0.000   Min.   :0.0000  
    # 1st Qu.:2014   1st Qu.: 7.00   1st Qu.:2.000   1st Qu.:38.91   1st Qu.: 2.000   1st Qu.:0.0997  
    # Median :2017   Median :14.00   Median :3.000   Median :42.38   Median : 4.000   Median :0.1580  
    # Mean   :2017   Mean   :14.16   Mean   :2.452   Mean   :41.25   Mean   : 4.505   Mean   :0.1606  
    # 3rd Qu.:2020   3rd Qu.:20.50   3rd Qu.:3.000   3rd Qu.:51.46   3rd Qu.: 7.000   3rd Qu.:0.2127  
    # Max.   :2023   Max.   :36.00   Max.   :4.000   Max.   :59.72   Max.   :16.000   Max.   :0.4980  
    #                                NA's   :14                      NA's   :14                       
    
    # where are the TSP NAs (all 2012) - these must be the birds Sean said were missing coordinates
    
    brownisl_lark_s_x_t %>% filter(is.na(tsp))
    
    
    brownisl_lark_s_x_t %>% filter(year == 2012) %>% print(n=33)
    
    # ==========================
    # Plots
    # ==========================
      # Comments from Kyle based on 10/01/25 meeting w/ Kyle, Sean, & I
      # 1)  Try constraining ndvi range to improve visualization:
            range(brownisl_lark_s_x_t.s$ndvi_med)
      #     0.0000000 0.3454047
      # 2)  Exclude 2012 data - the lack of ndvi values is misleading
      # 3)  Add 2012 placement event vertical line
      # 4)  Nudger 2014 & 2019 placement events to the left by < 1 yr (occurred in Oct.- Nov. of the preceeding year)
      # 
      depositions <- tibble(year = c(2012, 2013.5, 2018.5)) # while the placements happen in Oct.- Nov, they happen ~ 5-6 months before the bird surveys. So, 0.5 rather than 0.75 ot 0.8
      
      # ------------------------
      # Bird x soil age x time
      # ------------------------
    
        brownisl_lark_s_x_t.s <- brownisl_lark_s_x_t %>%
                                      drop_na(tsp) %>%
                                      group_by(year, tsp) %>%
                                      reframe(
                                        N = n(),
                                        density = N/area,
                                        ndvi_med = median(ndvi))
                                      
        # --- N                               
      
        BI_lark_distributions_space_time_N <- brownisl_lark_s_x_t.s %>%
                                                  ggplot(aes(year, tsp, size = N, color = ndvi_med)) +
                                                  geom_point() +
                                                  scale_color_viridis(direction = -1, limits = c(0,0.35), name = 'NDVI') +
                                                  scale_x_continuous(n.breaks = 12) + 
                                                  #scale_x_continuous(limits = seq(2012,2023)) +
                                                  # geom_vline(data = subset(dps,deposition == 'Upland' & site == 'Brown'), aes(xintercept = year), linetype = 'dashed')+
                                                  geom_vline(data = depositions, aes(xintercept = year), linetype = 'dashed')+
                                                  ylab('Patch age (years)') +
                                                  xlab('Years') +
                                                  theme(legend.position = 'top',
                                                        axis.title = element_text(size = 11),
                                                        axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
                                                        axis.text.y = element_text(size = 9)
                                                  ) 
      
        ggsave(paste0(path,'./figs/final/larks/BI_lark_distributions_space_time_N.tiff'), BI_lark_distributions_space_time_N, width = 5.5, height = 4, dpi = 150)
      
        # --- density
        BI_lark_distributions_space_time_Density <- brownisl_lark_s_x_t.s %>%
                                                      filter(year > 2012) %>%
                                                      ggplot(aes(year, tsp, size = density, color = ndvi_med)) +
                                                      geom_point() +
                                                      scale_color_viridis(direction = -1, limits = c(0,0.35), name = 'NDVI') +
                                                      scale_x_continuous(n.breaks = 12) + 
                                                      #scale_x_continuous(limits = seq(2012,2023)) +
                                                      #geom_vline(data = subset(dps,deposition == 'Upland' & site == 'Brown'), aes(xintercept = year), linetype = 'dashed') +
                                                      geom_vline(data = depositions, aes(xintercept = year), linetype = 'dashed')+
                                                      ylab('Patch age (years)') +
                                                      xlab('Years') +
                                                      theme(legend.position = 'top',
                                                            axis.title = element_text(size = 11),
                                                            axis.text.x = element_text(size = 9, angle = 45, hjust = 1),
                                                            axis.text.y = element_text(size = 9)
                                                      ) 
                                                
      
      
      
        ggsave(paste0(path,'./figs/final/larks/BI_lark_distributions_space_time_Density.tiff'), BI_lark_distributions_space_time_Density, width = 5.5, height = 4, dpi = 150)
      
      # ------------------------
      # NDVI x time x patch
      # ------------------------
    
        ndvi_x_time_x_patch <- brownisl_lark_s_x_t %>%
                                              drop_na(patch) %>%
                                              group_by(year, patch, tsp) %>%
                                              summarise(ndvi_med = median(ndvi)) %>%
                                              
                                              ggplot(aes(year, ndvi_med)) +
                                                  geom_point() +
                                                  geom_line() +
                                                  facet_wrap(~patch)
    
        ggsave(paste0(path,'./figs/final/larks/ndvi_x_time_x_patch.tiff'), ndvi_x_time_x_patch, width = 4, height = 4, dpi = 150)
        
      # ------------------------
      # patch size
      # ------------------------   
        patch_area_x_time <- brownisl_lark_s_x_t %>%
                              drop_na(patch) %>%
                              group_by(patch, year) %>%
                              distinct(area) %>% 
                              drop_na() %>%
                              ggplot(aes(year, area)) +
                                geom_point() +
                                geom_line() +
                                facet_wrap(~patch)
        
        ggsave(paste0(path,'./figs/final/larks/patch_area_x_time.tiff'), patch_area_x_time, width = 4, height = 4, dpi = 150)
        
        
        
      # ==========================
      # Iteratively read in sheets (purrr)
      # ==========================
      
    # --- batch import (purrr version)
    
     
    process_sheets <- function(sheet_name){
      
      full_join(
        read_xlsx(paste0(path,'../data/brown_island/fwbrownislandlarkndvianalysis/Lark_Brown_Island_NDVI_Landsat_8.xlsx'), 
                  sheet = sheet_name) %>%
          select(index:AREA) %>%
          select(-c(AREA)) %>%
          #mutate(index)
          rowwise() %>%
          mutate(NDVI = max(c_across(-index))),
        
        read_xlsx(paste0(path,'../data/brown_island/fwbrownislandlarkndvianalysis/Lark_Brown_Island_NDVI_Landsat_8.xlsx'), 
                  sheet = sheetname), 
        by = 'index') %>%
        ungroup() %>%
        select(index, AREA, TSP, NDVI, Easting, Northing) %>%
        rename_all(tolower) %>%
        mutate(bird = 1:n()) %>%
        select(bird, area, tsp, ndvi, easting, northing) #%>%
        #mutate(year = sheetname)

    }
      
      
    
    combined_data_frame <- purrr::map_dfr(sheet_names, process_sheets)
      
   