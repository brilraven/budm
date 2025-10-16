# ############################
# libraries
# ############################

library(tidyverse)
library(readxl)
library(see) # color palettes


theme_set(theme_bw())
cbbPalette <- c("#cccccc", "#000000", "#F0E442", "#E69F00", "#D55E00", "#a50f15", "#56B4E9", "#0072B2", "#009E73", "#006d2c", "#CC79A7","#756bb1")


# ###############################
# path/workspace
# ###############################

#setwd("C:/Users/g2pmecjl/OneDrive - US Army Corps of Engineers/Desktop/RSM_BUDM - working docs/FY24 Phase 3 - BUDM Stakeholders/Stakeholder Matrices")


path = paste0(getwd(),'/')

data_in = paste0(path,'../data/workshops/empa_feedback/')
data_out = paste0(path,'../data/workshops/')
# 
# WorkSpace = 'workspaces/BUDM_FunctionIndicatorWorkshop2025_6_27_25.RData'

# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  



# ############################
# Appendix A. Function rankings
# Appendix B. EMPA matrix import
# Appendix C. NA vs. Zero
# Appendix D. Bertrand - Chanda Version Checks
# ############################



#	############################
# Summaries
# ############################
# The summary sections rely on the datasets created in appendices A & B.

  
  # =======================
  # Function scores
  # ======================= 

  	# Labelled version for in-house review/checking
  	#d_Fs <- read_tsv('../data/workshops/stakeholder_function_scores_6_17_25.tsv')

    # Anonymous version for public release
    d_FsA <- read_tsv(paste0(data_out,'stakeholder_function_scores_Anon_6_27_25.tsv'))

  	d_Fs.s <- d_FsA	%>%
					         	group_by(Ecofunction) %>%
					      		summarise(
							      			total = sum(Score),
							           	mean = mean(Score),
							           	std = sd(Score),
							           	N = n(),
							           	se = std/sqrt(n())) %>%
					          	arrange(-mean) %>%
					          	mutate(Ecofunction = fct_reorder(Ecofunction, mean)) 
      
    EF_Ranks.s_plot <- ggplot(d_Fs.s, aes(Ecofunction, mean)) +
                        geom_point(size = 2) +
                       	geom_linerange(aes(ymin = mean - se, ymax = mean + se)) +
                       	coord_flip() +
          	            xlab("Functions") +
                   			ylab('Score') +
                       	theme(
                       		plot.title = element_text(size = 11, face = 'bold'),
                       		axis.title = element_text(size = 9, face = 'bold'),
                         	axis.text = element_text(size = 8, face = 'bold'))

    ggsave('./figs/final/stakeholder/FuncRanks_x_Stakeholders.tiff', EF_Ranks.s_plot, width = 4, height = 5, dpi = 300)
      
  # =======================
  # Indicator scores x EFs
  # ======================= 

  # Labelled version for in-house review/checking
  # stakeholder_tbl <- read_tsv('../data/workshops/stakeholder_matrices_6_17_25.tsv') %>%

  # Anonymous version for public release
  stakeholder_tbl <- read_tsv(paste0(data_out,'stakeholder_matrices_Anon_6_27_25.tsv')) %>%
                              pivot_longer(
                                        cols = "Water Quality":"Wave Action",
                                        names_to = "Indicator",
                                        values_to = "Score") %>%
                              # --- abbreviate names (for plott9ng)
                        	     mutate(
                        				    Indicator = case_when(
                                                    Indicator == 'Marsh Vegetation Distribution/ Diversity/ Invasives' ~ 'Veg. Community (A/D/N)',
                                                    Indicator == 'Benthic Infauna Abundance/ Diversity' ~ 'Benthic Community (A/D)',
                                                    Indicator == 'General Habitat Condition' ~ 'Habitat Condition',
                                                    Indicator == 'General Community Composition (eDNA)' ~ 'Community Composition',
                                                    Indicator == 'Crab Abundance/ Diversity' ~ 'Crab (A/D)',
                                                    Indicator == 'Fish Abundance/ Diversity' ~ 'Fish (A/D)',
                                                    Indicator == 'Bivalve Abundance/Diversity' ~ 'Bivalve (A/D)',
                                                    # Removed indicator == 'Matrix Habitat Evaluation (CEERP)' ~ 'ceerp matrix',
                                                    .default = Indicator))
  	#	:::::::::::::::::::::
  	#	Summarize: across all indicators
  	#	:::::::::::::::::::::
  	  
  		# --- summarize 
      stakeholder_tbl.s <- stakeholder_tbl %>%
        			   									group_by(Indicator) %>%
        			                  	summarise(
        			                  				total = sum(Score),
        			                        	mean = mean(Score),
        			                         	std = sd(Score),
        			                        	N = n(),
        			                         	se = std/sqrt(n())) %>%
        			                  	arrange(-mean) %>%
        			                  	mutate(
        			                  		Indicator = fct_reorder(Indicator, mean),
        			                   		Group = 'All Functions')


		#	:::::::::::::::::::::
  	#	Across top 5 functions
  	#	:::::::::::::::::::::
  		
  		Top5Funcs <- d_Fs.s$Ecofunction[1:5]

  		# --- summarize 
  		stakeholder_tbl_Top5.s <- stakeholder_tbl %>%
          												filter(Ecofunction %in% Top5Funcs) %>%
          												group_by(Indicator) %>%
                               		summarise(
                               						total = sum(Score),
                                         	mean = mean(Score),
                                        	std = sd(Score),
                                         	N = n(),
                                        	se = std/sqrt(n())) %>%
                                	arrange(-mean) %>%
                                 	mutate(
                                 			Indicator = fct_reorder(Indicator, mean),
                                     	Group = 'Top 5 Functions')

     #	:::::::::::::::::::::
  		#	Together
  		#	:::::::::::::::::::::

  		
      IndicatorRanks_All_vs_Top5_plot <- bind_rows(stakeholder_tbl.s, stakeholder_tbl_Top5.s) |>
                                            ggplot(aes(Indicator, mean, color = Group)) +
                                              geom_point(size = 2, position = position_dodge(width = 0.9)) +
                                              geom_linerange(aes(ymin = mean - se, ymax = mean + se), position = position_dodge(width = 0.9)) +
                                              scale_color_manual(values = cbbPalette[c(2,8)], name = ' ') +
                                              coord_flip(ylim = c(0,3)) +
                                              xlab("Indicators") +
                                              ylab("Score") +
                                              theme(
                                                    legend.position = 'top',
                                                    plot.title = element_text(size = 11, face = 'bold'),
                                                    axis.title = element_text(size = 9, face = 'bold'),
                                                    axis.text = element_text(size = 8, face = 'bold'))

      ggsave('./figs/final/stakeholder/IndicatorRanks_All_vs_Top5_plot.tiff', IndicatorRanks_All_vs_Top5_plot, width = 5.5, height = 5.5, dpi = 300)
  


	# =======================
  # Indicator scores from top 5 EFs
  # ======================= 

  	# figure is finished in inkscape to hide x-axis titles
      fig4_Top5_indicator_Boxplots <- stakeholder_tbl |>
                                        filter(Ecofunction %in% Top5Funcs) |>
                                        
                                        ggplot(aes(Indicator, Score, fill = Ecofunction)) +
                                        geom_boxplot() +
                                        scale_fill_manual(values = cbbPalette[c(1,4,8,10,12)], name = 'Functions') +
                                        facet_wrap(~Indicator, scales="free_x",axes="all",axis.labels="all_y") +
                                        xlab('Indicators') +
                                        ylab('Score') +
                                        theme(
                                          legend.position = 'top',
                                          legend.title = element_text(size = 11, face = 'bold'),
                                          axis.text.y = element_text(size = 7),
                                          axis.title = element_text(size = 11, face = 'bold'),
                                          strip.text = element_text(size = 8, , face = 'bold'), 
                                          axis.text.x = element_blank())

      ggsave('./figs/final/stakeholder/fig4_Top5_indicator_Boxplots_6_27_25.tiff', fig4_Top5_indicator_Boxplots, width = 9, height = 7, dpi = 300)
      
  		
# ############################
# Appendix A. Function rankings
# ############################

# Stakeholders added functions independently, which resulted in too many differences across the matrices to batch import.
# Each stakeholder's matrix has to be read in manually, checked againsts the master list (of ecofunctions), and modified 
# accordingly. 

  # ==========================
  # Define master eco-function list
  # ==========================   
  # The final set of Ecosystem Functions (EFs) included:

  Fmaster <- c(
            "bird habitat",
            "carbon sequestration",
            "lamprey habitat",
            "nekton habitat",           
            "nursery habitat",           
            "nutrient cycling",
            "primary production",
            "protected species support",
            "recreation",
            "secondary production",
            "shellfish support",
            "slr amelioration",
            "stability",
            "support vascular plants",
            "wildlife support")
  
length(Fmaster)
15

# The following EFs were renamed:
    'sediment retention' -> 'stability'
    '(aquatic/fish) nursery habitat' -> 'nursery habitat'
    'recreation opportunities' ->  'recreation'
    'stability/ longevity/ erosion of site' -> 'stability'

    # ==========================
    # Eco-function notes
    # ==========================   
    
      # ::::::::::::::::::::::::
      # Removed
      # ::::::::::::::::::::::::
    
    
        # 'shoreline stabilization' - Seen as redundant w/ sediment retention. Both serve to stabilize an area or physical feature.
        #                             If a stakeholder, like WDNR, included more than one category of stabilization in their EFs, and
        #                             there were redundancies in the indicator columns, we kept the highest scores. For example, with WNDR
        #                             sediment retention had 5 indicators and shoreline stabilization had 2, both of which were also indicators
        #                             for sediment retention. In this case sediment retention was renamed 'stability' and we simply removed
        #                             the shoreline stabilization, since it did not rely on novel indicators and their values were ranked lower than
        #                             those for sediment retention. 

  # ==========================
  # M1: WDNR
  # ==========================
  # was previously referred to as DNR, but changed to WDNR (Washington Dept. of Nat. Res.)
    
    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::  
    Fr1 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_JHuinker_WDNR.xlsx'), sheet = 'MASTER_MATRIX', range = "B1:C17") %>%
              slice(-1) %>%
              mutate_at(1, ~ as.numeric(.)) %>%
              replace(is.na(.), 0) %>%
              rename(score = '...1',
                     ecofunction = '...2') %>%
              mutate(group = 'WDNR',
                     ecofunction = tolower(ecofunction)) %>%
              mutate(
                ecofunction = case_when(
                  ecofunction == 'sediment retention'~ 'stability',       
                  ecofunction == '(aquatic/fish) nursery habitat' ~ 'nursery habitat',
                  .default = ecofunction)) %>%
              relocate(group) %>%
              relocate(score, .after = ecofunction) 
    
    # --- Functions
    f <- Fr1 %>% pull(ecofunction) %>% unique() %>% sort()
    
    
    # Missing
    setdiff(Fmaster, f)
    "lamprey habitat"
    
    # Added, determined to be not applicable
    setdiff(f, Fmaster)
    "shoreline stabilization"
    
    # ::::::::::::::::::::::::
    # Create new master EF tibble
    # ::::::::::::::::::::::::  
    
      dFuncs <- Fr1 %>%
                filter(ecofunction != 'shoreline stabilization') %>%  # --- remove flagged ecofunctions 
                add_row(group = 'WDNR', ecofunction = 'lamprey habitat') %>% # --- add missing ecofunctions 
                replace(is.na(.), 0)
          
    # ==========================
    # M2: WDFW
    # ==========================
    
      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
      
        Fr2 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_LBrown_WDFW.xlsx'), sheet = 'MASTER_MATRIX', range = "B3:C18") %>%
                  rename(score = '...1',
                         ecofunction = '...2') %>%
                  mutate_at(1, ~ as.numeric(.),) %>%
                  mutate(score = replace_na(score, 0),
                         group = 'WDFW',
                         ecofunction = tolower(ecofunction)) %>%
                  mutate(
                    ecofunction = case_when(
                      ecofunction == 'sediment entrainment'~ 'stability',
                      ecofunction == 'recreation opportunities' ~ 'recreation',
                      .default = ecofunction)) %>%
                  
                  relocate(group) %>%
                  relocate(score, .after = ecofunction)
    
      # --- Functions
      f <- Fr2 %>% pull(ecofunction) %>% unique() %>% sort()
      
      
      # Missing
      setdiff(Fmaster, f)
      # character(0)
      
      # Added, determined to be not applicable
      setdiff(f, Fmaster)
      # character(0)
   
      # ::::::::::::::::::::::::
      # Bind new tibble
      # ::::::::::::::::::::::::  
      
      dFuncs <- bind_rows(
                dFuncs,
                Fr2)
      
    # ==========================
    # M3: NOAA
    # ==========================
    
      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
      # Note - NOAA representative updated their input
      # Fr3 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_MAGEL_NOAA.xlsx', sheet = 'MASTER_MATRIX', range = "B2:C13") %>%
      
      Fr3 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_MAGEL_NOAA_adjusted.xlsx'), sheet = 'MASTER_MATRIX', range = "B2:C13") %>%
                rename(score = 'FUNCTION SCORE   (i.e., 1 to 5, with 5 being of highest importance)',
                       ecofunction = 'MASTER MATRIX') %>%
                mutate_at(1, ~ as.numeric(.),) %>%
                mutate(score = replace_na(score, 0),
                       ecofunction = tolower(ecofunction),
                       group = 'NOAA') %>%
                relocate(group) %>%
                relocate(score, .after = ecofunction)
    
      # --- Functions
      f <- Fr3 %>% pull(ecofunction) %>% unique() %>% sort()
      
      
      # Missing
      setdiff(Fmaster, f)
      # "carbon sequestration" "lamprey habitat"      "recreation"           "stability" 
      
      # Added, determined to be not applicable
      setdiff(f, Fmaster)
      # character(0)
      
      
      # ::::::::::::::::::::::::
      # Bind new tibble
      # ::::::::::::::::::::::::  
      
      dFuncs <- bind_rows(
                     dFuncs,

                     Fr3 %>%
                      add_row(group = 'NOAA', ecofunction = c("carbon sequestration", 'lamprey habitat', "recreation", "stability")) %>% # --- add missing ecofunctions 
                      replace(is.na(.), 0))
      
      
    # ==========================
    # M4: CREST
    # ==========================
      
      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
      
      Fr4 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_CREST_rev1.xlsx'), sheet = 'MASTER_MATRIX', range = "B3:C14") %>%
              rename(score = '...1',
                     ecofunction = '...2') %>%
              mutate_at(1, ~ as.numeric(.),) %>%
              mutate(score = replace_na(score, 0),
                     ecofunction = tolower(ecofunction),
                     group = 'CREST') %>%
              relocate(group) %>%
              relocate(score, .after = ecofunction)
    
        # --- Functions
        f <- Fr4 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "carbon sequestration" "lamprey habitat"      "recreation"           "stability"      
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
      # ::::::::::::::::::::::::
      # Bind new tibble
      # ::::::::::::::::::::::::  
      
        dFuncs <- bind_rows(
          dFuncs,
          Fr4 %>%
            add_row(group = 'CREST', ecofunction = c("carbon sequestration", 'lamprey habitat', "recreation", "stability")) %>% # --- add missing ecofunctions 
            replace(is.na(.), 0))
        
    # ==========================
    # M5: BPA
    # ==========================

      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
      
    
      Fr5 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_AWhiting_BPA.xlsx'), sheet = 'MASTER_MATRIX', range = "B3:C16") %>%
                rename(score = '...1',
                       ecofunction = '...2') %>%
                mutate_at(1, ~ as.numeric(.),) %>%
                mutate(score = replace_na(score, 0),
                       group = 'BPA',
                       ecofunction = tolower(ecofunction),
                       ecofunction = recode(ecofunction,'sediment retention' = 'stability')) %>%  # NEW, 6-13-25, minor mod.) %>%
                relocate(group) %>%
                relocate(score, .after = ecofunction)
    
        # --- Functions
        f <- Fr5 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "lamprey habitat"      "recreation"   
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        
        # ::::::::::::::::::::::::
        # Bind new tibble
        # ::::::::::::::::::::::::
        
        dFuncs <- bind_rows(
          dFuncs,
          Fr5 %>%
            add_row(group = 'BPA', ecofunction = c('lamprey habitat', "recreation")) %>% # --- add missing ecofunctions 
            replace(is.na(.), 0))
        
        
        
    # ==========================
    # M6: USGS
    # ==========================

      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
      
      
      Fr6 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_AHansen_USGS.xlsx'), sheet = 'MASTER_MATRIX', range = "B2:C14") %>%
              rename(score = 'FUNCTION SCORE   (i.e., 1 to 5, with 5 being of highest importance)',
                     ecofunction = 'MASTER MATRIX') %>%
              mutate_at(1, ~ as.numeric(.),) %>%
              mutate(score = replace_na(score, 0),
                     group = 'USGS',
                     ecofunction = tolower(ecofunction),
                     ecofunction = recode(ecofunction,"stability/ longevity/ erosion of site" = 'stability')) %>% # NEW, 6-13-25, minor mod.)
              relocate(group) %>%
              relocate(score, .after = ecofunction)
    
        # --- Functions
        f <- Fr6 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        #"carbon sequestration" "lamprey habitat"      "recreation"  
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # ::::::::::::::::::::::::
        # Bind new tibble
        # ::::::::::::::::::::::::  
        
        dFuncs <- bind_rows(
          dFuncs,
          Fr6 %>%
            add_row(group = 'USGS', ecofunction = c('carbon sequestration', 'lamprey habitat', "recreation")) %>% # --- add missing ecofunctions 
            replace(is.na(.), 0))
        
    # ==========================
    # M7: ODFW
    # ==========================
      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
     
        
        Fr7 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_DAndrea_ODFW.xlsx'), sheet = 'MASTER_MATRIX', range = "B1:C15") %>%
                slice(-1) %>%
                rename(score = '...1',
                       ecofunction = '...2') %>%
                mutate_at(1, ~ as.numeric(.),) %>%
                mutate(score = replace_na(score, 0),
                       group = 'ODFW',
                       ecofunction = tolower(ecofunction)) %>% # NEW, 6-13-25, minor mod.)
                relocate(group) %>%
                relocate(score, .after = ecofunction)
        
        # --- Functions
        f <- Fr7 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "lamprey habitat" "stability"    
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # ::::::::::::::::::::::::
        # Bind new tibble
        # ::::::::::::::::::::::::  
        
          dFuncs <- bind_rows(
            dFuncs,
            Fr7 %>%
              add_row(group = 'ODFW', ecofunction = c('lamprey habitat','stability')) %>%
              replace(is.na(.), 0))
          
          
    # ==========================
    # M8: TEP
    # ==========================
      
      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
      
      
      Fr8 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_TEP_YJ.xlsx'), sheet = 'MASTER_MATRIX', range = "B1:C13") %>%
                slice(-1) %>%
                rename(
                      score = '...1',
                      ecofunction = '...2') %>%
                mutate_at(1, ~ as.numeric(.),) %>%
                mutate(score = replace_na(score, 0),
                       group = 'TEP',
                       ecofunction = tolower(ecofunction)) %>%
                relocate(group) %>%
                relocate(score, .after = ecofunction)
    
          # --- Functions
          f <- Fr8 %>% pull(ecofunction) %>% unique() %>% sort()
          
          # Missing
          setdiff(Fmaster, f)
          # "carbon sequestration" "lamprey habitat"      "recreation"           "stability"  
          
          # Added, determined to be not applicable
          setdiff(f, Fmaster)
          # character(0)
          
          # ::::::::::::::::::::::::
          # Bind new tibble
          # ::::::::::::::::::::::::  
          
          dFuncs <- bind_rows(
            dFuncs,
            Fr8 %>%
              add_row(group = 'TEP', ecofunction = c('carbon sequestration', 'lamprey habitat', 'recreation', "stability")) %>% # --- add missing ecofunctions 
              replace(is.na(.), 0))
          
    # ==========================
    # M9: LCEP
    # ==========================
          
      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
     
      # --- pull out ecofunction importance (if present)
      
      Fr9 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_CCorbett_LCEP-update.xlsx'), sheet = 'MASTER_MATRIX', range = "B1:C13") %>%
               slice(-1) %>%
               rename(score = '...1',
                     ecofunction = '...2') %>%
                mutate_at(1, ~ as.numeric(.),) %>%
                mutate(score = replace_na(score, 0),
                     group = 'LCEP',
                     ecofunction = tolower(ecofunction)) %>%
                relocate(group) %>%
                relocate(score, .after = ecofunction)
          
          
          # --- Functions
          f <- Fr9 %>% pull(ecofunction) %>% unique() %>% sort()
          
          # Missing
          setdiff(Fmaster, f)
          # "carbon sequestration" "lamprey habitat"      "recreation"           "stability"  
          
          # Added, determined to be not applicable
          setdiff(f, Fmaster)
          # character(0)
          
          # ::::::::::::::::::::::::
          # Bind new tibble
          # ::::::::::::::::::::::::  
          
          
          dFuncs <- bind_rows(
            dFuncs,
            Fr9 %>%
              add_row(group = 'LCEP', ecofunction = c('carbon sequestration', 'lamprey habitat', 'recreation', "stability")) %>% # --- add missing ecofunctions 
              replace(is.na(.), 0))
          

  # ==========================
  # Checks & Export
  # ==========================

    # ::::::::::::::::::::::::
    # Checks
    # ::::::::::::::::::::::::
    
        # table(dFuncs$group)
        
        # BPA CREST   WDNR  LCEP  NOAA  ODFW   TEP  USGS  WDFW 
        #  15    15    15    15    15    15    15    15    15 
        
        # table(dFuncs[,c('group','ecofunction')]) # balanced

        # d <- dFuncs %>% pull(ecofunction) %>% unique()
        
        # setdiff(d,Fmaster)
        # setdiff(Fmaster, d)
        
    
    # ::::::::::::::::::::::::
    # Export
    # ::::::::::::::::::::::::

      # ----------------------
      # Editor request
      # ----------------------
          
          
      # ----------------------
      # Anonymize (& address reviewer request)
      # ----------------------
      # Editors wanted us to capitalize slr in 'slr amelioration' ecofunction. If we capitalize this, shouldn't we capitalize the other
      dFuncs %>% 
            rename_all(stringr::str_to_title) %>%
              mutate(
                  Ecofunction = str_to_title(Ecofunction),
                  Ecofunction = case_when(
                                    Ecofunction == 'Slr Amelioration'~'SLR Amelioration',
                                    .default = Ecofunction),
                  Group = case_when(
                              Group == 'WDNR' ~ 'A',
                              Group == 'WDFW' ~ 'B',
                              Group == 'NOAA' ~ 'C',
                              Group == 'CREST' ~ 'D',
                              Group == 'BPA' ~ 'E',
                              Group == 'USGS' ~ 'F',
                              Group == 'ODFW' ~ 'G',
                              Group == 'TEP' ~ 'H',
                              Group == 'LCEP' ~ 'I')) %>%
                 
              write_tsv(paste0(data_out,'stakeholder_function_scores_Anon_6_27_25.tsv'))
                  
# ############################
# Appendix B. EMPA matrix import
# ############################

  # ---Matrices:
  # 1. WDNR 
  # 2. WDFW 
  # 3. NOAA  (updated)
  # 4. CREST 
  # 5. BPA 
  # 6. USGS
  # 7. ODFW
  # 8. TEP
  # 9. LCEP (updated)

  # ==========================
  # Define master indicator list
  # ==========================  
          
  # --- Final Indicators
  Imaster <- c(
              'benthic infauna abundance/ diversity',
              'biomass accumulation',                               
              'community composition',
              'crab abundance/ diversity',                          
              'fish abundance/ diversity',
              'general habitat condition', 
              'hyporheic exchange', # REVISION
              'inundation',
              'invasive species',                                   
              'marsh vegetation distribution/ diversity/ invasives',
              'marshplain elevation',                               
              'mouth dynamics',
              'public access',                                      
              'sav/macroalgae distribution',
              'sediment accretion rates',                           
              'sediment characteristics',
              'soil depth', # REVISION
              'water nutrient concentration',                       
              'water quality',
              'wave action') # REVISION

  # ==========================
  # Indicator notes
  # ==========================   
          
    # ::::::::::::::::::::::::
    # Renamed
    # ::::::::::::::::::::::::
          
    # The following indicators were renamed:
      # 'general community composition (edna)' -> 'community composition' 
      # 'soil depth (e.g., a-horizon)' -> 'soil depth'
      # 'proximity to public access' -> 'public access' (measured in as a unit of distance)
      # 'inundation extent & duration' -> 'inundation' 
      # 'bivalve abundance/diversity' -> 'benthic infauna abundance/ diversity' = ,
      # 'near public access' ->  'public access'
      # 'invasive species - green crab' -> 'invasive species'
      # 'eelgrass distribution' -> 'sav/macroalgae distribution' = ,
      # 'tidal exchange and dynamics' -> 'mouth dynamics'


    # ::::::::::::::::::::::::
    # Removed
    # ::::::::::::::::::::::::
      
      # The following were removed:
      # 'matrix habitat evaluation (ceerp)',    
      

    # ::::::::::::::::::::::::
    # ?
    # ::::::::::::::::::::::::
      # Changes/Questions:
      # --- Function/Indicators
      #     - 'sediment retention' & shoreline stabilization are both included as separate functions.
      #       Sediment retention seems like sediment accretion rate, which is an indicator. Chanda and I 
      #       felt that both metrics could be combined under 'stability', which leaves us with picking 
      #       which should be included in the ranking. We opted to simply keep tht top one, sediment retention,
      #       rename it to stability, and drop shoreline stabilization.
    
  # ==========================
  # --- Matrix 1: WDNR feedback
  # ==========================

    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::  
    
    m1 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_JHuinker_WDNR.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:T17") %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            replace(is.na(.), 0) %>% # note - using (.) fails based on the preceding pipe used. (magrittr, %>%, vs. base, %>%). See https://stackoverflow.com/questions/75982543/r-object-not-found-error-when-replacing-all-nas-in-a-dataframe-with-zero
            mutate(group = 'WDNR',
                   ecofunction = tolower(ecofunction)) %>%
            rename_all(tolower) %>%
            rename(
              "community composition" = "general community composition (edna)",
              'soil depth' = 'soil depth (e.g., a-horizon)',
              'public access' = 'proximity to public access',
              'inundation' = 'inundation extent & duration') %>%     
            mutate(
              ecofunction = case_when(
                              ecofunction == 'sediment retention'~ 'stability',
                              ecofunction == '(aquatic/fish) nursery habitat' ~ 'nursery habitat',
                              .default = ecofunction)) %>%
            relocate(group) 
            
            
     
    dim(m1)
    # 15 19
    

    # --- Functions
    f <- m1 %>% pull(ecofunction) %>% unique() %>% sort()
            

      # Missing
      setdiff(Fmaster, f)
      "lamprey habitat"

      # Added, determined to be not applicable
      setdiff(f, Fmaster)
      "shoreline stabilization"

    # --- Indicators (done on import)
      i <- colnames(m1)[3:ncol(m1)]

      # Missing
      setdiff(Imaster, i)
      # "hyporheic exchange"  "invasive species"  "wave action"  

      # Added, determined to be not applicable
      setdiff(i, Imaster)
       # character(0)

      
      # ::::::::::::::::::::::::
      # Create main matrix
      # ::::::::::::::::::::::::  
      
        mm <- m1 %>%
                
              #select(-"soil depth") %>%     # --- remove flagged indicators 
                                            
              mutate(
                "hyporheic exchange" = 0,
                "invasive species" = 0,
                "wave action" = 0)  %>%  # --- add missing indicators 
              
              filter(ecofunction != 'shoreline stabilization') %>%  # --- remove flagged ecofunctions 
              
              add_row(group = 'WDNR', ecofunction = 'lamprey habitat') %>% # --- add missing ecofunctions 
            
              replace(is.na(.), 0)
          
          
          
  # ==========================
  # --- Matrix 2: WDFW feedback
  # ==========================

    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::
        
      m2 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_LBrown_WDFW.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:U18") %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            slice(-1) %>%  # remove time frame
            mutate_at(2:19, ~ as.numeric(.)) %>%
            replace(is.na(.), 0) %>% # note - using (.) fails based on the preceding pipe used. (magrittr, %>%, vs. base, %>%). See https://stackoverflow.com/questions/75982543/r-object-not-found-error-when-replacing-all-nas-in-a-dataframe-with-zero
            mutate(group = 'WDFW',
                   ecofunction = tolower(ecofunction),
                   ecofunction = case_when(
                                  ecofunction == 'sediment entrainment' ~ 'stability',
                                  ecofunction == 'recreation opportunities' ~ 'recreation',
                                  .default = ecofunction)) %>%
            rename_all(tolower) %>%
            rename(
                "community composition" = "general community composition (edna)",
                "public access" = "proximity to public access/boat launches",
                'inundation' = 'area of year round inundation') %>%
            relocate(group)
      
        
        # --- Functions
        f <- m2 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # character(0)
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # --- Indicators (done on import)
        i <- colnames(m2)[3:ncol(m2)]
        
        # Missing
        setdiff(Imaster, i)
        # "biomass accumulation"  "invasive species"     "soil depth"
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # "matrix habitat evaluation (ceerp)"  
        
        
        
    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  
        
        mm <- bind_rows(
          
              mm,
              
              m2 %>%
                select(-"matrix habitat evaluation (ceerp)"    
                          ) %>%                   # --- remove flagged indicators 
                mutate(
                  "biomass accumulation" = 0,
                  "soil depth" = 0,
                  "invasive species" = 0))                          # --- add missing indicators 
                
          
        
   
  # ==========================
  # --- Matrix 3: NOAA 
  # ==========================

    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::    
        
        
    # m3 <- read_xlsx('BUDM-functional-assessment-matrix_MAGEL_NOAA.xlsx', sheet = 'MASTER_MATRIX', range = "C2:P13") %>%
    m3 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_MAGEL_NOAA_adjusted.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:P13") %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            replace(is.na(.), 0) %>%  # this fails if the magrittr pipe is base R's %>%
            mutate(group = 'NOAA',
                   ecofunction = tolower(ecofunction)) %>%
            rename_all(tolower) %>%
            rename("community composition" = "general community composition (edna)") %>%
            relocate(group)

        # --- Functions
        f <- m3 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "carbon sequestration" "lamprey habitat"      "recreation"           "stability"
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # --- Indicators (done on import)
        i <- colnames(m3)[3:ncol(m3)]
        
        # Missing
        setdiff(Imaster, i)
        # [1] "biomass accumulation" "hyporheic exchange"   "inundation"           "invasive species"     "public access"       
        # [6] "soil depth"           "wave action"
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # character(0)
        

    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  
    
        mm <- bind_rows(
          
          mm,
          
          m3 %>%
            # select(-...) %>%     # --- remove flagged indicators 
            
            mutate("biomass accumulation"  = 0,
                   "invasive species" = 0,
                   "inundation" = 0,
                   "soil depth" = 0,
                   "hyporheic exchange" = 0,
                   "wave action" = 0,
                   "public access" = 0) %>%  # --- add missing indicators 
            
            # filter(ecofunction != ...) %>%  # --- remove flagged ecofunctions 
            
            add_row(group = 'NOAA', ecofunction = c("carbon sequestration", 'lamprey habitat', "recreation", "stability")) %>% # --- add missing ecofunctions 
            
            replace(is.na(.), 0))
    

  # ==========================
  # --- Matrix 4: CREST 
  # ==========================
  
    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::
        
    m4 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_CREST_rev1.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:P14") %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            slice(-1) %>%
            mutate_at(2:14, ~ as.numeric(.)) %>%
            replace(is.na(.), 0) %>% 
            mutate(group = 'CREST',
                   ecofunction = tolower(ecofunction)) %>%
            rename_all(tolower) %>%
            rename("community composition" = "general community composition (edna)") %>%
            relocate(group)
    
        # --- Functions
        f <- m4 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "carbon sequestration" "lamprey habitat"      "recreation"           "stability"      
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # --- Indicators (done on import)
        i <- colnames(m4)[3:ncol(m4)]
        
        # Missing
        setdiff(Imaster, i)
        # "biomass accumulation" "hyporheic exchange"   "inundation"           "invasive species"     "public access"       
        # "soil depth"           "wave action" 
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # character(0)  
        
        
    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  
        
        mm <- bind_rows(
          
          mm,
          
          m4 %>%
            # select(-...) %>%     # --- remove flagged indicators 
            
            mutate("biomass accumulation"  = 0,
                   "invasive species" = 0,
                   "inundation" = 0,
                   "soil depth" = 0,
                   "hyporheic exchange" = 0,
                   "wave action" = 0,
                   "public access" = 0) %>%  # --- add missing indicators 
            
            # filter(ecofunction != ...) %>%  # --- remove flagged ecofunctions 
            
            add_row(group = 'CREST', ecofunction = c("carbon sequestration", 'lamprey habitat', "recreation", "stability")) %>% # --- add missing ecofunctions 
                                              
            replace(is.na(.), 0))
        

  # ==========================
  # --- Matrix 5: BPA feedback
  # ==========================
  
    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::    
       
      m5 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_AWhiting_BPA.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:Q16") %>%
            slice(-1) %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            mutate(across(`Water quality`:'BioMass accumulation', ~as.numeric(.))) %>%
            replace(is.na(.), 0) %>% # note - using (.) fails based on the preceding pipe used. (magrittr, %>%, vs. base, %>%). See https://stackoverflow.com/questions/75982543/r-object-not-found-error-when-replacing-all-nas-in-a-dataframe-with-zero
            mutate(
                group = 'BPA',
                ecofunction = tolower(ecofunction),
                ecofunction = recode(ecofunction,'sediment retention' = 'stability')) %>%  # NEW, 6-13-25, minor mod.
            rename_all(tolower) %>%
            rename("community composition" = "general community composition (edna)") %>%
            relocate(group) 
    
    
        # --- Functions
        f <- m5 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "lamprey habitat" "recreation"      
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # --- Indicators (done on import)
        i <- colnames(m5)[3:ncol(m5)]
        
        # Missing
        setdiff(Imaster, i)
        # "hyporheic exchange"  "inundation"  "invasive species"   "public access"  "soil depth"   "wave action"  
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # character(0)      
        
        
    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  

        mm <- bind_rows(
          
          mm,
          
          m5 %>%
            # select(-...) %>%     # --- remove flagged indicators 
            
            mutate("invasive species" = 0,
                   "inundation" = 0,
                   "soil depth" = 0,
                   "hyporheic exchange" = 0,
                   "wave action" = 0,
                   "public access" = 0) %>%  # --- add missing indicators 
            
            # filter(ecofunction != ...) %>%  # --- remove flagged ecofunctions 
            
            add_row(group = 'BPA', ecofunction = c('lamprey habitat', "recreation")) %>% # --- add missing ecofunctions 
            
            replace(is.na(.), 0))
        
        
  # ==========================
  # --- Matrix 6: USGS 
  # ==========================
    
    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::    
       
    m6 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_AHansen_USGS.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:P14") %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            mutate(across(`Water quality`:'General habitat condition', ~as.numeric(.))) %>%
            replace(is.na(.), 0) %>% 
            mutate(
                group = 'USGS',
                ecofunction = tolower(ecofunction),
                ecofunction = recode(ecofunction,"stability/ longevity/ erosion of site" = 'stability')) %>%
            rename_all(tolower) %>%
            rename("community composition" = "general community composition (edna)") %>%
            relocate(group)
    
        
        
        # --- Functions
        f <- m6 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "carbon sequestration" "lamprey habitat"      "recreation"       
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # --- Indicators (done on import)
        i <- colnames(m6)[3:ncol(m6)]
        
        # Missing
        setdiff(Imaster, i)
        # "biomass accumulation" "hyporheic exchange"   "inundation"           "invasive species"     "public access"       
        # "soil depth"           "wave action"        
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # character(0)      
        
        
    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  
        
        mm <- bind_rows(
          
          mm,
          
          m6 %>%
            # select(-...) %>%     # --- remove flagged indicators 
            
            mutate("biomass accumulation" = 0,
                   "inundation" = 0,
                   "invasive species" = 0,
                   "soil depth" = 0,
                   "hyporheic exchange" = 0,
                   "wave action" = 0,
                   "public access" = 0) %>%  # --- add missing indicators 
            
            # filter(ecofunction != ...) %>%  # --- remove flagged ecofunctions 
            
            add_row(group = 'USGS', ecofunction = c("carbon sequestration", 'lamprey habitat', "recreation")) %>% # --- add missing ecofunctions 
            
            replace(is.na(.), 0))
        
  
  # ==========================
  # --- Matrix 7: ODFW 
  # ==========================
    # Changes:

    # - sediment retention -> stability
    # - tidal exchange and dynamics' renamed -> mouth dynamics
    # - They seem to have parsed sav/macroalgae into 2 groups: 
    #   macroalgae  & eelgrass distribution. We consider these to both fall under the original EMPA category of sav/macroalgae dis.,
    #   so Chanda thought it best to keep the column with the highest scores (eelgrass) and replace the macroalgae w/ those scores..
    # - 'shoreline buffer metrics (landward space to expand)' - eliminated. Not specific enough
    # - replacing their 'bivalve abundance/diversity' w/ "benthic infauna abundance/ diversity"
        
    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::    
    
    m7 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_DAndrea_ODFW.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:W15") %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            mutate(across(`Water quality`:'General habitat condition', ~as.numeric(.))) %>%
            replace(is.na(.), 0) %>% # note - using (.) fails based on the preceding pipe used. (magrittr, %>%, vs. base, %>%). See https://stackoverflow.com/questions/75982543/r-object-not-found-error-when-replacing-all-nas-in-a-dataframe-with-zero
            select(-c('Benthic infauna abundance/ diversity', "Macroalgae distribution", "Mouth dynamics",'Shoreline buffer metrics (landward space to expand)')) %>%
            mutate(
                group = 'ODFW',
                ecofunction = tolower(ecofunction),
                ecofunction = recode(ecofunction,'sediment retention' = 'stability')) %>% # NEW, 6-13-25, minor mod.)
            rename_all(tolower) %>%
            rename(
              'benthic infauna abundance/ diversity' = 'bivalve abundance/diversity',
              "community composition" = "general community composition (edna)",
              'public access' = 'near public access',
              'invasive species' = 'invasive species - green crab',
              'sav/macroalgae distribution' = 'eelgrass distribution',
              'mouth dynamics' = 'tidal exchange and dynamics') %>%
            relocate(group) 
   
        
        
        # --- Functions
        f <- m7 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "lamprey habitat" "stability"       
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # --- Indicators (done on import)
        i <- colnames(m7)[3:ncol(m7)]
        
        # Missing
        setdiff(Imaster, i)
        # "hyporheic exchange" "inundation"         "soil depth"         "wave action"        
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # character(0)
        
    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  
        
        mm <- bind_rows(
          
          mm,
          
          m7 %>%
            # select(-...) %>%     # --- remove flagged indicators 
            
            mutate("inundation" = 0,
                   "soil depth" = 0,
                   "hyporheic exchange" = 0,
                   "wave action" = 0) %>%  # --- add missing indicators 
            
            # filter(ecofunction != ...) %>%  # --- remove flagged ecofunctions 
            
            add_row(group = 'ODFW', ecofunction = c('lamprey habitat', "stability")) %>% # --- add missing ecofunctions 
            
            replace(is.na(.), 0))
        
  
  # ==========================
  # --- Matrix 8: Tilamook estuary Partnership, 
  # ==========================
        
        
    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::    
    

    m8 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_TEP_YJ.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:P13") %>%
            #slice(-1) %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            mutate(across(`Water quality`:'General habitat condition', ~as.numeric(.))) %>%
            replace(is.na(.), 0) %>% # note - using (.) fails based on the preceding pipe used. (magrittr, %>%, vs. base, %>%). See https://stackoverflow.com/questions/75982543/r-object-not-found-error-when-replacing-all-nas-in-a-dataframe-with-zero
            mutate(
                group = 'TEP',
                ecofunction = tolower(ecofunction),
                #ecofunction = recode(ecofunction,'sediment retention' = 'sediment flux')) %>%
                ecofunction = recode(ecofunction,'sediment retention' = 'stability')) %>% # NEW, 6-13-25,
            rename_all(tolower) %>%
            rename("community composition" = "general community composition (edna)") %>%
            relocate(group) 
    
        
        # --- Functions
        f <- m8 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "carbon sequestration" "lamprey habitat"      "recreation"           "stability"                
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # --- Indicators (done on import)
        i <- colnames(m8)[3:ncol(m8)]
        
        # Missing
        setdiff(Imaster, i)
        #  "biomass accumulation" "hyporheic exchange"   "inundation"           "invasive species"     "public access"       
        # "soil depth"           "wave action" 
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # character(0)
        
    
    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  
    
        mm <- bind_rows(
          
          mm,
          
          m8 %>%
            # select(-...) %>%                    # --- remove flagged indicators 
            
            mutate(
              "biomass accumulation" = 0,
              "inundation" = 0,
              "invasive species" = 0,
              "soil depth" = 0,
              "hyporheic exchange" = 0,
              "wave action" = 0,
              "public access" = 0) %>%             # --- add missing indicators 
            
            # filter(ecofunction != ...) %>%  # --- remove flagged ecofunctions 
            
            add_row(group = 'TEP', ecofunction = c("carbon sequestration", "lamprey habitat", "recreation", "stability")) %>% # --- add missing ecofunctions 
            
            replace(is.na(.), 0))
        
  # ==========================
  # --- Matrix 9: Lower Columbia Estuary Partnership (LCEP)
  # ==========================
    
    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::    
    
    m9 <- read_xlsx(paste0(data_in,'BUDM-functional-assessment-matrix_CCorbett_LCEP-update.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:P13") %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            mutate(across(`Water quality`:'General habitat condition', ~as.numeric(.))) %>%
            replace(is.na(.), 0) %>% # note - using (.) fails based on the preceding pipe used. (magrittr, %>%, vs. base, %>%). See https://stackoverflow.com/questions/75982543/r-object-not-found-error-when-replacing-all-nas-in-a-dataframe-with-zero
            mutate(group = 'LCEP',
                   ecofunction = tolower(ecofunction)) %>%
            rename_all(tolower) %>%
            rename("community composition" = "general community composition (edna)") %>%
            relocate(group) 
    
        # --- Functions
        f <- m9 %>% pull(ecofunction) %>% unique() %>% sort()
        
        # Missing
        setdiff(Fmaster, f)
        # "carbon sequestration" "lamprey habitat"      "recreation"           "stability"                
        
        # Added, determined to be not applicable
        setdiff(f, Fmaster)
        # character(0)
        
        # --- Indicators (done on import)
        i <- colnames(m9)[3:ncol(m9)]
        
        # Missing
        setdiff(Imaster, i)
        #  "biomass accumulation" "hyporheic exchange"   "inundation"           "invasive species"     "public access"       
        # "soil depth"           "wave action"    
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # character(0)
        
    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  

        mm <- bind_rows(
          
          mm,
          
          m9 %>%
            # select(-...) %>%                    # --- remove flagged indicators 
            
            mutate(
              "biomass accumulation" = 0,
              "inundation" = 0,
              "invasive species" = 0,
              "soil depth" = 0,
              "hyporheic exchange" = 0,
              "wave action" = 0,
              "public access" = 0) %>%             # --- add missing indicators 
            
            # filter(ecofunction != ...) %>%  # --- remove flagged ecofunctions 
            
            add_row(group = 'LCEP', ecofunction = c("carbon sequestration", "lamprey habitat", "recreation", "stability")) %>% # --- add missing ecofunctions 
            
            replace(is.na(.), 0))
        
    
        
  # ==========================
  # Checks & Export
  # ==========================

    # ::::::::::::::::::::::::
    # Checks
    # ::::::::::::::::::::::::
    
    table(mm[,'group'])
      # group
      # BPA CREST   WDNR  LCEP  NOAA  ODFW   TEP  USGS  WDFW 
      #  15    15    15    15    15    15    15    15    15 

    f <- mm %>% pull(ecofunction) %>% unique()
    setdiff(f, Fmaster)
    setdiff(Fmaster, f)

    i <- colnames(mm)[3:22]
    setdiff(i, Imaster)
    setdiff(Imaster, i)
    

    # ::::::::::::::::::::::::
    # Export
    # ::::::::::::::::::::::::

    stakeholder_matrices <- mm
    
      # ----------------------
      # Anonymize
      # ----------------------
      stakeholder_matrices %>% 
                        rename_all(stringr::str_to_title) %>%
                        rename('SAV/Macroalgae Distribution' = 'Sav/Macroalgae Distribution') %>%
                        mutate(
                            Ecofunction = stringr::str_to_title(Ecofunction),
                            Ecofunction = case_when(
                                            Ecofunction == 'Slr Amelioration'~'SLR Amelioration',
                                            .default = Ecofunction),
                            Group = case_when(
                                        Group == 'WDNR' ~ 'A',
                                        Group == 'WDFW' ~ 'B',
                                        Group == 'NOAA' ~ 'C',
                                        Group == 'CREST' ~ 'D',
                                        Group == 'BPA' ~ 'E',
                                        Group == 'USGS' ~ 'F',
                                        Group == 'ODFW' ~ 'G',
                                        Group == 'TEP' ~ 'H',
                                        Group == 'LCEP' ~ 'I')) %>%
                        write_tsv(paste0(data_out,'stakeholder_matrices_Anon_6_27_25.tsv'))

    
    #write_tsv(stakeholder_matrices, 'stakeholder_matrices_6_17_25.tsv')
    

# ############################
# Appendix C. NA vs. Zero
# ############################
# Stakeholders often only populated cells that were pertinent to them, leaving many blank. How should we treat these empty cells?
# Should they be populated with zeroes or NAs. Zeros will down-weigh scores within eco-function:indicator groupings, while
# NA's will simply be dropped and may have unintended consequences.
    
#   Here I compared both approaches and settled on using zeros over NAs. The problem with using NAs is that rare functions or 
#   indicators that are scored highly end up doing better than more common metrics that have better than average scores. A good 
#   example in this case study was the lamprey habitat EF, which only one group selected but gave it a score of 5. When summarizing
#   across all EFs, the lamprey habitat becomes the best indicator when filling blank cells w/ NAs because it has a perfect score. 
    

  d_Fs.s
    # A tibble: 15 × 6
   ecofunction               total  mean   std     N    se
   <fct>                     <dbl> <dbl> <dbl> <int> <dbl>
 1 protected species support    38 4.22  1.30      9 0.434
 2 slr amelioration             36 4     0.707     9 0.236
 3 nursery habitat              28 3.11  2.20      9 0.735
 4 support vascular plants      27 3     1.41      9 0.471
 5 nekton habitat               22 2.44  1.94      9 0.648
 6 primary production           21 2.33  2.29      9 0.764
 7 secondary production         18 2     1.94      9 0.645
 8 shellfish support            16 1.78  1.72      9 0.572
 9 stability                    15 1.67  2         9 0.667
10 bird habitat                 11 1.22  1.56      9 0.521
11 nutrient cycling             11 1.22  1.64      9 0.547
12 carbon sequestration          9 1     1.58      9 0.527
13 recreation                    9 1     1.58      9 0.527
14 wildlife support              8 0.889 1.54      9 0.512
15 lamprey habitat               5 0.556 1.67      9 0.556

  d_Fs.s_NAs <- d_Fs %>%
                    mutate(
                      score = na_if(score,0)) %>%
                    group_by(ecofunction) %>%
                    summarise(
                          total = sum(score, na.rm = TRUE),
                          mean = mean(score, na.rm = TRUE),
                          std = sd(score, na.rm = TRUE),
                          N = n(),
                          se = std/sqrt(n())) %>%
                      arrange(-mean) %>%
                      mutate(ecofunction = fct_reorder(ecofunction, mean)) 

  # A tibble: 15 × 6
    ecofunction               total  mean    std     N     se
   <fct>                     <dbl> <dbl>  <dbl> <int>  <dbl>
   1 lamprey habitat               5  5    NA         9 NA    
   2 protected species support    38  4.22  1.30      9  0.434
   3 primary production           21  4.2   0.837     9  0.279
   4 nursery habitat              28  4     1.53      9  0.509
   5 slr amelioration             36  4     0.707     9  0.236
   6 stability                    15  3.75  0.5       9  0.167
   7 support vascular plants      27  3.38  0.916     9  0.305
   8 nekton habitat               22  3.14  1.57      9  0.525
   9 carbon sequestration          9  3     1         9  0.333
  10 recreation                    9  3     1         9  0.333
  11 secondary production         18  3     1.55      9  0.516
  12 bird habitat                 11  2.75  0.957     9  0.319
  13 nutrient cycling             11  2.75  1.26      9  0.419
  14 shellfish support            16  2.67  1.37      9  0.455
  15 wildlife support              8  2.67  1.53      9  0.509




