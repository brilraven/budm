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


path = paste0(getwd(),'/')

WorkSpace = 'BUDM_FunctionIndicatorWorkshop2025_6_17_25.RData'


# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  



# ############################
# Appendices
# Appendix A. Function rankings
# Appendix B. EMPA matrix import
# Appendix C. NA vs. Zero
# Appendix D. Bertrand - Chanda Version Checks
# ############################



#	############################
# I.	Summaries
# ############################
   
  
  # =======================
  # Function scores
  # ======================= 

  	# Labelled version for in-house review/checking
  	d_Fs <- read_tsv('../data/workshops/stakeholder_function_scores_6_17_25.tsv')

    # Anonymous version for public release
    d_FsA <- read_tsv('../data/workshops/stakeholder_function_scores_Anon_6_17_25.tsv')

  	d_Fs.s <- d_Fs	%>%
					         	group_by(ecofunction) %>%
					      		summarise(
							      			total = sum(score, na.rm = TRUE),
							           	mean = mean(score),
							           	std = sd(score),
							           	N = n(),
							           	se = std/sqrt(n())) %>%
					          	arrange(-mean) %>%
					          	mutate(ecofunction = fct_reorder(ecofunction, mean)) 
      
    EF_Ranks.s_plot <- ggplot(d_Fs.s, aes(ecofunction, mean)) +
                        geom_point(size = 2) +
                       	geom_linerange(aes(ymin = mean - se, ymax = mean + se)) +
                       	coord_flip() +
          	            xlab("Functions") +
                   			ylab('Score') +
                       	theme(
                       		plot.title = element_text(size = 12, face = 'bold'),
                         	axis.text = element_text(size = 10, face = 'bold'),
                         	axis.title = element_text(size = 11, face = 'bold'))

    ggsave(paste0('./figs/FuncRanks_x_Stakeholders.tiff'), EF_Ranks.s_plot, width = 4, height = 5, dpi = 300)
      
  # =======================
  # Indicator scores x EFs
  # ======================= 

  # Labelled version for in-house review/checking
  stakeholder_tbl <- read_tsv('../data/workshops/stakeholder_matrices_6_17_25.tsv') %>%

  # Anonymous version for public release
  stakeholder_tbl <- read_tsv('../data/workshops/stakeholder_matrices_Anon_6_17_25.tsv') %>%
                              pivot_longer(
                                        cols = "water quality":"invasive species",
                                        names_to = "indicator",
                                        values_to = "score") %>%
                              # --- abbreviate names (for plott9ng)
                        	     mutate(
                        				    indicator = case_when(
                                                    indicator == 'marsh vegetation distribution/ diversity/ invasives' ~ 'veg. community (A/D/N)',
                                                    indicator == 'benthic infauna abundance/ diversity' ~ 'benthic community (A/D)',
                                                    indicator == 'general habitat condition' ~ 'habitat condition',
                                                    indicator == 'general community composition (edna)' ~ 'community composition',
                                                    indicator == 'crab abundance/ diversity' ~ 'crab (A/D)',
                                                    indicator == 'bivalve abundance/diversity' ~ 'bivalve (A/D)',
                                                    indicator == 'matrix habitat evaluation (ceerp)' ~ 'ceerp matrix',
                                                    .default = indicator))
  	#	:::::::::::::::::::::
  	#	Summarize: across all indicators
  	#	:::::::::::::::::::::
  	  
  		# --- summarize 
      stakeholder_tbl.s <- stakeholder_tbl %>%
        			   									group_by(indicator) %>%
        			                  	summarise(
        			                  				total = sum(score, na.rm = TRUE),
        			                        	mean = mean(score),
        			                         	std = sd(score),
        			                        	N = n(),
        			                         	se = std/sqrt(n())) %>%
        			                  	arrange(-mean) %>%
        			                  	mutate(
        			                  		indicator = fct_reorder(indicator, mean),
        			                   		group = 'all functions')


		#	:::::::::::::::::::::
  	#	Across top 5 functions
  	#	:::::::::::::::::::::
  		
  		Top5Funcs <- d_Fs.s$ecofunction[1:5]

  		# --- summarize 
  		stakeholder_tbl_Top5.s <- stakeholder_tbl %>%
          												filter(ecofunction %in% Top5Funcs) %>%
          												group_by(indicator) %>%
                               		summarise(
                               						total = sum(score, na.rm = TRUE),
                                         	mean = mean(score),
                                        	std = sd(score),
                                         	N = n(),
                                        	se = std/sqrt(n())) %>%
                                	arrange(-mean) %>%
                                 	mutate(
                                 			indicator = fct_reorder(indicator, mean),
                                     	group = 'top 5 functions')

     #	:::::::::::::::::::::
  		#	Together
  		#	:::::::::::::::::::::

  		
      IndicatorRanks_All_vs_Top5_plot <- bind_rows(stakeholder_tbl.s, stakeholder_tbl_Top5.s) |>
                                            ggplot(aes(indicator, mean, color = group)) +
                                              geom_point(size = 2, position = position_dodge(width = 0.9)) +
                                              geom_linerange(aes(ymin = mean - se, ymax = mean + se), position = position_dodge(width = 0.9)) +
                                              scale_color_manual(values = cbbPalette[c(2,7)], name = ' ') +
                                              coord_flip(ylim = c(0,3)) +
                                              xlab("Indicators") +
                                              ylab("Score") +
                                              theme(
                                                  legend.position = 'top',
                                                  axis.text = element_text(size = 11, face = 'bold'),
                                                  axis.title = element_text(size = 12, face = 'bold'))

      ggsave(paste0('./figs/workshops/IndicatorRanks_All_vs_Top5_plot.tiff'), IndicatorRanks_All_vs_Top5_plot, width = 5.5, height = 5, dpi = 300)
  


	# =======================
  # Indicator scores from top 5 EFs
  # ======================= 

  	# figure is finished in inkscape to hide x-axis titles
      fig4_Top5_indicator_Boxplots <- stakeholder_tbl |>
                                        filter(ecofunction %in% Top5Funcs) |>
                                        
                                        ggplot(aes(indicator, score, fill = ecofunction)) +
                                        geom_boxplot() +
                                        scale_fill_manual(values = cbbPalette[c(1,4,8,10,12)], name = 'Functions') +
                                        facet_wrap(~indicator, scales="free_x",axes="all",axis.labels="all_y") +
                                        xlab('Indicators') +
                                        ylab('Score') +
                                        theme(
                                          legend.position = 'top',
                                          legend.title = element_text(size = 11, face = 'bold'),
                                          axis.text.y = element_text(size = 7),
                                          axis.title = element_text(size = 11, face = 'bold'),
                                          strip.text = element_text(size = 8, , face = 'bold'), 
                                          axis.text.x = element_blank())

      ggsave(paste0('./figs/workshops/fig4_Top5_indicator_Boxplots_6_17_25.tiff'), fig4_Top5_indicator_Boxplots, width = 9, height = 7, dpi = 300)
      
  		
  	#	:::::::::::::::::::::
  	# Chanda's work
  	#	:::::::::::::::::::::

  	empa_cl <- read_csv('../data/workshops/BUDM_5-indicators_wideA2.csv') %>%
  							rename_all(tolower) %>%
  							rename(
  								group = 'organization',
  								ecofunction = 'function',
  								indicators = indicator) %>%
  							mutate(
  								indicators = tolower(indicators))


  		# ------------------
  		# Troubleshoot misalignment
  		# ------------------
  		
  		d_empa %>% pull(group) %>% unique()
  		"DNR"   "WDFW"  "NOAA"  "CREST" "BPA"   "USGS"  "ODFW"  "TEP"   "LCEP"

  		empa_cl %>% pull(group) %>% unique()
  		"FED-1" "STA-2" "CO"    "FED-3" "STA-1" "STA-3" "FED-2"


  		x <- d_empa_o %>% pull(indicators) %>% unique()


  		y <- empa_cl %>% pull(indicators) %>% unique()

  		setdiff(x,y)



  		# --- See App. 
	#library(ggplot2)
	#library(ggtext)
	#library(dplyr)


	#--load data with indicators for the 5 top functions (updated function/indicator names on 02MAY2025)--
	budm_ind<-read.csv("BUDM_5-indicators_wideA2.csv", header = TRUE) #-file w/ anonymous organizations
	budm_ind<-as.data.frame(budm_ind)
	#--convert character vectors to factors
	budm_ind[sapply(budm_ind, is.character)] <- lapply(budm_ind[sapply(budm_ind, is.character)], 
	                                       as.factor)

	#--list the priority functions--
	levels(budm_ind$Function)
	# "Nekton_habitat"            "Nursery_habitat"           "Protected_species_support"
	# "SLR_amelioration"          "Support_vascular_plants"


	ind_plot <- ggplot(budm_ind, aes(x=Indicator, y=Score, fill=Function)) + 
	  geom_boxplot() +
	  facet_wrap(~Indicator, scales="free_x",axes="all",axis.labels="all_y")

	ind_plot2 <- ind_plot + theme( axis.title.x=element_blank(), axis.text.x=element_blank(),axis.ticks.x = element_blank() )

	tiff("LittlesEtAl_Figure4_functions-indicators.tif", units="in", width=7, height=4.375, res=400)
	#--insert ggplot code--
	ind_plot2 + theme(strip.text = element_text(size = 6))
	dev.off()



# ############################
# Appendix A. Function rankings
# ############################

# Stakeholders added functions independently, which required some grouping afterwards.
# The final set of Ecosystem Funtions (EFs) included:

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


# The following were removed:
    'shoreline stabilization' - Seen as redundant w/ sediment retention. Both serve to stabilize an area or physical feature.
                                If a stakeholder, like WDNR, included more than one category of stabilization in their EFs, and
                                there were redundancies in the indicator columns, we kept the highest scores. For example, with WNDR
                                sediment retention had 5 indicators and shoreline stabilization had 2, both of which were also indicators
                                for sediment retention. In this case sediment retention was renamed 'stability' and we simply removed
                                the shoreline stabilization, since it did not rely on novel indicators and their values were ranked lower than
                                those for sediment retention. 

## Read in the EF rankings from each stakeholder matrix. Compare the EFs to the master list to determine what EFs are missing.
  EF -  Indicator cells that were left blank were assigned a value of zero
        This decision is debatable - what would happen if we assigned NAs instead?

  # ==========================
  # M1: WDNR
  # ==========================
    

    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::  
    Fr1 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_JHuinker_WDNR.xlsx', sheet = 'MASTER_MATRIX', range = "B1:C17") %>%
              slice(-1) %>%
              mutate_at(1, ~ as.numeric(.)) %>%
              replace(is.na(.), 0) %>%
              rename(score = '...1',
                     ecofunction = '...2') %>%
              mutate(group = 'DNR',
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
                add_row(group = 'DNR', ecofunction = 'lamprey habitat') %>% # --- add missing ecofunctions 
                replace(is.na(.), 0)
          
    # ==========================
    # M2: WDFW
    # ==========================
    
      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
      
        Fr2 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_LBrown_WDFW.xlsx', sheet = 'MASTER_MATRIX', range = "B3:C18") %>%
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
      
      Fr3 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_MAGEL_adjusted.xlsx', sheet = 'MASTER_MATRIX', range = "B2:C13") %>%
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
      
      Fr4 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_CREST.xlsx', sheet = 'MASTER_MATRIX', range = "B3:C14") %>%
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
      
    
      Fr5 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_BPA_AWhiting.xlsx', sheet = 'MASTER_MATRIX', range = "B3:C16") %>%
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
      
      
      Fr6 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_AHansen_USGS.xlsx', sheet = 'MASTER_MATRIX', range = "B2:C14") %>%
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
     
        
        Fr7 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_DAndrea_ODFW.xlsx', sheet = 'MASTER_MATRIX', range = "B1:C15") %>%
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
              #add_row(group = 'ODFW', ecofunction = c('lamprey habitat', "stability")) %>% # --- add missing ecofunctions 
              add_row(group = 'ODFW', ecofunction = c('lamprey habitat','stability')) %>%
              replace(is.na(.), 0))
          
          
    # ==========================
    # M8: TEP
    # ==========================
      
      # ::::::::::::::::::::::::
      # Import/Modify
      # ::::::::::::::::::::::::  
      
      
      Fr8 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_TEP_YJ.xlsx', sheet = 'MASTER_MATRIX', range = "B1:C13") %>%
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
      
      Fr9 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_CCorbett_LCEP.xlsx', sheet = 'MASTER_MATRIX', range = "B1:C13") %>%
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
        
        # BPA CREST   DNR  LCEP  NOAA  ODFW   TEP  USGS  WDFW 
        #  15    15    15    15    15    15    15    15    15 
        
        # table(dFuncs[,c('group','ecofunction')]) # balanced

        # d <- dFuncs %>% pull(ecofunction) %>% unique()
        
        # setdiff(d,Fmaster)
        # setdiff(Fmaster, d)
        
    
    # ::::::::::::::::::::::::
    # Export
    # ::::::::::::::::::::::::


      # ----------------------
      # Anonymize
      # ----------------------
      dFuncs %>% 
              mutate(
                  group = case_when(
                              group == 'DNR' ~ 'A',
                              group == 'WDFW' ~ 'B',
                              group == 'NOAA' ~ 'C',
                              group == 'CREST' ~ 'D',
                              group == 'BPA' ~ 'E',
                              group == 'USGS' ~ 'F',
                              group == 'ODFW' ~ 'G',
                              group == 'TEP' ~ 'H',
                              group == 'LCEP' ~ 'I')) %>%
              write_tsv('../data/workshops/stakeholder_function_scores_Anon_6_17_25.tsv')
                  
# ############################
# Appendix B. EMPA matrix import
# ############################

  # ---Matrices:
  # 1. DNR 
  # 2. WDFW 
  # 3. NOAA  (updated)
  # 4. CREST 
  # 5. BPA 
  # 6. USGS
  # 7. ODFW
  # 8. TEP
  # 9. LCEP (updated)

  # --- Final Indicators
  Imaster <- c(
              'benthic infauna abundance/ diversity',
              'biomass accumulation',                               
              'community composition',
              'crab abundance/ diversity',                          
              'fish abundance/ diversity',
              'general habitat condition',                          
              'inundation',
              'invasive species',                                   
              'marsh vegetation distribution/ diversity/ invasives',
              'marshplain elevation',                               
              'mouth dynamics',
              'public access',                                      
              'sav/macroalgae distribution',
              'sediment accretion rates',                           
              'sediment characteristics',
              'water nutrient concentration',                       
              'water quality')

  # The following indicators were renamed:
  'general community composition (edna)' -> 'community composition' 
  'soil depth (e.g., a-horizon)' -> 'soil depth'
  'proximity to public access' -> 'public access' (measured in as a unit of distance)
  'inundation extent & duration' -> 'inundation' 
  'bivalve abundance/diversity' -> 'benthic infauna abundance/ diversity' = ,
  'near public access' ->  'public access'
  'invasive species - green crab' -> 'invasive species'
  'eelgrass distribution' -> 'sav/macroalgae distribution' = ,
  'tidal exchange and dynamics' -> 'mouth dynamics'


  # The following were removed:
  'soil depth',
  'wave action', 
  'matrix habitat evaluation (ceerp)',    
  'hyporheic exchange'


  # Changes/Questions:
  # --- Function/Indicators
  #     - 'sediment retention' & shoreline stabilization are both included as separate functions.
  #       Sediment retention seems like sediment accretion rate, which is an indicator. Chanda and I 
  #       felt that both metrics could be combined under 'stability', which leaves us with picking 
  #       which should be included in the ranking. We opted to simply keep tht top one, sediment retention,
  #       rename it to stability, and drop shoreline stabilization.
  # 
  #     
    

  


  # ==========================
  # --- Matrix 0: Reference 
  # ==========================
  # This is the master template based on what we decided to retain as functions/indicators
  #

  
  m0 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_TEMPLATE.xlsx', sheet = 'Final matrix', skip =2) %>%
          rename(ecofunction = 'Final matrix') %>%
          rename_all(tolower) %>%
          mutate(
            group = 'TEMPLATE',
            ecofunction = tolower(ecofunction)) %>%
          relocate(group)
          

  # check master EFs and indicators
  
  Fmaster_check <- m0 %>% pull(ecofunction) %>% unique() %>% sort()
  
  setdiff(Fmaster, Fmaster_check)
  setdiff(Fmaster_check, Fmaster)

  # --- Indicators
  Imaster_check <- colnames(m0)[3:ncol(m0)]

  setdiff(Imaster, Imaster_check)
  setdiff(Imaster_check, Imaster)

  
  # ==========================
  # --- Matrix 1: WDNR feedback
  # ==========================

    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::  
    
    m1 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_JHuinker_WDNR.xlsx', sheet = 'MASTER_MATRIX', range = "C2:T17") %>%
            rename(ecofunction = 'MASTER MATRIX') %>%
            replace(is.na(.), 0) %>% # note - using (.) fails based on the preceding pipe used. (magrittr, %>%, vs. base, %>%). See https://stackoverflow.com/questions/75982543/r-object-not-found-error-when-replacing-all-nas-in-a-dataframe-with-zero
            mutate(group = 'DNR',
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
      # invasive species" 

      # Added, determined to be not applicable
      setdiff(i, Imaster)
       # "soil depth" 

      
      # ::::::::::::::::::::::::
      # Create main matrix
      # ::::::::::::::::::::::::  
      
        mm <- m1 %>%
                
              select(-"soil depth") %>%     # --- remove flagged indicators 
                                            
              mutate("invasive species" = 0) %>%  # --- add missing indicators 
              
              filter(ecofunction != 'shoreline stabilization') %>%  # --- remove flagged ecofunctions 
              
              add_row(group = 'DNR', ecofunction = 'lamprey habitat') %>% # --- add missing ecofunctions 
            
              replace(is.na(.), 0)
          
          
          
  # ==========================
  # --- Matrix 2: WDFW feedback
  # ==========================

    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::
        
    m2 <- read_xlsx(paste0(path, '../data/workshops/BUDM-functional-assessment-matrix_LBrown_WDFW.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:U18") %>%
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
        # "biomass accumulation"  "invasive species" 
        
        # Added, determined to be not applicable
        setdiff(i, Imaster)
        # "wave action" "matrix habitat evaluation (ceerp)"    "hyporheic exchange" 
        
        
        
    # ::::::::::::::::::::::::
    # Bind -> main matrix
    # ::::::::::::::::::::::::  
        
        mm <- bind_rows(
          
              mm,
              
              m2 %>%
                select(-c("wave action", 
                          "matrix habitat evaluation (ceerp)",    
                          "hyporheic exchange" )) %>%                   # --- remove flagged indicators 
                mutate(
                  "biomass accumulation" = 0,
                  "invasive species" = 0))                          # --- add missing indicators 
                
          
        
   
  # ==========================
  # --- Matrix 3: NOAA 
  # ==========================

    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::    
        
        
    # m3 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_MAGEL_NOAA.xlsx', sheet = 'MASTER_MATRIX', range = "C2:P13") %>%
    m3 <- read_xlsx(paste0(path, '../data/workshops/BUDM-functional-assessment-matrix_MAGEL_adjusted.xlsx'), sheet = 'MASTER_MATRIX', range = "C2:P13") %>%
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
        # "biomass accumulation" "inundation"           "invasive species"     "public access" 
        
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
        
        
        
    m4 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_CREST.xlsx', sheet = 'MASTER_MATRIX', range = "C2:P14") %>%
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
        # "biomass accumulation" "inundation"           "invasive species"     "public access"  
        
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
       
    m5 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_BPA_AWhiting.xlsx', sheet = 'MASTER_MATRIX', range = "C2:Q16") %>%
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
        # "inundation"            "invasive species"      "public access"   
        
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
       
    m6 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_AHansen_USGS.xlsx', sheet = 'MASTER_MATRIX', range = "C2:P14") %>%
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
        # "biomass accumulation" "inundation"           "invasive species"     "public access"        
        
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
    
    m7 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_DAndrea_ODFW.xlsx', sheet = 'MASTER_MATRIX', range = "C2:W15") %>%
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
        # "inundation"       
        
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
            
            mutate("inundation" = 0) %>%  # --- add missing indicators 
            
            # filter(ecofunction != ...) %>%  # --- remove flagged ecofunctions 
            
            add_row(group = 'ODFW', ecofunction = c('lamprey habitat', "stability")) %>% # --- add missing ecofunctions 
            
            replace(is.na(.), 0))
        
  
  # ==========================
  # --- Matrix 8: Tilamook estuary Partnership, 
  # ==========================
        
        
    # ::::::::::::::::::::::::
    # Import/Modify
    # ::::::::::::::::::::::::    
    

    m8 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_TEP_YJ.xlsx', sheet = 'MASTER_MATRIX', range = "C2:P13") %>%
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
        # "biomass accumulation" "inundation"           "invasive species"     "public access"    
        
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
    
    m9 <- read_xlsx('../data/workshops/BUDM-functional-assessment-matrix_CCorbett_LCEP.xlsx', sheet = 'MASTER_MATRIX', range = "C2:P13") %>%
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
        # "biomass accumulation" "inundation"           "invasive species"     "public access"    
        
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
      group
      BPA CREST   DNR  LCEP  NOAA  ODFW   TEP  USGS  WDFW 
       15    15    15    15    15    15    15    15    15 

    f <- mm %>% pull(ecofunction) %>% unique()
    setdiff(f, Fmaster)
    setdiff(Fmaster, f)

    i <- colnames(mm)[2:19]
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
                        mutate(
                            group = case_when(
                                        group == 'DNR' ~ 'A',
                                        group == 'WDFW' ~ 'B',
                                        group == 'NOAA' ~ 'C',
                                        group == 'CREST' ~ 'D',
                                        group == 'BPA' ~ 'E',
                                        group == 'USGS' ~ 'F',
                                        group == 'ODFW' ~ 'G',
                                        group == 'TEP' ~ 'H',
                                        group == 'LCEP' ~ 'I')) %>%
                        write_tsv('../data/workshops/stakeholder_matrices_Anon_6_17_25.tsv')

    
    write_tsv(stakeholder_matrices, '../data/workshops/stakeholder_matrices_6_17_25.tsv')
    

# ############################
# Appendix C. NA vs. Zero
# ############################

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




# ############################
# Appendix D. Troubleshooting
# ############################



	#	==========================
	# Identify renames
	#	==========================

	# --- matrix 1 (DNR)
	rename(
              'soil depth' = 'soil depth (e.g., a-horizon)',
              'biomass' = 'biomass accumumation',
              'public access (distance)' = 'proximity to public access',
              'sev' = 'inundation extent & duration')

	# --- matrix 2 (WDFW)
	rename(
          "wave energy" = "wave action",
          "public access (distance)" = "proximity to public access/boat launches",
          'sev' = 'area of year round inundation',
      ) 



  d_Fs_CL <- read_xlsx('../data/workshops/BUDM_functions_summary_CL.xlsx', sheet = 'functions_scores_comparison') %>%
              select(group, ecofunction, score)

  Top5Funcs
  
  
  d_Fs  %>%
   # d_Fs_CL %>% 
   filter(ecofunction %in% Top5Funcs & !group %in% c('ODFW','TEP')) %>%
   #group_by(ecofunction) %>%
   summarise(
    total = sum(score, na.rm = TRUE),
    mean = mean(score),
    std = sd(score),
    N = n(),
    se = std/sqrt(n())) 
  
  # --- Bertrand's
  total  mean   std     N    se
  <dbl> <dbl> <dbl> <int> <dbl>
   1   122  3.49  1.72    35 0.291
  
  # --- Chanda's
  # A tibble: 1 × 5
  total  mean   std     N    se
  <dbl> <dbl> <dbl> <int> <dbl>
   1    92  3.07  1.89    30 0.346
  
  # contrast values w/ those in the spreadsheet Chanda shared, tab: functions_scores_LCRvOTHER
  
  d_Fs %>%
       filter(group == 'NOAA' & ecofunction %in% Top5Funcs)






