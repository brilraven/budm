
# ############################
# Notes
# ############################
library(tidyverse)
# library(raster)
# not useful library(gdalUtilities)
library(terra)
library(tidyterra)
library(mapview)
library(tmap)
library(sf)
library(stringr)      
# library(purrr)   

# ############################
# References
# ############################

# --- satellite images
# check out: https://jdmwhite.github.io/Intro_to_Spatial/NDVI_time_series.html
# Geared to using modis images, but may be possible to map some of the approaches to landsat. The landsat
# data would have to be downloaded directly from USGS using their earth explorer tool.

# https://r.geocompx.org/solutions/index.html


# ###############################
# path/workspace
# ###############################


path = paste0(getwd(),'/')


WorkSpace = 'BUDM_Isl_NDVI_1_30_25.RData' 


# load(paste0(path,WorkSpace))  

# save.image(paste0(path,WorkSpace))  




theme_set(theme_bw())
cbbPalette <- c("#cccccc", "#000000", "#F0E442", "#E69F00", "#D55E00", "#a50f15", "#56B4E9", "#0072B2", "#009E73", "#006d2c", "#CC79A7","#756bb1")


# ###########################
# ROIs
# ###########################

# =========================
# "Fri Feb 28 16:21:46 2025"
# Checking shapefiles from Megan
# =========================

deer_30yr_depo_shp <- sf::st_read('./data/30yr_Depo_Age/CENWP_LCR_DepoAge_30_Deer.shp')

mapview(deer_30yr_depo_shp)


lord_30yr_depo_shp <- sf::st_read('./data/30yr_Depo_Age/CENWP_LCR_DepoAge_30_Lord.shp')

mapview(lord_30yr_depo_shp)

rice_30yr_depo_shp <- sf::st_read('./data/30yr_Depo_Age/CENWP_LCR_DepoAge_30_Rice.shp')
mapview(rice_30yr_depo_shp)



  # =========================
  # Rice Island
  # =========================
  
    # ---  Convert GEP .kml polygon -> shapefile 

    # [creates an error: 3D polygon somehow] rice_poly_lowtide <- sf::read_sf('../GEP/Rice_Poly_7_1996_lowtide.kml')
      # rice_poly_08_2000 <- sf::read_sf('../GEP/rois/rice/Rice_poly_8_2000.kml') |>
      #                         st_zm(drop = TRUE, what = 'ZM')
      # 
      # 
      # rice_poly_08_2023 <- sf::read_sf('../GEP/rois/rice/Rice_poly_8_2023.kml') |>
      #                         st_zm(drop = TRUE, what = 'ZM')
      # 
    # The above were renamed to lowtide ROIs. Below are some new hightide ROIs and I am using their areal difference
    # as the ROI for NDVI calculations.
      
      rice_poly_hightide_08_2003 <- sf::read_sf('../GEP/rois/rice/Rice_poly_HighTide_8_2003.kml') |>
                                        st_zm(drop = TRUE, what = 'ZM')
      
      rice_poly_hightide_04_2024 <- sf::read_sf('../GEP/rois/rice/Rice_poly_HighTide_4_2024.kml') |>
        st_zm(drop = TRUE, what = 'ZM')
      
      tmap(rice_poly_hightide_08_2003)
      
      
      # Manually traced diff between the above 2 polygons for just the NW tip
      
      rice_poly_HighTide_NWTipDelta <- sf::read_sf('../GEP/rois/rice/Rice_Isl_NWtip_delta_2024_2003.kml') |>
        st_zm(drop = TRUE, what = 'ZM')
      
    # --- checks:
      roi <-rice_poly_08_2000
      class(roi)
      # "sf"         "tbl_df"     "tbl"        "data.frame"
      
      
      mapviewOptions(fgb = FALSE)
      mapview(roi)

  # ===========================
  # Change in area: 2000 vs. 2023
  # ===========================
  
    # :::::::::::::::::::::::::
    # Low tide polys
    # :::::::::::::::::::::::::
      
      A_rice_2023 <- sf::st_area(rice_poly_08_2023)
      A_rice_2000 <- sf::st_area(rice_poly_08_2000)
           
      # --- Check (compare this area estimate to GEP::<polygon_name>::Info ) 
      sf::st_area(rice_poly_08_2023)
      # 1751393 [m^2]
      # GEP: 0.69 miles^2
      # (2.59e+6) * 0.69 = 1787100 (close)
      
      # --- change in Area over time
      sf::st_area(rice_poly_08_2023) - sf::st_area(rice_poly_08_2000)
      # 77882.3 [m^2]
      # 
      # 77882.3/(2.59e+6)
      # 0.03007039 miles^2
      # 7.7882.3 Hectares

    # :::::::::::::::::::::::::
    # High tide polys
    # :::::::::::::::::::::::::
    
      x = sf::st_area(rice_poly_hightide_04_2024) - sf::st_area(rice_poly_hightide_08_2003) |> 
      # 5724.424 [m^2]
      units::set_units(x, 'ha')
      # 0.5724424 [ha]
      # 0.05724424 = 5724.424/1e5 hectares
      
      # --- just NW tip delta:
      x = sf::st_area(rice_poly_HighTide_NWTipDelta)
      # 24369.01 [m^2]
      
      units::set_units(x, 'ha')
      # 2.436901 [ha]
      
    # ===========================
    # Export shapefile for GEE ROI
    # ===========================

      # :::::::::::::::::::::
      # Low tide
      # :::::::::::::::::::::
    
        sf::st_write(rice_poly_08_2023, '../GEE/rois/rice/Rice_Poly_08_2023.shp')

      # :::::::::::::::::::::
      # High tide
      # :::::::::::::::::::::
    
        sf::st_write(rice_poly_hightide_04_2024, '../GEE/rois/rice/Rice_ROI_HighTide_04_2024.shp')
        
        sf::st_write(rice_poly_hightide_08_2003, '../GEE/rois/rice/Rice_ROI_HighTide_08_2003.shp')
 
 
        
  # =========================
  # Lord Island
  # =========================
        
        # ---  Convert GEP .kml polygon -> shapefile 
        
        # [creates an error: 3D polygon somehow] rice_poly_lowtide <- sf::read_sf('../GEP/Rice_Poly_7_1996_lowtide.kml')
        lord_roi_08_2000 <- sf::read_sf('../GEP/rois/lord/Lord_Isl_ROI_08_2000.kml') |>
          st_zm(drop = TRUE, what = 'ZM')
        
        
        lord_roi_06_2023 <- sf::read_sf('../GEP/rois/lord/Lord_Isl_ROI_06_2023.kml') |>
          st_zm(drop = TRUE, what = 'ZM')
        
        
        sf::st_write(lord_roi_08_2000, '../GEE/rois/lord/Lord_ROI_08_2000.shp')
        
        sf::st_write(lord_roi_06_2023, '../GEE/rois/lord/Lord_ROI_08_2003.shp')
        
        # importing these back in will include the geometry, whereas the original file is just a list
        lord_roi_08_2000.shp <- sf::st_read('../GEE/rois/lord/Lord_ROI_08_2000.shp')  
        class(test)
        
        lord_roi_06_2023.shp <- sf::st_read('../GEE/rois/lord/Lord_ROI_08_2003.shp')
        
# ###########################
# GEE NDVI image import
# ###########################
# import NDVI images from GEE





# ###########################
# Appendix A. Lessons
# ###########################

# [Fails]: KMLtoSHAPE::kml_to_shape('../GEP/Rice_Poly_7_1996_lowtide.kml','../GEE/Rice_Poly_7_1996_lowtide.shp')
# Error in data.frame(...) : arguments imply differing number of rows: 1, 6

# --------------------
# shapefile dimension issue
# --------------------
# The polygons exported from Google Earth Pro (GEP) have an added dimension. They are
# getting saved w/ 3 dimensions even though they have an altitude of zero:

# <GEP:Image:Info>'Altitude': clamped to ground

# --- fails
roi_test <- sf::read_sf('../GEP/rois/tests/Rice_Poly_2000_test.kml') 

class(roi_test)
# "sf"         "tbl_df"     "tbl"        "data.frame"

sf::st_write(roi_test, '../GEE/rois/tests/Rice_Poly_2000_test.shp')
#Error: Write error.
# In addition: Warning messages:
#   1: In abbreviate_shapefile_names(obj) :
#   Field names abbreviated for ESRI Shapefile driver
# 2: In CPL_write_ogr(obj, dsn, layer, driver, as.character(dataset_options),  :
#   GDAL Error 6: Geometry type of `3D Polygon' not supported in shapefiles.  Type can be overridden 
#   with a layer creation option of SHPT=POINT/ARC/POLYGON/MULTIPOINT/POINTZ/ARCZ/POLYGONZ/MULTIPOINTZ/MULTIPATCH.

st_geometry(roi_test)
# Geometry set for 1 feature 
# Geometry type: POLYGON
# Dimension:     XYZ
# Bounding box:  xmin: -123.7207 ymin: 46.24639 xmax: -123.6882 ymax: 46.25583
# z_range:       zmin: 0 zmax: 0
# Geodetic CRS:  WGS 84
# POLYGON Z ((-123.7198 46.24703 0, -123.7161 46....

# --- works
roi_test <- sf::read_sf('../GEP/rois/tests/Rice_Poly_2000_test.kml') |>
              st_zm(drop = TRUE, what = 'ZM')

st_geometry(roi_test)
# Geometry set for 1 feature 
# Geometry type: POLYGON
# Dimension:     XY
# Bounding box:  xmin: -123.7207 ymin: 46.24639 xmax: -123.6882 ymax: 46.25583
# Geodetic CRS:  WGS 84
# POLYGON ((-123.7198 46.24703, -123.7161 46.2463...
  
sf::st_write(roi_test, '../GEE/rois/tests/Rice_Poly_2000_test.shp')
# Writing layer `Rice_Poly_2000_test' to data source `../GEE/rois/tests/Rice_Poly_2000_test.shp' using driver `ESRI Shapefile'
# Writing 1 features with 2 fields and geometry type Polygon.
# Warning message:
#   In abbreviate_shapefile_names(obj) :
#   Field names abbreviated for ESRI Shapefile driver



# ###########################
# Appendix B. Island NDVI x time
# ###########################
# Note terra is the updated version of raster, while starts tries to improve on both

library(stars)
library(gdalcubes)


  # ========================
  # single image processing
  # ========================

  # Rice Island :: Landsat images

  #[fails]gdal_info('../GEE/images/ice_Max_NDVI_2000.tif')

  # [works, but going to try stars] terra::describe('../GEE/images/rice/Rice_Max_NDVI_tetrahedon_2000.tif')

    img <- stars::read_stars('../GEE/images/rice/Rice_Max_NDVI_2000.tif')

    # stars object with 2 dimensions and 1 attribute
    # attribute(s):
    #   Min.      1st Qu.      Median       Mean    3rd Qu.     Max.  NA's
    # Rice_Max_NDVI_2000.tif  -0.05891007 -0.008141954 0.007369594 0.02245503 0.02411463 0.344698 15420
    # dimension(s):
    #   from  to offset      delta refsys point x/y
    # x    1 365 -123.7  8.983e-05 WGS 84 FALSE [x]
    # y    1 113  46.26 -8.983e-05 WGS 84 FALSE [y]

    plot(img)
    

rice_2000_ex <- raster::raster('../GEE/images/Rice_Max_NDVI_2000.tif')

raster::crs(rice_2000_ex)


raster::nlayers(rice_2000_ex)
# 1

raster::cellStats(rice_2000_ex, stat = 'mean')
# -0.007802106

raster::cellStats(rice_2000_ex, stat = 'sd')
#0.04098965

  # ========================
  # Import image stack
  # ========================


    # --- Rice (entire) area
    img_stack.files = list.files("../GEE/images/rice/entire_island", pattern = ".tif", recursive = TRUE, full.names = TRUE) 
    
    # --- Rice (delta/new) area
    img_stack.files = list.files("../GEE/images/rice/delta_island", pattern = ".tif", recursive = TRUE, full.names = TRUE) 

    # --- Lord (delta/new) area
    #img_stack.files = list.files("../GEE/images/lord", pattern = ".tif", recursive = TRUE, full.names = TRUE) 
    
    # data cubes (gdalcubes/stars, maybe terra) seem useful but designed to work directly with the satellite imagery.
    # also, gdalcubes::create_image_collection() stackes individual images in a list sames as (or similar to) the 
    # raster::stack(). 
    
    # basename(Rice_Landsat.files)
    # gdalcubes::create_image_collection(Rice_Landsat.files, file.path('./data', "Rice_Landsat_Images_2000_2023.db"), quiet = TRUE) 
    
    
    
      # img_stack <- raster::stack(img_stack.files)
      # class      : RasterStack 
      # dimensions : 113, 365, 41245, 18  (nrow, ncol, ncell, nlayers)
      # resolution : 8.983153e-05, 8.983153e-05  (x, y)
      # extent     : -123.7209, -123.6881, 46.24662, 46.25677  (xmin, xmax, ymin, ymax)
      # crs        : +proj=longlat +datum=WGS84 +no_defs 
      # names      : NDVI.1, NDVI.2, NDVI.3, NDVI.4, NDVI.5, NDVI.6, NDVI.7, NDVI.8, NDVI.9, NDVI.10, NDVI.11, NDVI.12, NDVI.13, NDVI.14, NDVI.15, ... 
      
      # maybe better w/ terra: https://oceanhealthindex.org/news/raster_to_terra/
      img_stack <- terra::rast(img_stack.files)
      # class       : SpatRaster 
      # dimensions  : 113, 365, 18  (nrow, ncol, nlyr)
      # resolution  : 8.983153e-05, 8.983153e-05  (x, y)
      # extent      : -123.7209, -123.6881, 46.24662, 46.25677  (xmin, xmax, ymin, ymax)
      # coord. ref. : lon/lat WGS 84 (EPSG:4326) 
      # sources     : Rice_Max_NDVI_2000.tif  
      # Rice_Max_NDVI_2001.tif  
      # Rice_Max_NDVI_2002.tif  
      # ... and 15 more source(s)
      # names       : NDVI, NDVI, NDVI, NDVI, NDVI, NDVI, ... 
      
      
      
      
      N <- nchar(img_stack.files[1])
      
      years <- unlist(lapply(img_stack.files,function(x){stringr::str_sub(x, -8,-5)}))
      names(img_stack) <- years
      
      # --- rename
      Rice_EntireIsland_Landsat7_stack <- img_stack
      Lord_Landsat7_stack <- img_stack
      
    # ========================
    # Plotting
    # ========================
    # https://r-tmap.github.io/tmap-book/nutshell.html
    
      # --- Rice (entire island)
      Rice_EntireIsland_NDVI_ex2023 <-tm_shape(Rice_EntireIsland_Landsat7_stack$`2023`) +
                                          tm_raster(col.scale = tm_scale_continuous(values = ndvicols)) +
                                          #tm_shape(delta_rice_shp) +
                                          tm_lines(lwd = 2) +
                                          tm_layout(main.title = "Rice Island ROI",bg.color = "lightblue")
      
      tmap_save(Rice_EntireIsland_NDVI_ex2023,'./figs/maps/Rice_EntireIsland_NDVI_ex2023.png')
      
      
      
      # --- delta area / site
      
   
      delta_rice_shp <- sf::st_intersection(rice_poly_hightide_04_2024,rice_poly_hightide_08_2003)
      
      #delta_rice_shp <- sf::st_difference(rice_poly_hightide_04_2024,rice_poly_hightide_08_2003)
      
      # no: delta_lord_shp <- terra::intersect(lord_roi_06_2023.shp,lord_roi_08_2000.shp)
      
      delta_lord_shp <- sf::st_intersection(lord_roi_08_2000.shp,lord_roi_06_2023.shp)
      
      # --- select specific image for NDVI
      breaks <- seq(-1, 1, by = 0.01)
      ndvicols <- colorRampPalette(c("#662506", "white", "forestgreen"))(length(breaks) - 1)
      
      # image(r2021, col = ndvicols)
      
      # Region of interest
      tm_Rice_ROI_Demo <- tm_shape(img_stack$`2023`) +
                            tm_raster(col.scale = tm_scale_continuous(values = ndvicols)) +
                              tm_shape(delta_rice_shp) +
                                tm_lines(lwd = 2) +
                            tm_layout(main.title = "Rice Island ROI",bg.color = "lightblue")
      
      tmap_save(tm_Rice_ROI_Demo, "./figs/tm_Rice_ROI_Demo.png")
    
   
      # --- using tmap [not working yet]
      
      #: Images in the srneed to include geo
      
      # tm_basemap() + 
      #   
      #   tm_shape(rice_poly_08_2000) +  # Specify the base map geometry
      #   
      #   tm_raster(r2000) 
      
  # ========================
  # Summary stats
  # ========================
      
      rm(d)
      
      ndvi.m <- terra::global(img_stack, "mean", na.rm=TRUE)
      ndvi.sd <- terra::global(img_stack, "sd", na.rm=TRUE)
      
      d <- tibble(year = as.numeric(rownames(ndvi.m)), ndvi.m = ndvi.m$mean, ndvi.sd = ndvi.sd$sd) 
        
      # --- rename
      # rice_ndvi_max_deltaIsl <- d
      lord_ndvi_max_deltaIsl <- d
        
        ggplot(d, aes(year, ndvi.m)) +
          geom_point() +
          geom_linerange(aes(ymin = ndvi.m - ndvi.sd, ymax = ndvi.m + ndvi.sd)) +
          geom_smooth(method = "lm",se=FALSE) +
          theme_bw()
        
      d2 <- d |> filter(year != 2021)
      
      
      ggplot(d2, aes(year, ndvi.m)) +
        geom_point() +
        geom_linerange(aes(ymin = ndvi.m - ndvi.sd, ymax = ndvi.m + ndvi.sd)) +
        geom_smooth(method = "lm",se=FALSE) +
        theme_bw()
      
      
      r2021 <- Rice_Landsat7_stack$`2021`
      
      # fast plot
      breaks <- seq(-1, 1, by = 0.01)
      ndvicols <- colorRampPalette(c("#7f2704", "white", "forestgreen"))(length(breaks) - 1)
      
      image(r2021, col = ndvicols)
      
      
      # :::::::::::::::::::::::::::::
      # Plots for export
      # :::::::::::::::::::::::::::::
      
      
        # --- Rice Island
        p <- rice_ndvi_max_deltaIsl |> filter(year != 2021)
        
        Rice_NDVI_x_time_plot <- ggplot(p, aes(year, ndvi.m)) +
                                  geom_point(size = 2) +
                                  geom_linerange(aes(ymin = ndvi.m - ndvi.sd, ymax = ndvi.m + ndvi.sd)) +
                                  geom_smooth(method = "lm",se=FALSE, lwd = 2, col = 'darkgreen') +
                                  coord_cartesian(ylim = c(-0.1, 0.4)) +
                                  xlab('Year') +
                                  ylab('NDVI\n (spatial mean of maximum seasonal values)') +
                                  ggtitle('Rice Island (Ecohydraulic zone: 1)') +
                                  theme_bw()
        
        ggsave('./figs/Rice_NDVI_x_time_plot.tiff',Rice_NDVI_x_time_plot, width = 5, height = 3.5, dpi = 150)
        
        # --- Lord Island
        p <- lord_ndvi_max_deltaIsl 
        
        Lord_NDVI_x_time_plot <- ggplot(p, aes(year, ndvi.m)) +
          geom_point(size = 2) +
          geom_linerange(aes(ymin = ndvi.m - ndvi.sd, ymax = ndvi.m + ndvi.sd)) +
          geom_smooth(method = "lm",se=FALSE, lwd = 2, alpha = 0.5, col = 'darkgreen') +
          coord_cartesian(ylim = c(-0.1, 0.4)) +
          xlab('Year') +
          ylab('NDVI\n (spatial mean of maximum seasonal values)') +
          ggtitle('Lord Island (Ecohydraulic zone: 3)') +
          theme_bw()
        
        ggsave('./figs/Lord_NDVI_x_time_plot.tiff',Lord_NDVI_x_time_plot, width = 5, height = 3.5, dpi = 150)
        
        
        
   
  # ###########################
  # Appendix C. Buffer tests
  # ###########################
  # Buffer tests conducted at 3 sites:
  #   Rice (-123.707251, 46.249660)
  #   Lord ()
  #   Deer ()
  
   
    
    # =========================
    # refs
    # =========================     
    
    #   USGS Earth Explorer - landsat view & download: https://earthexplorer.usgs.gov/
    #   [Guidance on working with USGS Landsat data in R]: https://michaelminn.net/tutorials/r-landsat/index.html
    #   Landsat file naming convention: https://www.usgs.gov/faqs/what-naming-convention-landsat-collections-level-1-scenes
     
    # Using the Landsat 7 ETM+ collection
    #   https://www.usgs.gov/centers/eros/science/usgs-eros-archive-landsat-archives-landsat-7-enhanced-thematic-mapper-plus
        
        
    # =========================
    # USGS Landsat (Earth Explorer)
    # =========================  
      
        # :::::::::::::::::::::
        # Tests
        # :::::::::::::::::::::
        
          # --------------------
          # ROI shapefiles
          # --------------------
        
            rice_roi <- sf::read_sf('../data/30yr_Depo_Age/CENWP_LCR_DepoAge_30_Rice.shp') 
            
            st_crs(rice_roi)
            
            
            terra::crs(rice_roi, describe=T)
            name authority   code area         extent
            # NAD_1983_StatePlane_Oregon_North_FIPS_3601_Feet      ESRI 102726 <NA> NA, NA, NA, NA
            
            rice_roi2 <- rice_roi |>
                          st_transform(crs = 2269)
                            
            
            
            # check: mapview(rice_roi)
        
          # --------------------
          # Landsat files
          # --------------------
        
            # --- extract directory names and strip suffixes to create file names
            files <- list.files(paste0(path,'../data/landsat/tests'), full.names=FALSE, recursive=F)   
            
        # need to automate the extraction of the date
        # this + various versions fail: map(files, .~str_sub(start = 18, end = 25))
            d <- character()
            for(i in 1:length(files)){
              
              d[i] <- str_sub(files[i], 18,25)
            }
            
            dates <- unique(d)
            
            for(i in 1:length(dates)){
              
              fnames <- paste0('../data/landsat/tests/',files[grepl(dates[i],files)])
              
              img_stack <- raster::stack(fnames) |>
                            map(., st_as_sf)
                            #st_as_sf() |>
                            st_crs(5703) |>
                            st_crop(rice_roi)                     
              
              img_stack_r <- lapply(X = img_stack, FUN = crop, y = rice_roi)
            }
           
 
            
            
# ############################
# Apppendix X. Sean Site Tests
# ############################

        # rice_roi <- sf::read_sf('../data/30yr_Depo_Age/CENWP_LCR_DepoAge_30_Rice.shp') |>
        #                 st_transform(crs = 2269)
        #     
        # lord_roi <- sf::read_sf('../data/30yr_Depo_Age/CENWP_LCR_DepoAge_30_Lord.shp') |>
        #               st_transform(crs = 2269)
        
        # seems better to work w/ terra
        lord_roi_terra <- terra::vect('../data/30yr_Depo_Age/CENWP_LCR_DepoAge_30_Lord.shp') |>
                            terra::project('EPSG:2269')
        
        terra::crs(lord_roi_terra, describe= T)
        
              
        mapview(lord_roi, color = cbbPalette[4], lwd = 3)
                      
            
        # ras <- sf::st_read('../data/LCR_BUDMs/tests/Max_NDVI/Landsat7_MaxNDVI_CloudFiltered_NDVIGreaterThan0_1999.tif')      
        #     # Error: Cannot open "/Users/birdy/Research/2025/budm/data/LCR_BUDMs/tests/Max_NDVI/Landsat7_MaxNDVI_CloudFiltered_NDVIGreaterThan0_1999.tif"; 
            # The source could be corrupt or not supported. See `st_drivers()` for a list of supported formats. 
         
       
        # system.time(d_r2000_ras <- raster::raster('../data/LCR_BUDMs/tests/Max_NDVI/Landsat7_MaxNDVI_CloudFiltered_NDVIGreaterThan0_2000.tif')) 
        # #  user  system elapsed 
        # # 0.743   0.009   0.759 
        # 
        # system.time(d_r2000_terra <- terra::rast('../data/LCR_BUDMs/tests/Max_NDVI/Landsat7_MaxNDVI_CloudFiltered_NDVIGreaterThan0_2000.tif')) 
        # # user  system elapsed 
        # # 0.004   0.000   0.004 
        # 
        # system.time(d_r2000_star <- raster::raster('../data/LCR_BUDMs/tests/Max_NDVI/Landsat7_MaxNDVI_CloudFiltered_NDVIGreaterThan0_2000.tif'))
        # # user  system elapsed 
        # # 0.743   0.009   0.759 
        # 
        # 
        # system.time(d_r2000_terraT <- d_r2000_terra |> terra::project('EPSG:2269'))
        # #  user  system elapsed 
        # # 7.324   0.330   7.754 
        
        
        st_crs(lord_roi) == st_crs(d_r2000_terraT)
        terra::crs(lord_roi_terra) == terra::crs(d_r2000_terraT)
        system.time(d_r2000_terraTC <- d_r2000_terraT |> terra::crop(lord_roi_terra))
        
        
        
        # --- read in a series of yearly images
        d_r2000_terra <- terra::rast('../data/LCR_BUDMs/tests/Max_NDVI/Landsat7_MaxNDVI_CloudFiltered_NDVIGreaterThan0_2000.tif') |>
          terra::project('EPSG:2269') |>
          terra::crop(lord_roi_terra)
        
        d_r2001_terra <- terra::rast('../data/LCR_BUDMs/tests/Max_NDVI/Landsat7_MaxNDVI_CloudFiltered_NDVIGreaterThan0_2001.tif') |>
          terra::project('EPSG:2269') |>
          terra::crop(lord_roi_terra)
        
        d_r2023_terra <- terra::rast('../data/LCR_BUDMs/tests/Max_NDVI/Landsat7_MaxNDVI_CloudFiltered_NDVIGreaterThan0_2023.tif') |>
                            terra::project('EPSG:2269') |>
                            terra::crop(lord_roi_terra)
        
        delta <- d_r2023_terra - d_r2000_terra
        
        #delta_df<- as.data.frame(delta, xy = TRUE)
        
        mapview(d_r2000_terra) +
          mapview(d_r2023_terra) +
          mapview(delta) +
          mapview(lord_roi_terra, color = cbbPalette[4], lwd = 3)
        
        # Issue w/ NaN's resulting in missing values where we should see green
        
        
        # replace NA w/ zero
        d_r2000_terraA <- d_r2000_terra
        d_r2000_terraB <- d_r2000_terra
        
        d_r2000_terraB[is.na(d_r2000_terraB)] <- 0
        
        deltaA <- d_r2001_terra - d_r2000_terraA
        deltaB <- d_r2001_terra - d_r2000_terraB
        
        
        library(tidyterra)
        
        # ======================================
        # Yearly NDVI standardized to intial conditions
        # ======================================
         
        
        # The sites we are looking at across the LCR vary in how long ago DM was deposited.
        # Each site is composed of a series of ROI's that are identified by when the last placement
        # occurred. We are starting with the oldest layer, 30 +. One problem with this is that
        # these locations can vary in how far back beyond 30 yrs. it has been
        # While we have tried to control for this by focusing on only the oldest ROI's
        
          # ::::::::::::::::::::::::::::::::::::
          # Tests runs 
          # ::::::::::::::::::::::::::::::::::::
            
            # ---------------------------------
            # tests
            # ---------------------------------
        
              # --- read in N files
              files  <- list.files(path = '../data/LCR_BUDMs/tests/Max_NDVI',
                                   recursive=T,
                                   pattern="\\.tif$",
                                   full.names=T)
              
              
              # test_stack <- terra::rast(files[2:5]) |>
              test_stack <- terra::rast(files) |>
                terra::project('EPSG:2269') |>
                terra::crop(lord_roi_terra)
              
              # yrs <- str_sub(files[2:5],-8,-5)
              # names(test_stack) <- yrs
              
              
              # --- extract first year
              yr0 <- terra::subset(test_stack, '1999')
              
              yr0 <- subset(test_stack, 1) 
              
              test_stackN <- test_stack
              
              for(i in 1:dim(test_stackN)[3]){
                
                test_stackN[[i]] <- test_stackN[[i]] - yr0
              } 
              # my_func <- function(x, img) { x - img } 
              # 
              # # Apply the function to the stack
              # 
              # result <- stackApply(test_stack, indices=c(rep(1, 3), rep(2, 2)), fun=my_mean_func) 
              # 
              # # grrr... not working: test_stack_norm <- app(test_stack, fun = function(i, na.rm = TRUE){i - yr0})
              # 
              # rN1 <- terra::subset(test_stack, '2001') - yr0
              # mapview(subset(test_stack, '2001')) +
              #   mapview(rN1) +
              #   mapview(lord_roi_terra, color = cbbPalette[4], lwd = 3)
              
            # ---------------------------------
            # Baseline - unchanged
            # ---------------------------------
          
              # --- read in N files
              files  <- list.files(path = '../data/LCR_BUDMs/tests/Max_NDVI',
                                   recursive=T,
                                   pattern="\\.tif$",
                                   full.names=T)
              
              
              # test_stack <- terra::rast(files[2:5]) |>
              lord_stack <- terra::rast(files) |>
                terra::project('EPSG:2269') |>
                terra::crop(lord_roi_terra)
              
              # --- rename layers
              years <- unlist(lapply(files,function(x){stringr::str_sub(x, -8,-5)}))
              names(lord_stack) <- years
              
              
              # ---- calculate spatial means (original, not standardized)
              ndvi.m <- terra::global(lord_stack, "mean", na.rm=TRUE)
              ndvi.sd <- terra::global(lord_stack, "sd", na.rm=TRUE)
              
              # check on how the mean is calculated. Arithmetic
              x <- values(lord_stack[['1999']])
              mean(x, na.rm = TRUE)
              # 0.2383742
              ndvi.m[1,]
              # 0.2383742
              
              # ---- Combine values
              
              d1 <- tibble(Site = 'Lord', Standardized = FALSE, NA_rm = FALSE, year = as.numeric(rownames(ndvi.m)), 
                           ndvi.m = ndvi.m$mean, ndvi.sd = ndvi.sd$sd) 
              
              d1 |>
                ggplot(aes(year, ndvi.m)) +
                geom_point() +
                geom_smooth(method = "lm", se=FALSE, lwd = 1)
              
              # slope? [0.000712 ]
              lm(ndvi.m ~ year, data = d1)
              
              mapview(lord_stack[['1999']], at = seq(0,1, 0.1)) +
                mapview(lord_stack[['2000']], at = seq(0,1, 0.1))
          # -------------------------------
          # Test (1): Standardize  
          # -------------------------------
          # Standardize each raster to the differene betwen values at time t and t_0 (first year)
            
            # --- extract first year
            yr0 <- terra::subset(lord_stack, '1999')
            
            # --- manually loop through stack and standardize each (year) layer
            lord_stackS <- lord_stack
            
            for(i in 1:dim(lord_stackS)[3]){
              
              lord_stackS[[i]] <- lord_stack[[i]] - yr0
              
            } 
            ndviS.m <- terra::global(lord_stackS, "mean", na.rm=TRUE)
            ndviS.sd <- terra::global(lord_stackS, "sd", na.rm=TRUE)
        
            d2 <- tibble(Site = 'Lord', Standardized = TRUE, NA_rm = FALSE, year = as.numeric(rownames(ndvi.m)), 
                    ndvi.m = ndviS.m$mean, ndvi.sd = ndviS.sd$sd) 
        
        
            d13 <- bind_rows(d1, d2)
        
            lord_stand_plot <- d13 |>
                                ggplot(aes(year, ndvi.m, col = Standardized)) +
                                geom_point() +
                                geom_smooth(method = "lm", se=FALSE, lwd = 1)
        
            ggsave('./figs/tests/lord_stand_plot.jpg', lord_stand_plot, width = 4.5, height=4, dpi = 200)
        
        mapview(lord_stack[["1999"]], at = seq(0,1, 0.1)) +
          mapview(lord_stack[["2000"]], at = seq(0,1, 0.1))  
            mapview(lord_stackS[["2000"]], at = seq(0,1, 0.1))    
            
        mapview(lord_stack[["1999"]], at = seq(0,1, 0.1)) +
          mapview(lord_stack[["2000"]], at = seq(0,1, 0.1)) +
            mapview(lord_stack[["2010"]], at = seq(0,1, 0.1)) +
              mapview(lord_stack[["2015"]], at = seq(0,1, 0.1)) +
                mapview(lord_stack[["2023"]], at = seq(0,1, 0.1))
        
        # --- standardized
        mapview(lord_stackS[["1999"]], at = seq(0,1, 0.1)) +
          mapview(lord_stackS[["2000"]], at = seq(0,1, 0.1)) +
           mapview(lord_stackS[["2015"]], at = seq(0,1, 0.1)) +
                mapview(lord_stackS[["2023"]], at = seq(0,1, 0.1))
            
        # --- ? what is going between 1999 & 2000 ?
        mapview(lord_stack[["1999"]]) +
          mapview(lord_stack[["2000"]]) 
          
          # what is going on in 2010, 2014, & 2021?
          mapview(lord_stack[["2009"]], at = seq(0,1, 0.1)) +  
            mapview(lord_stack[["2010"]], at = seq(0,1, 0.1)) +
              mapview(lord_stack[["2013"]], at = seq(0,1, 0.1)) +
                mapview(lord_stack[["2014"]], at = seq(0,1, 0.1)) +
                mapview(lord_stack[["2020"]], at = seq(0,1, 0.1)) +
                  mapview(lord_stack[["2021"]], at = seq(0,1, 0.1)) 
          +
                    mapview(lord_roi_terra)
        
      # --------------------------------------------------
      # Test (2): Standardize & replace NA w/ 0 
      # --------------------------------------------------
        
        lord_stackN2 <- lord_stack
        
        # replace NA (or NaN) w/ 0
        lord_stackN2[is.na(lord_stackN2)] <- 0
        
        # check:
        # x <- values(lord_stackN2)
        # summary(x)
        
        # --- extract first year as a baseline
        yr0 <- terra::subset(lord_stackN2, '1999')
        
        
        # adjust all ndvi values relative to baseline
        
        for(i in 1:dim(lord_stackN2)[3]){
          
          lord_stackN2[[i]] <- lord_stackN2[[i]] - yr0
        } 
        
        # ---- calculate spatial mean
        ndvi.m <- terra::global(lord_stackN2, "mean", na.rm=TRUE)
        ndvi.sd <- terra::global(lord_stackN2, "sd", na.rm=TRUE)
          
          dN2 <- tibble(Site = 'Lord', Standardized = TRUE, NA_rm = TRUE, year = as.numeric(rownames(ndvi.m)), 
                       ndvi.m = ndvi.m$mean, ndvi.sd = ndvi.sd$sd) 
          
          
          d3 <- bind_rows(dd, dN2)
          
          # Since the visual inspection above suggests that negative values are caused by tidal changes,
          # 
          
          lord_stand_narm_plot <- d3 |>
                                  filter(Standardized == TRUE) |>
                                  ggplot(aes(year, ndvi.m, col = NA_rm)) +
                                  geom_point() +
                                  geom_smooth(method = "lm", se=FALSE, lwd = 1)
          
          ggsave('./figs/tests/lord_stand_narm_plot.jpg', width = 4.5, height=4, dpi = 200)
          
          
      # --------------------------------------------------
      # Test (3): Standardize, replace NA w/ 0, & recenter intercept 
      # --------------------------------------------------
      # When standardizing, we loose informaiton related to the
      # true intercept. Here we fold that back in by adding the 
      # initial year's values to each standardized one.
          
          # adjust all ndvi values relative to baseline
          lord_stackN3 <- lord_stackN2
          
          for(i in 1:dim(lord_stackN3)[3]){
            
            lord_stackN3[[i]] <- lord_stackN2[[i]] - yr0
          } 
          
          
           