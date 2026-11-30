# =============================================================================
# Script:       ridgeline_relief.R
# Created:      112826
# =============================================================================
#
# Overview:
#   A scrip that creates ridgeline relief,fron a KML bouding box
#
# Data/Inputs/Files
#  A KML of the bounding area
#
# Returns/Output:
#   A raw DEM
#   A reduced DEM
#   The plotted ridgeline relief
#
# Script outline:
#   1. Setup
#   2. Pick and read the KML
#   3. Bounding box, reproject, buffer
#   4. Download the DEM
#   5. Reduce the resolution
#   6. Build stacked lines
#   7. Check and save
#
# NOTES
#   - Work in UTM 10N (EPSG:32610) so buffer and spacing are in meters.
#   - Line 1 is the southernmost row (front of the poster).
#
# =============================================================================


# 1. Setup ---------------------------------------------------------------------

# Fixing the mirror on a fresh session
options(repos = c(CRAN = "https://cloud.r-project.org"))

# Installing packages on a fresh session 
install.packages(c("terra", "elevatr", "ggplot2", "sf", "XML"))

# Loading the libraries on a fresh session
library(terra)
library(elevatr)
library(ggplot2)
library(sf)
    

# 2. KML Bounding Box  -----------------------------------------------------
# Using the select file as an option 
kml_path <- file.choose()                      
kml_path

# Creating polygons, EPSG:4326
aoi_poly <- vect(kml_path)
aoi_poly                                        


# 3. Creating the bounding box and Buffer ------------------------------------------

# margin around the box, in meters
buffer_m <- 100                                 

# Creating a "box" around the KML bounding box
aoi_ext  <- ext(aoi_poly)                       
aoi_bbox <- as.polygons(aoi_ext, crs = "EPSG:4326")

# creating the buffer
aoi_utm  <- project(aoi_bbox, "EPSG:32610")    
aoi_buff <- buffer(aoi_utm, width = buffer_m, joinstyle = "rounded")

# creating a rectangle out of the bounding area (cleans it up)
aoi_final <- as.polygons(ext(aoi_buff), crs = "EPSG:32610")

#plotting the bounding area
plot(aoi_final)
plot(aoi_utm, add = TRUE)


# 4. Download the DEM ----------------------------------------------------------
# per sources "each +1 doubles the detail"
dem_zoom <- 12                                  

# calling elevatr 
aoi_sf <- st_as_sf(aoi_final)                 

dem <- get_elev_raster(
  locations = aoi_sf,
  z         = dem_zoom,
  clip      = "bbox"
)
dem <- rast(dem)                                

# making sure CRS is the same
if (!same.crs(dem, "EPSG:32610")) dem <- project(dem, "EPSG:32610")

res(dem); dim(dem); minmax(dem)

#plotting the DEM
plot(dem)

writeRaster(dem, "data/dem.tif", overwrite = TRUE)


# 5. Reducing for linework -----------------------------------------------------
# options for number of ridgelines
target_lines <- 100                            
agg_factor   <- floor(nrow(dem) / target_lines)

# Options for visulization: 
# - "mean" smooths the terrain
# - "max" would exaggerate peaks
dem_small <- if (agg_factor > 1) {
  aggregate(dem, fact = agg_factor, fun = "mean")
} else {
  dem                                          
}
names(dem_small) <- "elev"

dim(dem_small)
plot(dem_small)

writeRaster(dem_small, "data/dem_small.tif", overwrite = TRUE)


# 6. Building the lines -------------------------------------------------------
dem_df <- as.data.frame(dem_small, xy = TRUE, na.rm = FALSE)
# expect: x, y, elev
names(dem_df)                                   

anyNA(dem_df$elev)
dem_df <- dem_df[!is.na(dem_df$elev), ]

# y increases northward in UTM, so sorting ascending puts the south row at 1
dem_df$line_id <- match(dem_df$y, sort(unique(dem_df$y)))

 # 1 = true scale; increase for more dramatic features 
vert_exag <- 1                                 
 # spacing between lines (meters)
line_gap  <- 100                               

dem_df$y_plot <- dem_df$elev * vert_exag + dem_df$line_id * line_gap


# 7. Check and save ------------------------------------------------------------
head(dem_df)
nrow(dem_df)
length(unique(dem_df$line_id))                

# Test plot: stacked lines, no styling
ggplot(dem_df, aes(x, y_plot, group = line_id)) +
  geom_line()

saveRDS(dem_df, "data/ridgelines.rds")


