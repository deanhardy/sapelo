#========================================================================
# script for identifying predicted spring tides of any NOAA tide station
# by: dean hardy
#========================================================================

rm(list=ls())

library(terra)
library(sf)

# define data directory
datadir <- '/Users/dhardy/Library/CloudStorage/OneDrive-UniversityofSouthCarolina/r_data/sapelo/spatial-data/basemap/'

# 1. Prepare raster and vector data (must share the same CRS)
r1 <- rast(paste0(datadir, "/img.tif"))
r2 <- rast(paste0(datadir, "/img2.tif"))
# Combine into a single spatial extent
r <- merge(r1, r2)
com_vec <- vect(paste0(datadir,"/communities"))
par_vec <- vect(paste0(datadir,"/parcels"))
wls_vec <- vect(paste0(datadir,"/wls"))
# v4 <- vect(system.file("/ditches.shp", package = "terra"))
# v5 <- vect(system.file("/reefs.shp", package = "terra"))
# v6 <- vect(system.file("/structures.shp", package = "terra"))

com_vec <- project(com_vec, crs(r))
par_vec <- project(par_vec, crs(r))
wls_vec <- project(wls_vec, crs(r))

# 2. Save vector temporarily (e.g., as GeoPackage) so GDAL can read it
# Write multiple SpatVectors into one GeoPackage using layer names and insert = TRUE
tmp_gpkg <- tempfile(fileext = ".gpkg")
writeVector(par_vec, tmp_gpkg, layer = "Parcels", insert = TRUE)
writeVector(wls_vec, tmp_gpkg, layer = "WLS_Sites", insert = TRUE)
writeVector(com_vec, tmp_gpkg, layer = "Communities", overwrite = TRUE)

# 3. Write your INT1U raster to a temporary GeoTIFF
tmp_tif <- tempfile(fileext = ".tif")
writeRaster(r, 
            tmp_tif, 
            datatype = "FLT4S", 
            overwrite = TRUE,
            gdal = c("COMPRESS=ZSTD", "PREDICTOR=3", "TILED=YES"))

# 5. Translate raster to GeoPDF with the vector overlay
gdal_utils(
  util = "translate",
  source = tmp_tif,
  destination = "basemep.pdf",
  options = c(
    "-of", "PDF",
    "-co", paste0("OGR_DATASOURCE=", tmp_gpkg),
    "-co", "OGR_DISPLAY_FIELD=name", # Optional: attribute column shown in PDF layer tree
    "-co", "OGR_DISPLAY_LAYER_NAMES=Parcels,WLS_Sites,Communities" # Optional: display name in PDF viewer
  )
)

# 5. Clean up the temporary file
unlink(tmp_tif)
