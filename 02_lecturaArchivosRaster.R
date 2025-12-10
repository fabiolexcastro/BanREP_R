
# Setup R -----------------------------------------------------------------
library(pacman)
p_load(terra, fs, sf, tidyverse, patchwork, ggspatial, glue, geodata)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Download climate --------------------------------------------------------

iso <- 'COL' # 'PER' 

## Raster data
prec <- geodata::worldclim_country(country = iso, var = 'prec', path = './tmpr')
tmax <- geodata::worldclim_country(country = iso, var = 'tmax', path = './tmpr')
tmin <- geodata::worldclim_country(country = iso, var = 'tmin', path = './tmpr')

## Vector data 
adm1 <- geodata::gadm(country = iso, level = 1, path = './tmpr')
adm0 <- geodata::gadm(country = iso, level = 0, path = './tmpr')

# To extract by mask ------------------------------------------------------
plot(prec[[1]])
prec <- terra::crop(prec, adm0)
prec <- terra::mask(prec, adm0)
plot(prec[[1]])

tmin <- terra::crop(tmin, adm0)
tmin <- terra::mask(tmin, adm0)

tmax <- terra::crop(tmax, adm0)
tmax <- terra::mask(tmax, adm0)

# Write the rasters -------------------------------------------------------
dout <- './tif/worldclim'
dir_create(dout) # Create the directory

terra::writeRaster(x = prec, filename = './tif/worldclim/prec_monthly.tif', overwrite = TRUE)
terra::writeRaster(x = tmin, filename = './tif/worldclim/tmin_monthly.tif', overwrite = TRUE)
terra::writeRaster(x = tmax, filename = './tif/worldclim/tmax_monthly.tif', overwrite = TRUE)

# Map algebra -------------------------------------------------------------

## Thermal amplitude
dfrn <- tmax - tmin

## Sum precipitation 
prec.sum <- sum(prec)

## Average temperature (year)
tmin.avg <- mean(tmin)
tmax.avg <- mean(tmax)

## Average temperature (monthly)
tavg <- (tmin + tmax) / 2

# Reclassify raster -------------------------------------------------------

## Matrix
start <- seq(0, 8000, by = 1000)
end   <- seq(1000, 9000, by = 1000)
id    <- seq_along(start)

lbls <- cbind(start, end, id)

## To classify
clsf <- terra::classify(prec.sum, lbls, include.lowest = T)
clsf
plot(clsf)

## Raster to polygon
clsf.pol <- terra::as.polygons(clsf)

# To write the results ----------------------------------------------------

## Raster
terra::writeRaster(x = dfrn, filename = './tif/worldclim/therman_amplitude.tif')
terra::writeRaster(x = prec.sum, filename = './tif/worldclim/prec_sum.tif')
terra::writeRaster(x = tmin.avg, filename = './tif/worldclim/tmin_avg.tif')
terra::writeRaster(x = tmax.avg, filename = './tif/worldclim/tmax_avg.tif')
terra::writeRaster(x = tavg, filename = './tif/worldclim/tavg_monhly.tif')

## Shapefile 
terra::writeVector(x = clsf.pol, filename = './shp/prec_classify.shp')





