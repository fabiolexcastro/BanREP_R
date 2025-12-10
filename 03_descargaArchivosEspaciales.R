
# Setup R -----------------------------------------------------------------
library(pacman)
p_load(terra, fs, sf, tidyverse, elevatr, patchwork, ggspatial, glue, geodata)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# 1. Descaga división Administrativa --------------------------------------

## World
wrld <- geodata::world(resolution = 1, level = 0, path = './tmpr')
wrld$GID_0
wrld$NAME_0

## By country [iso]

### Colombia
col0 <- geodata::gadm(country = 'COL', level = 0, path = './tmpr')
col1 <- geodata::gadm(country = 'COL', level = 1, path = './tmpr')
col2 <- geodata::gadm(country = 'COL', level = 2, path = './tmpr')

### Perú
per0 <- geodata::gadm(country = 'PER', level = 0, path = './tmpr')
per1 <- geodata::gadm(country = 'PER', level = 1, path = './tmpr')
per2 <- geodata::gadm(country = 'PER', level = 2, path = './tmpr')

# 2. Descarga Elevación ---------------------------------------------------

## Geodata
srtm.col <- geodata::elevation_30s(country = 'COL', path = './tmpr', mask = TRUE)
srtm.per <- geodata::elevation_30s(country = 'PER', path = './tmpr', mask = TRUE)
plot(srtm.col)
plot(srtm.per)

par(mfrow = c(1, 2))
for(i in 1:2){
  plot(list(
    srtm.col,
    srtm.per
  )[[i]])
}
par(mfrow = c(1, 1))

## More resolution
valle <- col1[col1$NAME_1 == 'Valle del Cauca',]
srtm.valle <- elevatr::get_elev_raster(locations = st_as_sf(valle), z = 9)
srtm.valle <- terra::crop(rast(srtm.valle), valle)
srtm.valle <- terra::mask(srtm.valle, valle)

res(srtm.valle)[1] * 111.11
plot(srtm.valle)

# 3. Precipitación --------------------------------------------------------
iso  <- 'COL'
prec <- geodata::worldclim_country(country = iso, var = 'prec', path = './tmpr')

# 4. Temperatura ----------------------------------------------------------
tmax <- geodata::worldclim_country(country = iso, var = 'tmax', path = './tmpr')
tmin <- geodata::worldclim_country(country = iso, var = 'tmin', path = './tmpr')

# 5. Variables bioclimáticas ----------------------------------------------
bioc <- geodata::worldclim_country(country = iso, var = 'bioc', path = './tmpr')

# 6. Uso del suelo --------------------------------------------------------

## Descarga
cvrs <- c("trees", "grassland", "shrubs", "cropland", "built", "bare", "snow", "water", "wetland", "mangroves", "moss")
land <- map(.x = cvrs, .f = function(i){
  cat('Landcover: ', i, '\n')
  rstr <- geodata::landcover(var = i, path = './tmpr')
  return(rstr)
})

## Extracción por Máscara
iso <- 'COL'
shpf <- geodata::gadm(country = iso, level = 0, path = './tmpr')
land <- map(.x = 1:length(land), .f = function(i){
  rstr <- terra::crop(land[[i]], shpf)
  rstr <- terra::mask(rstr, shpf)
  return(rstr)
})

# 7. MapSPAM --------------------------------------------------------------
spamCrops()
cffe.hrvs <- geodata::crop_spam(crop = 'acof', var = 'harv_area', path = './tmpr')
names(cffe.hrvs)
cffe.hrvs <- terra::crop(cffe.hrvs, shpf)
cffe.hrvs <- terra::mask(cffe.hrvs, shpf)
cffe.hrvs <- terra::ifel(cffe.hrvs[[1]] == 0, NA, cffe.hrvs[[1]])

# 8. CropGRIDS -----------------------------------------------------------

## Descarga: https://figshare.com/articles/dataset/CROPGRIDS/22491997
## Article: https://www.nature.com/articles/s41597-024-03247-7

cocoa <- rast(dir_ls('./tmpr', regexp = '.nc$'))
plot(cocoa)
cocoa <- terra::crop(cocoa, shpf)
cocoa <- terra::mask(cocoa, shpf)

# 9. NDVI -----------------------------------------------------------------

## Go to Google Earth Engine
## https://code.earthengine.google.com/

## Script: https://code.earthengine.google.com/0ded753cde11b5a12c3a5b934f0b32ec




