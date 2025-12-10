
# Setup R -----------------------------------------------------------------
library(pacman)
p_load(terra, fs, sf, tidyverse, ggpubr, patchwork, RColorBrewer, lubridate, ggspatial, elevatr, patchwork, ggspatial, glue, geodata, tidyterra)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Load data ---------------------------------------------------------------

## Vector data
iso  <- 'COL'
shpf <- geodata::gadm(country = iso, level = 1, path = './tmpr')
shpf <- st_as_sf(shpf)
wrld <- geodata::world(resolution = 1, path = './tmpr')
wrld <- st_as_sf(wrld)

## Raster 
fles <- dir_ls('./tif/worldclim', regexp = '.tif$')
fles <- as.character(fles)

prec <- grep('prec_monthly', fles, value = T)
prec <- rast(prec)
tmin <- grep('tmin_monthly', fles, value = T)
tmin <- rast(tmin)
tmax <- grep('tmax_monthly', fles, value = T)
tmax <- rast(tmax)

### To change the colnames
names(prec) <- paste0('prec_', 1:12)
names(tmin) <- paste0('tmin_', 1:12)
names(tmax) <- paste0('tmax_', 1:12)

# Calculate average for the tasm and cum for the sum ----------------------
tmin <- mean(tmin)
tmax <- mean(tmax)
prec <- sum(prec)

names(tmin) <- 'tmin'
names(tmax) <- 'tmax'
names(prec) <- 'prec'

# Draw the maps -----------------------------------------------------------

## Function
make.map <- function(rst, clr){
  
  # rst <- tmin
  # clr <- RColorBrewer::brewer.pal(n = 9, name = 'YlOrRd')  
  
  ## To start!
  cat('To start the process!\n')
  nme <- names(rst)
  
  if(nme == 'tmin'){
    ttl <- 'Temperatura mínima'
    unt <- '°C'
  } else if(nme == 'tmax'){
    ttl <- 'Temperatura máxima'
    unt <- '°C'
  } else if(nme == 'prec'){
    ttl <- 'Precipitación'
    unt <- 'mm'
  }
  
  ## Draw the map 
  gg <- ggplot() + 
    geom_spatraster(data = rst) +
    scale_fill_gradientn(colors = clr, na.value = 'transparent') + 
    geom_sf(data = shpf, fill = NA, col = 'grey30') +
    labs(caption = 'Adaptado de Worldclim 2.1', fill = unt) +
    ggtitle(label = ttl) + 
    coord_sf() +
    theme_bw() +
    theme(
      axis.text.x = element_text(size = 6), 
      axis.text.y = element_text(size = 6, angle = 90, hjust = 0.5),
      legend.position = 'right', 
      plot.title = element_text(face = 'bold', hjust = 0.5),
      legend.key.width = unit(0.3, 'line'), 
      legend.key.height = unit(5, 'line')
    )
  
  ggsave(plot = gg, filename = paste0('./png/maps/maps_', nme, '.jpg'), units = 'in', width = 6, height = 7.5, dpi = 300, create.dir = T)
  return(gg)
  
}

## To draw the map 
gg.tmin <- make.map(rst = tmin, clr = brewer.pal(n = 9, name = 'YlOrRd')) + scale_fill_gradientn(colors = brewer.pal(n = 9, name = 'YlOrRd'), limits = c(-7, 35), name = '°C')
gg.tmax <- make.map(rst = tmax, clr = brewer.pal(n = 9, name = 'YlOrRd')) + scale_fill_gradientn(colors = brewer.pal(n = 9, name = 'YlOrRd'), limits = c(-7, 35), name = '°C')
gg.prec <- make.map(rst = prec, clr = brewer.pal(n = 9, name = 'BrBG'))

##
gg.final <- gg.tmin + gg.tmax + gg.prec +
  plot_layout(ncol = 3, guides = "collect") &
  theme(legend.position = "right")


## Join temperature maps into only one
gg.tasm <- ggpubr::ggarrange(gg.tmin, gg.tmax, ncol = 2, nrow = 1, common.legend = T, legend = 'right')
gg.tasm
gg.allp <- ggpubr::ggarrange(gg.tasm, gg.prec, ncol = 2, nrow = 1, common.legend = F, legend = 'right')
gg.allp



ggsave(plot = gg.allp, filename = './png/maps/mapa_tmin-tmax-prec.jpg', units = 'in', width = 10, height = 6, dpi = 300, create.dir = T)

# NDVI --------------------------------------------------------------------
ndvi <- dir_ls('H:/Mi unidad/NDVI MODIS', regexp = '.tif$')
ndvi <- as.character(ndvi)
ndvi <- rast(ndvi)

## To select Amazonas
per1 <- gadm(country = 'PER', level = 1, path = './tmpr')
amaz <- per1[per1$NAME_1 == 'Amazonas',]

## To extract by mask
ndvi <- terra::crop(ndvi, amaz)
ndvi <- terra::mask(ndvi, amaz)

# VHI ---------------------------------------------------------------------

## Fuente: https://www.star.nesdis.noaa.gov/smcd/emb/vci/VH/index.php
## Guide: https://www.star.nesdis.noaa.gov/jpss/documents/UserGuides/Vegetation_Health_EUM.pdf

# VHI	Interpretación
# > 60	Vegetación saludable
# 40–60	Estado moderado
# < 40	Estrés significativo
# < 20	Sequía severa / estrés extremo

## Colombia + Peru 
col.per <- wrld[wrld$NAME_0 %in% c('Peru', 'Colombia'),]
year <- 2024
weeks <- sprintf("%03d", 1:52)  # semanas 001 al 052

urls <- paste0(
  "https://www.star.nesdis.noaa.gov/data/pub0018/VHPdata4users/data/Blended_VH_4km/geo_TIFF/",
  "VHP.G04.C07.j01.P",
  year,
  weeks,
  ".VH.VHI.tif"
)

for(i in 2:length(urls)){
  
  ## To download
  cat(i, '\n')
  urle <- urls[i]
  dout <- paste0('./tif/vhi/', basename(urle))
  download.file(url = urle, destfile = dout, mode = 'wb')
  
  ## To read the result
  rstr <- rast(dout)
  rstr <- terra::ifel(rstr == -9999, NA, rstr)
  rstr <- terra::crop(rstr, col.per)
  rstr <- terra::mask(rstr, col.per)  
  
  terra::writeRaster(x = rstr, filename = paste0('./tif/vhi/col_per/col_per_', basename(dout)), overwrite = T)
  
}

##
fles <- as.character(dir_ls('./tif/vhi/col_per'))
rstr <- rast(fles)
plot(rstr[[2]])
52/4
