


# Setup R -----------------------------------------------------------------
library(pacman)
p_load(terra, fs, sf, rgbif, tidyverse, ggpubr, RColorBrewer, lubridate, ggspatial, elevatr, patchwork, ggspatial, glue, geodata, tidyterra)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

## Tremarctos: https://ipt.biodiversidad.co/parquesnacionales/resource?r=osolashermosas&request_locale=en

# Load data ---------------------------------------------------------------

## Vector data -----------------------------------------------------------
col1 <- geodata::gadm(country = 'COL', level = 1, path = './tmpr')
per1 <- geodata::gadm(country = 'PER', level = 1, path = './tmpr')
cali <- terra::vect('./shp/Densidad_poblacion_barrio_2005.shp')
cmns <- terra::vect('./shp/Comunas.shp')

## Tabular ---------------------------------------------------------------

### Censo arboreo 
arbo <- read_csv('./tbl/arboles_cali.csv', show_col_types = FALSE)

### Incendios
fire <- read_csv('./tbl/fire_archive_M-C61_694575.csv', show_col_types = FALSE)

### Tremarctos ornatus (oso de anteojos)
trmt <- read.table('./tbl/occurrence.txt', sep = '\t', header = T)
trmt <- as_tibble(trmt)


