

# Setup R -----------------------------------------------------------------
library(pacman)
p_load(terra, fs, sf, tidyverse, lubridate, ggspatial, elevatr, patchwork, ggspatial, glue, geodata)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Web page ----------------------------------------------------------------

# www.epsg.io
# EPSG Codes to check

# https://diva-gis.org/data.html
# Road 

# https://firms.modaps.eosdis.nasa.gov/
# Nasa-FIRMS

# Load data ---------------------------------------------------------------

## Download limits 
peru <- gadm(country = 'PER', level = 1, path = './tmpr')
colo <- gadm(country = 'COL', level = 1, path = './tmpr')
wrld <- world(resolution = 1, path = './tmpr')

## Roads
colo.road <- terra::vect('./shp/COL_roads.shp')
peru.road <- terra::vect('./shp/PER_roads.shp')

## Fires
colo.fire <- read_csv('./tbl/fire_archive_M-C61_687154.csv', show_col_types = FALSE)

# To project (meters) -----------------------------------------------------

## Polygons
colo.proj <- terra::project(colo, 'EPSG:3116')
peru.proj <- terra::project(peru, 'EPSG:5389')

## Polylines
colo.road <- terra::project(colo.road, 'EPSG:3116')
peru.road <- terra::project(peru.road, 'EPSG:5389')

# To calculate the area ---------------------------------------------------

## To calculate the area
colo.km <- terra::expanse(colo.proj, unit = 'km')
peru.km <- terra::expanse(peru.proj, unit = 'km')

## Add the area as a column into the shapefile 
colo.proj$km <- colo.km
peru.proj$km <- peru.km

## Which one is the biggest department
colo.proj$NAME_1[which.max(colo.proj$km)]
peru.proj$NAME_1[which.max(peru.proj$km)]

## Which one is the smallest department
colo.proj$NAME_1[which.min(colo.proj$km)]
peru.proj$NAME_1[which.min(peru.proj$km)]

# To calculate the distance for the roads ---------------------------------

## To calculate the distance
colo.road.ds <- st_length(st_as_sf(colo.road))
colo.road$distance_mt <- colo.road.ds
peru.road.ds <- st_length(st_as_sf(peru.road))
peru.road$distance_mt <- peru.road.ds

## Get the summary for each type of road
colo.road.tbl <- colo.road %>% 
  as.data.frame() %>% 
  mutate(distance_mt = as.numeric(distance_mt)) %>% 
  group_by(RTT_DESCRI) %>% 
  reframe(distance_mt = sum(distance_mt)) %>% 
  arrange(desc(distance_mt)) %>% 
  mutate(country = 'Colombia')

peru.road.tbl <- peru.road %>% 
  as.data.frame() %>% 
  mutate(distance_km = as.numeric(distance_mt)) %>% 
  group_by(RTT_DESCRI) %>% 
  reframe(distance_mt = sum(distance_mt)) %>% 
  arrange(desc(distance_mt)) %>% 
  mutate(country = 'Peru')

road.tbl <- rbind(colo.road.tbl, peru.road.tbl)

## Draw a graphic
g.road <- ggplot(data = drop_na(road.tbl), aes(x = RTT_DESCRI, y = distance_km / 1000, fill = country)) + 
  geom_col(position = 'dodge') + 
  labs(x = 'Tipo de vía', y = 'Distance (km)', title = 'Distancia por tipologia de vías - Colombia / Perú', fill = '',
       caption = 'Adaptado de DIVA-GIS (Data)') +
  theme_bw() +
  theme(
    legend.position = 'bottom',
    axis.text.y = element_text(angle = 90, hjust = 0.5), 
    plot.title = element_text(hjust = 0.5, face = 'bold')
  )

ggsave(plot = g.road, filename = './png/graphs/roads_distance_col-per.jpg', units = 'in', width = 6, height = 5, dpi = 300, create.dir = T)

# Count by departments [Fire] ------------------------------------------------

## Add the department for the table
colo.fire <- mutate(colo.fire, dpto = terra::extract(colo, colo.fire[,c('longitude', 'latitude')])$NAME_1, .before = 'latitude')

## Add the date
colo.fire <- mutate(colo.fire, year = year(acq_date), .after = 'dpto')

colo.fire.smmr <- colo.fire %>% 
  group_by(dpto) %>% 
  reframe(count = n()) %>% 
  arrange(desc(count))
colo.fire.smmr

colo.fire.smmr

## Join the shapefile with the summary table
colo <- inner_join(st_as_sf(colo), colo.fire.smmr, by = c('NAME_1' = 'dpto'))

## Draw the graph 
g.fire.col <- ggplot() + 
  geom_sf(data = colo, aes(fill = count), col = 'grey30') + 
  scale_fill_viridis_c() +
  geom_sf(data = st_as_sf(wrld), fill = NA, col = 'grey50') +
  coord_sf(xlim = c(-79, -66.8), ylim = c(-4.2, 13)) +
  labs(fill = 'Conteo incendios', 
       title = 'Cantidad de incendios por departamento\nAño 2024', 
       caption = 'Adaptado de NASA - FIRMS (2024)') +
  theme_bw() +
  theme(
    axis.text.y = element_text(angle = 90, hjust = 0.5),
    legend.position = 'right', 
    legend.key.height = unit(7, 'line'), 
    plot.title = element_text(face = 'bold', hjust = 0.5),
    legend.key.width = unit(0.5, 'line')
  ) +
  annotation_scale(location =  "bl", width_hint = 0.5, text_family = 'georg', text_col = 'grey60', bar_cols = c('grey60', 'grey99'), line_width = 0.2) +
  annotation_north_arrow(location = "tr", which_north = "true", 
                         pad_x = unit(0.1, "in"), pad_y = unit(0.2, "in"), 
                         style = north_arrow_fancy_orienteering(text_family = 'georg', text_col = 'grey40', line_col = 'grey60', fill = c('grey60', 'grey99'))) 

ggsave(plot = g.fire.col, filename = './png/maps/mapa_incendios-colombia_2024.jpg', units = 'in', width = 7, height = 8, dpi = 300, create.dir = T)



