
# Setup R -----------------------------------------------------------------
install.packages('pacman')
library(pacman)
p_load(terra, fs, sf, tidyverse, patchwork, ggspatial, glue, geodata)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Load data ---------------------------------------------------------------

## Simple Feature library
wrld.sf <- st_read('./shp/all_countries.shp')

## Terra library
wrld.tr <- vect('./shp/all_countries.shp')

# Plotting ----------------------------------------------------------------

## Simple feature / Terra
plot(st_geometry(wrld.sf))
plot(wrld.tr)

# Roads -------------------------------------------------------------------
road <- st_read('./shp/Jerarquizacion_vial.shp')

# Barrios -----------------------------------------------------------------
barr <- st_read('./shp/Densidad_poblacion_barrio_2015.shp')

# Comunas -----------------------------------------------------------------
comu <- st_read('./shp/Comunas.shp')

## Project 
comu.geo <- st_transform(comu, st_crs(4326))

# Filter ------------------------------------------------------------------
comu.03 <- filter(comu, comuna == 3)

# ¿Cuáles barrios ocupan la comuna 03? ------------------------------------
barr.03 <- terra::crop(vect(barr), vect(comu.03))
cat('Los barrios que hay  en la comuna 3 son:\n', paste0(barr.03$nombre, collapse = '\n'))

# Intersect Vías - Comunas ------------------------------------------------

## Vias + Comunas de Cali [ver tabla de atributos]
road.comu <- st_intersection(road, comu)
road.03 <- filter(road.comu, comuna == 3)

plot(vect(road.03))
plot(vect(comu.03), add = T, border = 'red', main = 'Vías de la comuna 3')

# Rivers ------------------------------------------------------------------
rvrs <- vect('./shp/Rios.shp')

# Clipping Comunas --------------------------------------------------------
rvrs <- terra::crop(rvrs, comu)
rvrs <- terra::mask(rvrs, vect(comu))

plot(vect(comu))
plot(rvrs, add = T, border = 'blue')

# Decreto 2811 de 1974 en su artículo 83 establece que las rondas hídricas protectoras
# deben tener un aislamiento de un máximo de hasta 30 metros, definie'dnola así: 
# "Una faja paralela a la línea de mareas máximas o a la del cauca permanente de ríos y lagos, hasta de 
# treinta (30) metros de ancho"

rvrs.bffr <- terra::buffer(rvrs, width = 30)
rvrs.bffr

# Count the protected area ------------------------------------------------
area.bffr <- terra::expanse(rvrs.bffr, unit = 'ha')
area.bffr
area.bffr <- tibble(river = rvrs.bffr$nombre, area = area.bffr)
area.bffr <- area.bffr %>% arrange(desc(area))
area.bffr <- mutate(area.bffr, river = gsub('Río ', '', river))
area.bffr <- mutate(area.bffr, river = gsub('Quebrada ', '', river))
area.bffr <- mutate(area.bffr, river = factor(river, levels = river))


# Draw the map ------------------------------------------------------------

comu.lab <- comu |> st_point_on_surface() |> st_as_sf()

gmap <- ggplot() + 
  geom_sf(data = comu, fill = 'grey80', col = 'grey90') +
  geom_sf(data = st_as_sf(rvrs.bffr), fill = '#9ecae1', col = '#3182bd', alpha = 0.7, linewidth = 0.3) + 
  coord_sf(datum = st_crs('EPSG:6249'), expand = FALSE) + 
  geom_sf_text(data = comu.lab, aes(label = comuna), size = 3, color = 'grey20', fontface = 'bold') +
  labs(x = '', y = '', title = 'Área de influencia de los ríos en\nSantiago de Cali') + 
  theme_bw(base_family = 'Segoe UI') +
  theme(
    axis.text.y = element_text(angle = 90, hjust = 0.5, size = 8),
    axis.text.x = element_text(size = 5),
    axis.title = element_blank(),
    plot.title = element_text(hjust = 0.5, face = 'bold', size = 12),
    plot.margin = margin(5, 5, 5, 5)
  ) +
  annotation_scale(location =  "bl", width_hint = 0.5, text_family = 'georg', text_col = 'grey60', bar_cols = c('grey60', 'grey99'), line_width = 0.2) +
  annotation_north_arrow(location = "tr", which_north = "true", 
                         pad_x = unit(0.1, "in"), pad_y = unit(0.2, "in"), 
                         style = north_arrow_fancy_orienteering(text_family = 'georg', text_col = 'grey40', line_col = 'grey60', fill = c('grey60', 'grey99'))) 

ggsave(plot = gmap, filename = './png/maps/mapa_rivers-cali.jpg', units = 'in', width = 6, height = 9, dpi = 300, create.dir = T)

# Draw a graph ------------------------------------------------------------

gbar <- ggplot(data = area.bffr, aes(x = river, y = area)) +
  geom_col(fill = '#9ecae1', col = '#3182bd') +
  labs(x = '', y = 'Área (hectáreas)', title = 'Área de protección por río') +
  theme_bw(base_family = 'Segoe UI') +
  theme(
    axis.text.y = element_text(angle = 90, hjust = 0.5, size = 8),
    axis.text.x = element_text(size = 8),
    plot.title = element_text(hjust = 0.5, face = 'bold', size = 12),
    plot.margin = margin(5, 5, 5, 5)
  )
gbar

# Join both graphs into only one ------------------------------------------
gcombo <- (gmap | gbar) + 
  plot_layout(heights = c(3, 1)) +
  plot_annotation(
    title = "Análisis espacial y cuantitativo de influencia de ríos en Cali",
    theme = theme(plot.title = element_text(hjust = 0.5, face = "bold"),
                  plot.caption = element_text(hjust = 1, size = 9),
                  text = element_text(family = 'Segoe UI')),
    caption = 'Fuente: IDESC - 2025'
  )
gcombo

ggsave(plot = gcombo, filename = './png/maps/mapa_rivers-cali_barras.jpg', units = 'in', width = 9, height = 6, dpi = 300, create.dir = T)
