
# Setup R -----------------------------------------------------------------
library(pacman)
p_load(terra, fs, sf, tidyverse, ggpubr, RColorBrewer, lubridate, ggspatial, elevatr, patchwork, ggspatial, glue, geodata, tidyterra)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

## Rendimientos de cultivos
## Fuente: https://www.datos.gov.co/Agricultura-y-Desarrollo-Rural/Evaluaciones-Agropecuarias-Municipales-EVA/2pnw-mmge/about_data

# Load data ---------------------------------------------------------------

## Vector data ------------------------------------------------------------
mpio <- st_read('./gpkg/mpios.gpkg')
dpto <- rmapshaper::ms_dissolve(input = mpio, field = 'DPTO_CNMBR')
wrld <- geodata::world(resolution = 1, path = './tmpr')

## Datos de rendimientos de cultivos --------------------------------------
enag <- read.table('./tbl/Evaluaciones_Agropecuarias_Municipales_EVA_20251209.csv', sep = ';', header = TRUE)
enag <- as_tibble(enag)

## To filter just for coffee and clean the table
cffe <- filter(enag, SUBGRUPO..DE.CULTIVO == 'CAFE')
cffe <- dplyr::select(cffe, DEPARTAMENTO, MUNICIPIO, CÓD..MUN., AÑO, Área.Sembrada..ha., Área.Cosechada..ha., Producción..t., Rendimiento..t.ha.)
cffe <- cffe %>% setNames(c('dpto', 'mpio', 'codigo', 'year', 'sembrada', 'cosechada', 'prod', 'rdto'))
cffe <- mutate(
  cffe, 
   codigo = parse_number(codigo),
   year = parse_number(year), 
   sembrada = parse_number(sembrada), 
   cosechada = parse_number(cosechada), 
   prod = parse_number(prod)
  )

cffe

## Summarise (average by all the years)
cffe <- cffe %>% 
  group_by(dpto, mpio, codigo) %>% 
  reframe(
    sembrada = mean(sembrada, na.rm = T), 
    cosechada = mean(cosechada, na.rm = T),
    prod = mean(prod, na.rm = T),
    rdto = mean(rdto, na.rm = T)
  )

## Join shapefile with the table
mpio <- mutate(mpio, MPIO_CCNCT = as.numeric(MPIO_CCNCT))
cffe.sftr <- inner_join(mpio, cffe, by = c('MPIO_CCNCT' = 'codigo'))
plot(dplyr::select(cffe.sftr, rdto))

## Draw a map
g.rdto <- ggplot() + 
  geom_sf(data = st_as_sf(wrld), fill = 'grey80', col = 'grey20') +
  geom_sf(data = dpto, fill = 'grey90', col = 'grey30') +
  geom_sf(data = cffe.sftr, aes(fill = rdto, col = rdto)) + 
  scale_fill_gradientn(colors = brewer.pal(n = 9, name = 'YlOrBr')) +
  scale_color_gradientn(colors = brewer.pal(n = 9, name = 'YlOrBr'), guide = FALSE) +
  geom_sf(data = dpto, fill = NA, col = 'grey30') +
  coord_sf(xlim = c(-79, -68), ylim = c(-4, 12)) + 
  labs(x = 'Lon', y = 'Lat', fill = 'Rdto (ton/ha)', title = 'Rendimientos café 2007-2017', caption = 'Adaptado de\nMinisterio de Agricultura y Desarrollo Rural') +
  theme_bw() + 
  theme(
    legend.position = 'right', 
    legend.key.height = unit(5, 'line'),
    legend.key.width = unit(0.2, 'line'),
    text = element_text(family = 'Segoe UI'),
    plot.title = element_text(face = 'bold', hjust = 0.5), 
    axis.text.y = element_text(angle = 90, hjust = 0.5)
  )  +
  annotation_scale(location =  "bl", width_hint = 0.5, text_family = 'georg', text_col = 'grey60', bar_cols = c('grey60', 'grey99'), line_width = 0.2) +
  annotation_north_arrow(location = "tr", which_north = "true", 
                         pad_x = unit(0.1, "in"), pad_y = unit(0.2, "in"), 
                         style = north_arrow_fancy_orienteering(text_family = 'georg', text_col = 'grey40', line_col = 'grey60', fill = c('grey60', 'grey99'))) 

ggsave(plot = g.rdto, filename = './png/maps/rendimiento_cafe_colombia.jpg', units = 'in', width = 6, height = 7, dpi = 300, create.dir = T)


## Capacidad de Uso de las tierras - Departamento de Valle del Cauca
# https://www.colombiaenmapas.gov.co/?e=-84.58567493164063,-4.094560556505078,-63.99729602539609,14.040527565618206,4686&b=igac&u=0&t=43&servicio=1451

capa <- terra::vect('./gpkg/CAPACIDAD_VALLE_CAUCA_100K.gdb')
plot(capa)
as_tibble(as.data.frame(capa)) %>% pull(USOS_RECOMENDADOS) %>% table() %>% as.data.frame() %>% as_tibble()

vall <- mpio[mpio$DPTO_CNMBR == 'VALLE DEL CAUCA',]
vall <- vect(vall)
capa <- project(capa, 'EPSG:4326')
capa.vall <- terra::intersect(capa, vall)
capa.vall
capa.cali <- capa.vall[capa.vall$MPIO_CNMBR == 'CALI',]

ggplot() + 
  geom_sf(data = st_as_sf(capa.cali), aes(fill = USOS_RECOMENDADOS)) + 
  coord_sf() + 
  theme_minimal() + 
  theme(
    legend.position = 'bottom', 
    axis.text.x = element_text(size = 5), 
    axis.text.y = element_text(size = 5)
  ) + 
  guides(fill = guide_legend(nrow = 28)) 
