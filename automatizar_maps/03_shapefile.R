
# Load libraries ----------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, rmapshaper, sf)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# To read the data --------------------------------------------------------
tble <- read_csv('data/tbl/socioeco_2018.csv', col_types = cols(codigo = 'c'))

## Municipios - DANE (servicio de UNFPA)
link <- 'https://hosting.pdp.unfpa.org/arcgis/rest/services/Hosted/BD_10_IPM/FeatureServer/1/query?where=1=1&outFields=divipola&outSR=4326&maxAllowableOffset=0.001&f=geojson'
mpio <- read_sf(link)
plot(st_geometry(mpio))

# Departamentos -----------------------------------------------------------
link <- 'https://hosting.pdp.unfpa.org/arcgis/rest/services/Hosted/BD_10_IPM/FeatureServer/2/query?where=1=1&outFields=cod_depto,departamento&outSR=4326&f=geojson'
dpto <- read_sf(link) %>% select(codigo = cod_depto, dpto = departamento) %>% st_make_valid() %>% st_transform(crs = 9377)
st_write(dpto, 'data/shp/dptos.shp', layer_options = 'ENCODING=UTF-8', delete_dsn = T)

# To join the table -------------------------------------------------------
mpio <- mpio %>% 
  select(codigo = divipola) %>% 
  st_make_valid() %>% 
  inner_join(tble, by = 'codigo') %>% 
  st_transform(crs = 9377)

# To check ----------------------------------------------------------------
nrow(mpio)
plot(mpio['ipm'], border = NA)

# To write the layers -----------------------------------------------------
dir.create('data/shp', showWarnings = F)
st_write(mpio, 'data/shp/mpios_socioeco.shp', layer_options = 'ENCODING=UTF-8', delete_dsn = T)

## GeoPackage: conserva los NA (el shapefile no los maneja bien)
st_write(mpio, 'data/shp/mpios_socioeco.gpkg', delete_dsn = T)

# Get departments ---------------------------------------------------------
dpto <- ms_dissolve(input = mpio, field = 'dpto')
st_write(dpto, './data/shp/dpto.shp')
    
# Valid topology ----------------------------------------------------------
mpio <- st_make_valid(mpio)

# End ---------------------------------------------------------------------


    