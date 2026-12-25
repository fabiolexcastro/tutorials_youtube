
# Load libraries ----------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse, jsonlite)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# Function to download ----------------------------------------------------
down.dane <- function(layr, vars){
  
  # layr <- 'BD_10_IPM/FeatureServer/1'; vars <- 'ipm'
  cat('To download: ', vars, '\n')
  lnk <- paste0('https://hosting.pdp.unfpa.org/arcgis/rest/services/Hosted/', layr, 
                '/query?where=1=1&outFields=divipola,', vars, '&returnGeometry=false&f=json')
  tbl <- fromJSON(lnk)$features$attributes
  return(as_tibble(tbl))
  
}

# To download -------------------------------------------------------------

## DANE - Censo 2018 (servicio de UNFPA)
pbrz <- down.dane(layr = 'BD_10_IPM/FeatureServer/1', vars = 'departamento,municipio,total_personas,ipm')
nbis <- down.dane(layr = 'BD_13_VFI/FeatureServer/1', vars = 'nbi,deficit')
anlf <- down.dane(layr = 'BD_23_Analfabetismo/FeatureServer/0', vars = 'analfabetismo')

## MinEducación - 2018 (datos.gov.co)
educ <- read_csv('https://www.datos.gov.co/resource/nudc-7mev.csv?a_o=2018&$limit=5000', col_types = cols(c_digo_municipio = 'c'))
educ |> filter(municipio == 'Medellín')
pbrz |> filter(mpio == 'Medellín')

## DNP - MDM 2018 (script 01)
mdmn <- read_csv('data/tbl/mdm_dnp.csv', col_types = cols(codigo = 'c')) %>% filter(anio == 2018)

# To select the variables -------------------------------------------------
pbrz <- pbrz %>% select(codigo = divipola, dpto = departamento, mpio = municipio, poblacion = total_personas, ipm)
nbis <- nbis %>% select(codigo = divipola, nbi, deficit)
anlf <- anlf %>% select(codigo = divipola, analfab = analfabetismo)
educ <- educ %>% mutate(c_digo_municipio = str_pad(c_digo_municipio, 5, pad = '0')) %>% select(codigo = c_digo_municipio, cob_media = cobertura_neta_media, desercion = deserci_n)
educ |> filter(codigo == '05001')
mdmn <- mdmn %>% select(codigo, gestion, resultados, mdm)

# To join the tables ------------------------------------------------------
tble <- list(pbrz, nbis, anlf, educ, mdmn) %>% 
  reduce(left_join, by = 'codigo') %>% 
  mutate(mpio = str_trim(mpio))

# To check ----------------------------------------------------------------
nrow(tble)
colSums(is.na(tble))
summary(tble)

# To write the table ------------------------------------------------------
write_csv(tble, 'data/tbl/socioeco_2018.csv')
tble <- read_csv('data/tbl/socioeco_2018.csv', show_col_types = FALSE)
tble
