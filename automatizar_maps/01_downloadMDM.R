
getwd()

# Load libraries ----------------------------------------------------------
require(pacman)
pacman::p_load(tidyverse)

g <- gc(reset = T)
rm(list = ls())
options(scipen = 999, warn = -1)

# To download -------------------------------------------------------------

## DNP - Medición del Desempeño Municipal (MDM), datos.gov.co
link <- 'https://www.datos.gov.co/resource/nkjx-rsq7.csv?$limit=50000'
tble <- read_csv(link, col_types = cols(.default = 'c'))

# To tidy the table -------------------------------------------------------
tble <- tble %>% 
  filter(indicador != 'Grupo de dotaciones iniciales') %>% 
  mutate(dato = as.numeric(dato), 
         indicador = recode(indicador, 'Componente de gestión' = 'gestion', 'Componente de resultados' = 'resultados', 'MDM' = 'mdm')) %>% 
  select(codigo = codigo_entidad, departamento, municipio = entidad, anio, indicador, dato) %>% 
  pivot_wider(names_from = indicador, values_from = dato)

unique(tble$anio)

# To check ----------------------------------------------------------------
count(tble, anio)
summary(tble)

# To write the table ------------------------------------------------------
dir.create('data/tbl', recursive = T, showWarnings = F)
write_csv(tble, 'data/tbl/mdm_dnp.csv')
head(tble)
