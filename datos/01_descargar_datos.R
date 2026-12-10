library(tidyverse)
library(eurostat)

df_search <- search_eurostat(pattern = "debt" , type= "all")

get_eurostat("gov_10dd_edpt1", time_format = "num") %>%
  filter(str_length(geo) == 2 | geo %in% c("EU27_2020", "EA20")) %>%
  label_eurostat(code = "geo") %>%
  select(geo = geo_code,pais = geo,sector,unit,na_item,
         year = TIME_PERIOD,valor = values) %>%
  write_csv("./datos/eurostat_deuda.csv")

get_eurostat_geospatial(resolution = "20", nuts_level = "0", year = 2024) %>%
  select(geo,geometry) %>%
  write_rds("./datos/geometrias_europa.rds")

giscoR::gisco_get_countries(resolution = "20")%>%
  select(geometry) %>%
  write_rds("./datos/paises_fondo.rds")

#- Intereses de la deuda pública en % del PIB (gov_10a_main)
#- D41PAY = intereses pagados
get_eurostat("gov_10a_main", time_format = "num") %>%
  filter(unit == "PC_GDP", sector == "S13", na_item == "D41PAY") %>%
  filter(str_length(geo) == 2 | geo %in% c("EU27_2020", "EA20")) %>%
  label_eurostat(code = "geo") %>%
  select(geo = geo_code, pais = geo, year = TIME_PERIOD, valor = values) %>%
  write_csv("./datos/eurostat_intereses.csv")
