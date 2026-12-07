library(tidyverse)
library(sf)
library(gt)

df_euro <- read_csv("./datos/eurostat_deuda.csv")
geometrias_europa <- read_rds("./datos/geometrias_europa.rds")
paises_fondo <- read_rds("./datos/paises_fondo.rds")

df <- df_euro %>%
  filter(sector == "General government",
         na_item == "Government consolidated gross debt",
         unit == "Percentage of gross domestic product (GDP)")

df_deuda <- df %>%
  filter(str_length(geo) == 2, year ==2025)
         

df_mapa <- left_join(geometrias_europa,df_deuda, by = "geo")

mapa1<- df_mapa%>%
  ggplot() +
  geom_sf(data = paises_fondo, fill = "grey90", color = "white", linewidth = 0.2) +
  geom_sf(aes(fill=valor),color = "white")+
  coord_sf(xlim = c(-25, 45), ylim = c(34, 72)) +
  scale_fill_steps2(breaks = c(30,60,90,120),limits = c(0,150),midpoint = 60, low = "#085",
                       mid = "#ffffbf", high = "#a50f15",na.value = "grey90") +
  labs(title = "El sur, el más endeudado",
       subtitle = "Deuda pública en % del PIB(2025). Límite de Maastricht(60%)",
       fill = "% del PIB",
       caption = "Fuente: Eurostat (gov_10dd_edpt1)") +
  theme_void() +
  theme(plot.title = element_text(face = "bold"))

mapa1


df_deuda2 <- df %>%filter(str_length(geo)==2,
                          year %in% c(2007,2012,2020,2025))
  
df_mapa2 <- inner_join(geometrias_europa,df_deuda2, by = "geo")

mapa2 <- df_mapa2%>%
  ggplot() +
  geom_sf(data = paises_fondo, fill = "grey90", color = "white", linewidth = 0.2) +
  geom_sf(aes(fill=valor),color = "white")+
  coord_sf(xlim = c(-25, 45), ylim = c(34, 72)) +
  scale_fill_steps2(breaks = c(30,60,90,120),limits = c(0,150),midpoint = 60, low = "#085",
                    mid = "#ffffbf", high = "#a50f15",na.value = "grey90") +
  facet_wrap(vars(year), ncol = 2) +
  labs(title = "La crisis de 2008 y el COVID disparan la deuda",
       subtitle = "Deuda pública en % del PIB(2007-2025). Límite de Maastricht(60%)",
       fill = "% del PIB",
       caption = "Fuente: Eurostat (gov_10dd_edpt1)") +
  theme_void() +
  theme(plot.title = element_text(face = "bold"))

##| fig-height: #| fig-width:

mapa2

#sector == "S13", unit == "PC_GDP", na_item == "GD",
