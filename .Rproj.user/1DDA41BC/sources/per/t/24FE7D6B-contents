library(tidyverse)
library(lubridate)

#Crecimiento recienta esta impulsado por sieres o peliculas?
contenido_por_anio <- netflix_limpio %>%
  count(year_added ,type)

#Grafico
p_type_year <- ggplot(contenido_por_anio, aes( x = year_added, y = n, color = type)) +
  geom_line(size = 1.2) +
  theme_minimal() +
  labs(title = "Evoluciion del Contenido por Tipo",
       x = "Anio",
       y = "Cantidad",
       color = "Tipo")
p_type_year

ggsave("output/evolucion_por_anio.png",
       plot = p_type_year,
       width = 10,
       height = 6)
