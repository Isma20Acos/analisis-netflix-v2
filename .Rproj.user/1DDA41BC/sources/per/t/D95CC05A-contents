library(tidyverse)
library(lubridate)


#Preprar datos
#La columna country puede tener varios paises por titulo. Se normaliza.

growth_origin <- netflix_limpio %>%
  separate_rows(country, sep = ", ") %>%
  mutate(origin = ifelse(country == "United States",
                         "USA",
                         "Internacional")) %>%
  count(year_added, origin)
view(growth_origin)

p_growth_origin <- ggplot(growth_origin, 
                          aes(x = year_added, y = n, color = origin)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  theme_minimal() +
  labs(title = "Crecimiento del Catalogo: USAS vs Internacional",
       subtitle = "Cantidad de titulos agregados por anio",
       x = "Anio",
       y = "Cantidad",
       color = "Origen")

p_growth_origin

ggsave("output/usa_vs_internacional.png",
       plot = p_type_year,
       width = 10,
       height = 6)
