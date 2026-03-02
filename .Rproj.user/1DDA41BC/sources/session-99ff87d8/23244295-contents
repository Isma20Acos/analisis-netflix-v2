library(tidyverse)
library(lubridate)


# Preparacion de datos internacionales
growth_country <- netflix_limpio %>%
  separate_rows(country, sep = ", ") %>%
  filter(country != "United States") %>%
  count(year_added, country)
view(growth_country)                         

# Identificar los paises con mayor volumen total

top_internacional <- growth_country %>%
  group_by(country) %>%
  summarise(total = sum(n)) %>%
  arrange(desc(total)) %>%
  slice_head(n = 10)
view(top_internacional)

# Analizar los top 10 paises

growth_top10 <- growth_country %>%
  filter(country %in% top_internacional$country)

p_top10 <- ggplot(growth_top10,
                  aes(x = year_added, y = n, color= country)) +
  geom_line(size = 1.2) +
  theme_minimal() +
  labs(title = "Principales paises que impulsan el crecimiento internacional",
       x = "Anio",
       y = "Cantidad de titulos",
       color = "País")

p_top10

ggsave("output/top10_crecimiento_internacional.png",
       plot = p_type_year,
       width = 10,
       height = 6)

# Calculamos la tasa de crecimiento promedio por paises

growth_rate <- growth_top10 %>%
  group_by(country) %>%
  summarise(crecimiento_total = max(n) - min(n))
growth_rate  
