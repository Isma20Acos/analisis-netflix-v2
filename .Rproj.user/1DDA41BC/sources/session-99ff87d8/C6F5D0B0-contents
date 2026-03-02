
#Librerias utilizadas
install.packages("tidyverse")
install.packages("lubridate")
library(tidyverse)
library(lubridate)

#Cargar datos
netflix_df <- read.csv("C:/Users/thiag/OneDrive/Escritorio/netflix-analysis-r/data/netflix_titles.csv")
getwd()
file.exists("data/netflix_titles.csv")

View(netflix_df) 

#Primera exploracion
summary(netflix_df)
head(netflix_df)

#Limpieza de los datos proveniente de netflix_df
netflix_limpio <- netflix_df %>%
                    mutate(date_added = mdy(date_added),
                      year_added = year(date_added)) %>%
                  filter(!is.na(year_added))
view(netflix_limpio)

#Contenido por anio
contenido_por_anio <- netflix_limpio %>%
                        count(year_added)
view(contenido_por_anio)

#Grafico

Graf <- ggplot(contenido_por_anio, aes(x = year_added, y = n)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  labs(title = "Evolucion del Contenido en Netflix",
       subtitle = "Cantidad de Titulos agregados por anio",
       x = "Anio",
       y = "Cantidad de Titulos")
Graf


#Separamos por tipo (Peliculas vs Series)

contenido_tipo_anio <- netflix_limpio %>%
  count(year_added, type)
view(contenido_tipo_anio)


Graf_Tipo <- ggplot(contenido_tipo_anio, aes(x = year_added, y = n, color = type)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  labs(title = "Evolucion del Contenido en Netflix por tipo",
       x = "Anio",
       y = "Cantidad de Titulos")
Graf_Tipo

#Separamos por paises y contamos.
top_paises <- netflix_limpio %>%
  separate_rows(country, sep = ", ") %>%
  count(country, sort = T) %>%
  slice_head(n = 10)
view(top_paises)

Graf_pais <- ggplot(top_paises, 
                    aes(x = reorder(country, n), y = n, fill = country )) +
                      geom_col() +
                      coord_flip() +
                      theme_minimal() +
                      labs(title = "Top 10 paises con mas contenido en Netflix",
                           x = "Pais",
                           y = "Cantidad de Titulos",
                           fill = "Tipo")
Graf_pais
#Estados Unidos domina ampliamente la producción de contenido en Netflix, 
#seguido por India y Reino Unido. Esto refleja la concentración histórica de 
#la industria audiovisual y la estrategia de expansión global de la plataforma.

ggsave("output/top_paises.png", plot = Graf_pais,
       width = 10, height = 6)



#Duracion promedio por anio

movies_duration <- netflix_limpio %>% 
                  filter(type == "Movie") %>%
                    mutate(duration_min = parse_number(duration))#Extrae numero
view(movies_duration)

#Promedio 
avg_duration <- movies_duration %>%
  summarise(promedio_minutos = mean(duration_min, na.rm = TRUE))

#Visualizacion
p_duration <- ggplot(movies_duration, aes( x = duration_min, fill = rating)) +
  geom_histogram(binwidth = 10, alpha = 0.6, position = "identity") +
  theme_minimal() +
  labs(title ="Distribución de Duración de Películas en Netflix",
       x = "Duración (minutos)",
       y = "Cantidad")
p_duration

ggsave("output/duracion_peliculas.png",
       plot = p_duration,
       width = 10, height = 6)
1
