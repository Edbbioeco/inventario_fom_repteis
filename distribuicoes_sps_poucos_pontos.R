# Pacotes ----

library(tidyverse)

library(readxl)

library(sf)

library(terra)

library(tidyterra)

# Dados de ocorrência ----

## Importar ----

coords <- purrr::map_dfr(
  c("gbif", 
    "specieslink", 
    "sibbr", 
    "levantamento",
    "inaturalist",
    "herpetohelp"),
  \(registro){
    
    readxl::read_xlsx(paste0(registro, "_coords.xlsx"))
    
  },
  .progress = TRUE)

## Visualizar ----

coords

coords |> dplyr::glimpse()

# Shapefile das Floresttas Ombrófilas Mistas ----

## Importar ----

fom <- sf::st_read("grade_fom.shp")

## visualizar ----

fom

ggplot() + 
  geom_sf(data = fom, color = "black")

# Shapefile de dsitribuições dos répteis neotropicais ----

## Importar ----

distribuicoes <- sf::st_read("distribuicoes.gpkg")

## Visualizar ----

distribuicoes

# Recortar as distribuições ----

## Transformar pontos em shapefile ----

coords_sf <- coords |> 
  sf::st_as_sf(coords = c(3:4),
               crs = fom |> sf::st_crs())

coords_sf

ggplot() + 
  geom_sf(data = coords_sf, color = "black")

## Filtrar pontos ----

coords_filtrado <- purrr::map_dfr(
  coords_sf$Species |> unique(),
  \(sps){
    
    pontos <- coords_sf |> 
      dplyr::filter(Species == sps) |> 
      dplyr::filter(
        sf::st_is_within_distance(geometry, dist = 1000) |> 
          purrr::map_int(min) == dplyr::row_number()
      ) |> 
      dplyr::ungroup()
    
  },
  .progress = TRUE)

coords_filtrado
