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

coords_filtrado <- coords_sf |> 
  dplyr::group_by(Species) |> 
  dplyr::filter(
    sf::st_is_within_distance(geometry, dist = 1000) |> 
      purrr::map_int(min) == dplyr::row_number()
  ) |> 
  dplyr::ungroup()

coords_filtrado

## Listar espécies com menos de 5 indivíduos ----

species_poucos_pontos <- coords_filtrado |> 
  sf::st_drop_geometry() |> 
  dplyr::summarise(quantidade = dplyr::n(),
                   .by = Species) |> 
  dplyr::filter(quantidade < 5) |> 
  dplyr::pull(Species)

species_poucos_pontos

## Desligar esfericidade ----

sf::sf_use_s2(FALSE)

## Filtrar espécies da FOM ----

dist_fom <- distribuicoes |>
  dplyr::filter(presence == 1) |>
  sf::st_crop(fom) |>
  sf::st_make_valid() |>
  sf::st_filter(fom) |> 
  dplyr::group_by(sci_name) |>
  dplyr::summarise()

dist_fom

## Corrigir sinonímias ----

species_poucos_pontos_sin <- species_poucos_pontos |> 
  stringr::str_replace_all(c("Leptophis marginatus" = "Leptophis ahaetulla",
                             "Cercosaura olivacea" = "Cercosaura ocellata",
                             "Boa atlantica" = "Boa constrictor",
                             "Micrurus carvalhoi" = "Micrurus lemniscatus"))

species_poucos_pontos_sin |> sort()

## Filtrar os shapefiles das espécies com poucos pontos ----

dist_sps_fom <- dist_fom |> 
  dplyr::filter(sci_name %in% species_poucos_pontos_sin) |> 
  dplyr::mutate(sci_name = sci_name |> 
                  stringr::str_replace_all(c("Leptophis ahaetulla" = "Leptophis marginatus",
                                             "Cercosaura ocellata" = "Cercosaura olivacea",
                                             "Boa constrictor" = "Boa atlantica",
                                             "Micrurus lemniscatus" = "Micrurus carvalhoi")))

dist_sps_fom

purrr::map(
  dist_sps_fom$sci_name |> unique(),
  \(sps){
    
    ggplot() + 
      geom_sf(data = dist_sps_fom |> 
                dplyr::filter(sci_name == sps) |> 
                sf::st_intersection(fom),
              color = "red", fill = "red") +
      geom_sf(data = fom, color = "black", fill = "transparent") + 
      labs(title = sps)
    
    },
  .progress = "Criando gráficos das espécies") |> 
  purrr::set_names(dist_sps_fom$sci_name |> unique())

## Exportar shapefile ----

dist_sps_fom |> 
  sf::st_write("dist_sps_poucos_pontos.gpkg",
               delete_dsn = TRUE)

## Espécies sem polígonos ----

### Exrair espécies ----

sps_sem_poligono <- species_poucos_pontos |> 
  stringr::str_subset(dist_sps_fom$sci_name |>
                        stringr::str_c(collapse = "|"),
                      negate = TRUE)

sps_sem_poligono

### Exportar como RDS ----

sps_sem_poligono |> readr::write_rds("sps_sem_poligono.rds")
