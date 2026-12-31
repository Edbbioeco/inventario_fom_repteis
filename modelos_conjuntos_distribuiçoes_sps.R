# Pacotes ----

library(tidyverse)

library(readxl)

library(sf)

library(geobr)

library(geodata)

library(terra)

library(tidyterra)

library(rgee)

library(CDSE)

library(blockCV)

library(spThin)

library(reshape2)

library(sdm)

library(usdm)

library(flextable)

# Coordenadas ----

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

# Shapefile das Florestas Ombrófilas Mistas ----

## Importar ----

fom <- sf::st_read("grade_fom.shp")

## Visualizar ----

fom

ggplot() + 
  geom_sf(data = fom, color = "black", linewidth = 1)

## Dissolver shapefile ----

fom_dis <- fom |> 
  dplyr::summarise(do.union = FALSE) |>
  dplyr::summarise(geometry = geometry |> sf::st_union())

fom_dis

ggplot() + 
  geom_sf(data = fom_dis, color = "black", linewidth = 1)

# Shapefile dos estados do Brasil ----

## Importar ----

estados <- geobr::read_state(year = 2025)

## Visualizar ----

estados

ggplot() + 
  geom_sf(data = estados, color = "black", linewidth = 1) + 
  geom_sf(data = fom_dis, color = "forestgreen", fill = "transparent", linewidth = 1)

# Variáveis Bioclimáticas ----

## Baixar ----

bioclim <- geodata::worldclim_country(country = "BRA",
                                      var = "bio",
                                      res = 0.5,
                                      path = getwd()) |> 
  terra::mask(fom_dis |> 
                terra::vect()) |> 
  terra::crop(fom_dis |> 
                terra::vect())

## Visualizar ----

bioclim

purrr::map(
  bioclim |> names(),
  \(var){
    
    ggplot() + 
      tidyterra::geom_spatraster(data = bioclim[[var]]) + 
      scale_fill_viridis_c(na.value = "transparent")
    
    },
  .progress = TRUE) |> 
  purrr::set_names( bioclim |> names())

# Altitude ----

## Baixar ----

alt <- geodata::elevation_30s(country = "BRA",
                              path = getwd()) |> 
  terra::mask(fom_dis |> 
                terra::vect()) |> 
  terra::crop(fom_dis |> 
                terra::vect())

## Visualizar ----

alt

ggplot() + 
  tidyterra::geom_spatraster(data = alt) + 
  scale_fill_viridis_c(na.value = "transparent")

# Uso e coibertura do solo ----

## Iniciar Google Earth Enginee ----

rgee::ee_Initialize(user = "edsonbbiologia@gmail.com")

## Extrair geometrias ----

geometria <- fom_dis |> 
  sf::st_as_sf() |> 
  rgee::sf_as_ee() |> 
  (\(x) x$geometry()$bounds())()

geometria

## Baixar dados de uso e cobertura do solo ----

url <- ee$ImageCollection("projects/mapbiomas-public/assets/brazil/lulc/v1")$
  filter(ee$Filter$eq("collection_id", 11))$
  filter(ee$Filter$eq("year", 2025))$
  first()$
  select("classification")$
  getDownloadURL(
    list(
      region = geometria,
      scale = 1000,
      crs = "EPSG:4326",
      format = "GEO_TIFF"
    )
  )

arquivo <- tempfile(fileext = ".tif")

download.file(url, arquivo, mode = "wb", quiet = TRUE)

uso_cobertura <- terra::rast(arquivo) |>
  terra::mask(fom_dis) |>
  terra::toMemory()

## Visualizar ----

uso_cobertura

ggplot() + 
  tidyterra::geom_spatraster(data = uso_cobertura) + 
    scale_fill_viridis_c(na.value = "transparent")

# NDVI ----

## Autenticar cliente ----

cliente <- CDSE::GetOAuthClient(id = Sys.getenv("CDSE_ID"),
                                secret = Sys.getenv("CDSE_SECRET"))

cliente

## Pesquisar catálogo ----

catalogo <- CDSE::SearchCatalog(aoi = fom_dis,
                                from = "2013-01-01",
                                to = "2026-12-01",
                                collection = "sentinel-2-l2a",
                                with_geometry = FALSE,
                                filter = "eo:cloud_cover < 1",
                                client = cliente)

catalogo

## Baixar Evalscript ----

evalscript_ndvi <- '
//VERSION=3
function setup() {
  return {
    input: [{
      bands: ["B04", "B08", "dataMask"]
    }],
    output: [
      { id: "default", bands: ["index"], sampleType: "FLOAT32" },
      { id: "dataMask", bands: 1 }
    ],
    mosaicking: "ORBIT"
  };
}

function evaluatePixel(samples) {
  for (let i = 0; i < samples.length; i++) {
    if (samples[i].dataMask === 1) {
      let ndx = (samples[i].B08 - samples[i].B04) / (samples[i].B08 + samples[i].B04);
      return {
        default: [ndx],
        dataMask: [1]
      };
    }
  }
  return {
    default: [NaN],
    dataMask: [0]
  };
}
'

evalscript_ndvi

## Selecionar data ----

data <- catalogo |> 
  dplyr::arrange(tileCloudCover, acquisitionDate |> dplyr::desc()) |> 
  dplyr::slice_head(n = 2) |> 
  dplyr::pull(acquisitionDate)

data

## Baixar raster ----

ndvi <-  CDSE::GetImage(bbox = fom_dis |> sf::st_bbox(),
                        time_range = data,
                        script = evalscript_ndvi,
                        collection = "sentinel-2-l2a",
                        format = "image/tiff",
                        mosaicking_order = "leastCC",
                        resolution = 1000,
                        mask = TRUE,
                        client = cliente)

## Visualizar raster ----

ndvi

ggplot() + 
  tidyterra::geom_spatraster(data = ndvi) + 
  geom_sf(data = fom_dis, color = "red", fill = "transparent") + 
  tidyterra::scale_fill_hypso_c(palette = "colombia_hypso",
                                na.value = "transparent",
                                direction = -1)

## Recortar NDVI ----

ndvi_crop <- ndvi |> 
  terra::mask(fom_dis) |>
  terra::crop(fom_dis)

ndvi_crop

ggplot() + 
  tidyterra::geom_spatraster(data = ndvi_crop) + 
  geom_sf(data = fom_dis, color = "red", fill = "transparent") + 
  tidyterra::scale_fill_hypso_c(palette = "colombia_hypso",
                                na.value = "transparent",
                                direction = -1)

# Unir os rasters ----

## Alterar extensões ----

raster_res <- purrr::map(
  list(bioclim,
       alt,
       uso_cobertura,
       ndvi_crop),
  \(raster){
    
    raster |> 
      terra::resample(bioclim,
                      method = "bilinear")
    
    },
  .progress = TRUE)

raster_res

## Unir ----

predi <- raster_res |> 
  terra::rast()

predi

predi |> terra::names()

## Alterar ome dos rasters ----

names(predi) <- c(paste0("bio0", 1:9),
                  paste0("bio1", 0:9),
                  "altitude",
                  "uso_cobertura",
                  "ndvi")

predi

predi |> terra::names()

## Visualizar ----

purrr::map(
  predi |> names(),
  \(camada){
    
    ggplot() + 
      tidyterra::geom_spatraster(data = predi[[camada]]) + 
      facet_wrap(~lyr) + 
      scale_fill_viridis_c(na.value = "transparent") + 
      theme(strip.text = element_text(color = "black", size = 35))
    
    },
  .progress = TRUE) |> 
  purrr::set_names(predi |> names())

# Selecionar os preditores por espécie ----

## Transformar os registros em shapefile ----

coords_sf <- coords |> 
  sf::st_as_sf(coords = 3:4,
               crs = predi |> sf::st_crs())

coords_sf 

## Checar qual distância mínima usar ----

# ranges <- purrr::map(
#   coords$Species |> unique(),
#   \(sps){
#     
#     tryCatch({
#       
#       blockCV::cv_spatial_autocor(r = predi |> 
#                                   terra::crop(coords_sf |> 
#                                                 dplyr::filter(Species == sps) |> 
#                                                 terra::ext()),
#                                 num_sample = 1000, plot = TRUE)
#       
#       },
#       error = \(e){
#         
#         NULL
#         
#         })
#     
#     },
#   .progress = TRUE) |> 
#   purrr::set_names(coords$Species |> unique())
# 
# ranges
# 
## Extrair distâncias ----
# 
# distancias_sps <- purrr::map(
#   ranges,
#   \(alcance){
#     
#     alcance$range
#     
#     },
#   .progress = TRUE) |> 
#   purrr::modify_if(is.null, 
#                    \(x){ 0 })
# 
# distancias_sps
# 
## Filtrar pontos ----
# 
# coords_filtrado <- purrr::imap_dfr(
#   distancias_sps,
#   \(distancia, sps){
#     
#     pontos <- coords_sf |> 
#       dplyr::filter(Species == sps) |> 
#       dplyr::filter(lengths(sf::st_is_within_distance(geometry, dist = distancia)) == 1) 
#     
#     },
#   .progress = TRUE)
# 
# coords_filtrado
# 
## Contagem de registros por espécie ----
# 
# coords_filtrado |> 
#   sf::st_drop_geometry() |> 
#   dplyr::summarise(Contagem = dplyr::n(),
#                    .by = Species) |> 
#   dplyr::arrange(Contagem) |> 
#   as.data.frame()

## Filtrar para a distância de 1km ----

coords_filtrado <- coords_sf |> 
  dplyr::group_by(Species) |> 
  dplyr::filter(
    sf::st_is_within_distance(geometry, dist = 1000) |> 
      purrr::map_int(min) == dplyr::row_number()
  ) |> 
  dplyr::ungroup()

coords_filtrado

## Excluir as espécies com n < 5 ----

sps_manter <- coords_filtrado |> 
  sf::st_drop_geometry() |> 
  dplyr::summarise(Contagem = dplyr::n(),
                   .by = Species) |> 
  dplyr::filter(Contagem >= 5) |> 
  dplyr::pull(Species)

sps_manter

coords_filtrado_sps <- coords_filtrado |> 
  dplyr::filter(Species %in% sps_manter)

coords_filtrado_sps

## Classificar protocolo ----

protocolo <- coords_filtrado |> 
  sf::st_drop_geometry() |> 
  dplyr::summarise(Contagem = dplyr::n(),
                   .by = Species) |> 
  dplyr::mutate(protocolo = dplyr::case_when(
    
    Contagem < 10 ~ "loo",
    .default = "padrão"
    
    ))

protocolo

## Multicolinearidade ----

### Criar gráficos ----

graficos_mnulticolinearidade <- purrr::map(
  coords_filtrado_sps$Species |> unique(),
  \(sps){
    
    valores <- predi |> 
      terra::extract(coords_filtrado_sps |> 
                       dplyr::filter(Species %in% sps)) |> 
      tidyr::drop_na()
    
    matriz <- valores |> 
      dplyr::select(-1) |> 
      cor(method = "spearman") |> 
      as.matrix()
    
    matriz[upper.tri(matriz)] <- NA
    
    matriz |> 
      reshape2::melt() |> 
      tidyr::drop_na() |> 
      dplyr::filter(Var1 != Var2) |> 
      ggplot(aes(Var1, Var2, fill = value)) + 
      geom_tile(color = "black", linewidth = 1) + 
      geom_text(data = . %>%
                  dplyr::filter(abs(value) >= 0.7),
                aes(Var1, Var2, label = value |> round(2))) + 
      coord_equal() + 
      scale_fill_gradientn(colours = c(viridis::viridis(n = 10) |> 
                                         rev(),
                                       viridis::viridis(n = 10)),
                           limits = c(-1, 1),
                           guide = guide_colourbar(title = "Spearman's Correlation Index",
                                                   title.hjust = 0.5,
                                                   title.position = "top",
                                                   barheight = 2.5,
                                                   barwidth = 35,
                                                   frame.colour = "black",
                                                   ticks.colour = "black")) + 
      labs(x = NULL,
           y = NULL,
           title = sps) + 
      theme_classic() + 
      theme(axis.text = element_text(color = "black", size = 20),
            axis.text.x = element_text(color = "black", size = 20, angle = 90, hjust = 1),
            plot.title = element_text(color = "black", size = 35, face = "italic"),
            legend.text = element_text(color = "black", size = 20),
            legend.title = element_text(color = "black", size = 20),
            legend.position = "bottom")
    
    },
  .progress = TRUE) |> 
  purrr::set_names(coords_filtrado_sps$Species |> unique())

graficos_mnulticolinearidade

### Exportar os gráficos ----
# 
# dir.create("./graficos_multi", recursive = TRUE)
# 
# purrr::imap(
#   graficos_mnulticolinearidade,
#   \(grafico, sps){
#     
#     ggsave(plot = grafico,
#            filename = paste0("./graficos_multi/", 
#                              sps,
#                              ".png"),
#            height = 12,
#            width = 16)
#     
#     },
#   .progress = TRUE)
# 
# Modelagem ----

## Lista de preditores ----

lista_preditores <- readxl::read_xlsx("listas_var_sps.xlsx")

lista_preditores

lista_preditores |> dplyr::glimpse()

## SDMData ----

### Criar ----

sdm_data <- purrr::map(
  lista_preditores$Species |> unique(),
  \(sps){
    
    sps_vect <- coords_filtrado_sps |> 
      dplyr::filter(Species == sps) |> 
      dplyr::mutate(Species = Species |> 
                      stringr::str_to_lower() |> 
                      stringr::str_replace(" ", "_")) |> 
      dplyr::select(sp = Species) |> 
      terra::vect()
    
    pred <- lista_preditores |> 
      dplyr::filter(Species == sps) |> 
      dplyr::pull(Var)
    
    sdm::sdmData(sp ~ .,
                 train = sps_vect,
                 predictors = predi[[pred]],
                 bg = list(method = "gRandom", n = 1000))
    
    },
  .progress = "Criando os SDMData") |> 
  purrr::set_names(lista_preditores$Species |> unique())

sdm_data

### Salvar ----

dir.create("./sdmdata")

purrr::imap(
  sdm_data,
  \(modelo, sps){
    
    modelo |> readr::write_rds(paste0("./sdmdata/sdm_", sps, ".rds"))
    
    },
  .progress = "Salvar os SDMData")

### Importar ----

sdm_data <- purrr::map(
  list.files(pattern = "^sdm_.*\\.rds$",
             path = "sdmdata",
             full.names = TRUE),
  \(modelo){
    
    modelo |> readr::read_rds()
    
    },
  .progress = "Importar .rds dos SDMData") |> 
  purrr::set_names(list.files(pattern = "^sdm_.*\\.rds$",
                              path = "sdmdata") |> 
                     stringr::str_remove_all("sdm_|.rds"))

sdm_data

## Modelos SDM ----

### Criar modelos ----

modelos_sdm <- purrr::imap(
  sdm_data,
  \(modelo, sps){
    
    prot <- protocolo |> 
      dplyr::filter(Species == sps) |> 
      dplyr::pull(protocolo)
    
    if(prot == "padrão"){
      
      formula <- paste0(sps |> 
                          stringr::str_to_lower() |> 
                          stringr::str_replace(" ", "_"), 
                        " ~ .") |> 
        as.formula()
      
      sdm::sdm(formula,
               data = modelo,
               methods = c("bioclim",
                           "glm",
                           "maxent"),
               replication = "sub",
               test.percent = 25,
               n = 5)
      
    } else {
      
      formula <- paste0(sps |> 
                          stringr::str_to_lower() |> 
                          stringr::str_replace(" ", "_"), 
                        " ~ .") |> 
        as.formula()
        
      sdm::sdm(formula,
               data = modelo,
               methods = "maxent")
      
      }
    
    },
  .progress = "Criando os modelos") |> 
  purrr::set_names(sdm_data |> names())

modelos_sdm

### Salvar modelos ----

dir.create("./modelos_sdm")

purrr::imap(
  modelos_sdm,
  \(modelo, sps){
    
    modelo |> sdm::write.sdm(filename = paste0("./modelos_sdm/modelo_sdm_",
                                               sps,
                                               ".sdm"),
                             overwrite = TRUE)
    
    },
  .progress = "Salvando modelos")

### Importar modelos ----

modelos_sdm <- purrr::map(
  list.files(path = "./modelos_sdm",
             pattern = "^modelo_sdm_.*\\.sdm$",
             full.names = TRUE),
  \(modelo){
    
    modelo |> sdm::read.sdm()
    
    },
  .progress = "Imporando modelos") |> 
  purrr::set_names(list.files(path = "./modelos_sdm",
                              pattern = "^modelo_sdm_.*\\.sdm$") |> 
                     stringr::str_remove("modelos_sdm_|.sdm"))

modelos_sdm
