# Pacotes ----

library(tidyverse)

library(sf)

library(terra)

library(tidyterra)

# Dados ----

## Shapefile da Caatinga ----

### Importar -----

caa <- sf::st_read("biomas.gpkg") |>
  dplyr::filter(name_biome == "Caatinga")

### Visualizar ----

caa

caa |>
  ggplot() +
  geom_sf(color = "black", 
          linewidth = 0.1)

## Shapefile de distribuição das espécies ----

### Importar -----

distribuicoes <- sf::st_read("distribuicoes.gpkg")

### Visualizar ----

distribuicoes

# Recortar distribuições das espécies para a Caatinga ----

## Desativar esfericidade ----

sf::sf_use_s2(FALSE)

## Selecionar espécies ----

sps <- distribuicoes |>
  dplyr::filter(presence == 1) |>
  sf::st_crop(caa |>
    sf::st_geometry() |>
    sf::st_make_valid() |>
    sf::st_simplify(dTolerance = 0.01,
                    preserveTopology = TRUE)) |>
  sf::st_make_valid() |>
  sf::st_filter(caa |>
    sf::st_geometry() |>
    sf::st_make_valid() |>
    sf::st_simplify(dTolerance = 0.01,
                    preserveTopology = TRUE)) |> 
  dplyr::group_by(sci_name) |>
  dplyr::summarise()

sps

## Reativar esfericidade ----

sf::sf_use_s2(TRUE)

## Criar grade 1kmx1km da Caatinga ----

grade <- terra::rast(
  caa |>
    terra::vect() |>
    terra::ext(),
    resolution = (10 / 111.3194),
  crs = "EPSG:4326") |>
  terra::rasterize(caa |>
                     terra::vect(),
                   y = _,
                   field = 1) |> 
  terra::as.polygons(aggregate = FALSE,
                     na.rm = TRUE) |> 
  sf::st_as_sf() |> 
  sf::st_cast("POLYGON") |>
  dplyr::mutate(ID = dplyr::row_number())

grade

ggplot() +
  geom_sf(data = grade,
          aes(fill = ID,
              color = ID))

## Checar a riqueza que ocorrem em cada célula da grade ----

grade_riq <- grade |> 
  sf::st_join(sps |> 
    sf::st_transform(crs = sf::st_crs(grade))) |> 
  dplyr::group_by(ID) |>
  dplyr::summarise(riqueza = sci_name |> dplyr::n_distinct()) 

grade_riq

ggplot() +
  geom_sf(data = grade_riq,
          aes(fill = riqueza,
              color = riqueza)) +
  scale_fill_viridis_c() +
  scale_color_viridis_c()

## Transformar a riqueza em raster ----

riq_raster <- terra::rast(grade_riq |> 
                            terra::vect(),
                          resolution = (10 / 111.3194)) |> 
  terra::rasterize(grade_riq |>
                    terra::vect(),
                   y = _,
                   field = "riqueza")

riq_raster

ggplot() +
  tidyterra::geom_spatraster(data = riq_raster) +
  scale_fill_viridis_c(na.value = "transparent")

## Exportar raster ----

riq_raster |> terra::writeRaster("riqueza.tif", overwrite = TRUE)
