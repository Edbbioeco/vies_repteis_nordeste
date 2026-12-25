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
