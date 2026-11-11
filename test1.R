# install.packages("devtools")
# 
# devtools::install_github("paezha/idealista18")
# pak::pak("paezha/idealista18")

# install.packages("glmnet")
# install.packages("xtable")
# install.packages("pROC")
# install.packages("repr")
# install.packages("FNN")
# install.packages("randomForest")
# install.packages("gbm")
# install.packages("xgboost")



library(tidyverse)
library(sf)
library(idealista18)
library(leaflet)
library(jsonlite)

set.seed(123)

barca_sales <- Barcelona_Sale
barca_pois <- Barcelona_POIS
barca_barrios <- Barcelona_Polygons |>
  st_transform(crs = "OGC:CRS84")

barca_metro <- barca_pois$Metro |>
  st_as_sf(coords = c("Lon", "Lat"), crs = 4326)

barca_1000 <-
  barca_sales |>
  slice_sample(n = 2000)

folder_path <- "./BCN_GrafVial_SHP"

file_names <- list.files(folder_path)

shp_files <- file_names[grepl("\\.shp$", file_names)]

master_data <- list()

for (i in seq_along(shp_files)) {
  file <- shp_files[i]
  file_path <- file.path(folder_path, file)
  master_data[[file]] <- read_sf(file_path)
  master_data[[file]] <- master_data[[file]] |> st_transform(crs = "OGC:CRS84")
}

# admin_buildings <- read.csv(
#   "opendatabcn_administracio_administracio-municipal.csv",
#   sep = ",",
#   fileEncoding = "UTF-16LE"
# )

# loudness <- read.csv(
#   "2017_tramer_mapa_estrategic_soroll_bcn.csv",
#   sep = ",",
#   fileEncoding = "UTF-16LE"
# )

# loudness <-
#   read_sf("BCN_UsosSòl_ETRS89_SHP/BCN_UsosSòl_ETRS89_SHP.shp") |>
#   st_transform(crs = 4326)

transports <- read_csv("TRANSPORTS.csv") |>
  st_as_sf(coords = c("LONGITUD", "LATITUD"), crs = 4326)

schools <- read.csv(
  "opendatabcn_llista-equipaments_educacio-csv.csv",
  sep = ",",
  fileEncoding = "UTF-16LE"
)

schools |>
  colnames() |>
  paste0('"', ... = _, '"') |>
  cat(sep = ",\n")

schools_of_interest <- schools |>
  tibble() |>
  select(
    "register_id",
    "name",
    "institution_id",
    "institution_name",
    "created",
    "modified",
    "addresses_road_name",
    "addresses_start_street_number",
    "addresses_end_street_number",
    "addresses_neighborhood_id",
    "addresses_neighborhood_name",
    "addresses_district_id",
    "addresses_district_name",
    "addresses_zip_code",
    "addresses_town",
    "addresses_main_address",
    "secondary_filters_name",
    "geo_epgs_4326_lat",
    "geo_epgs_4326_lon"
  ) |>
  filter(
    secondary_filters_name %in% c(
      "Educació primària",
      "Educació secundària",
      "Ensenyament infantil (0-3 anys)",
      "Ensenyament infantil (3-6 anys)",
      "Escoles Bressol municipals",
      "Universitats"
    ),
    geo_epgs_4326_lat > 35 # To get rid of one outlier
  ) |>
  mutate(dum = 1) |>
  pivot_wider(
    names_from = secondary_filters_name,
    values_from = dum,
    values_fill = 0
  ) |>
  st_as_sf(
    coords = c("geo_epgs_4326_lon", "geo_epgs_4326_lat"),
    crs = 4326
  )

schools$secondary_filters_name |> unique() |> sort() |> cat(sep = '",\n"')

# Maps ----------

leaflet() |> # Educational institutions
  addProviderTiles(providers$OpenStreetMap) |>
  addCircleMarkers(
    data = schools_of_interest,
    stroke = FALSE,
    fillOpacity = 0.8,
    radius = 5,
    label = schools_of_interest$name
  )

pal2 <- colorFactor(
  palette = "Dark2",
  domain = unique(transports$CODI_CAPA)
)

leaflet() |> # Public transportation stations
  addProviderTiles(providers$OpenStreetMap) |>
  addCircleMarkers(
    data = transports,
    color = ~pal2(transports$CODI_CAPA),
    stroke = FALSE,
    fillOpacity = 0.8,
    label = sprintf(
      "<strong>%s</strong><br/>%s<br/>%s",
      transports$CODI_CAPA,
      transports$NOM_CAPA,
      transports$EQUIPAMENT
    ) |> lapply(htmltools::HTML)
  )

leaflet() |> # Street lines
  addProviderTiles(providers$OpenStreetMap) |>
  addPolylines(
    data = master_data$BCN_GrafVial_Trams_ETRS89_SHP.shp,
    weight = 3
  )

pal <- colorNumeric(
  palette = colorRamp(c("yellow", "red4"), interpolate = "spline"),
  domain = c(
    log(min(barca_1000$PRICE)),
    log(max(barca_1000$PRICE))
  )
)

leaflet() |> # Random sample of 2000 apartments
  addProviderTiles(providers$OpenStreetMap) |>
  addCircleMarkers(
    data = barca_1000,
    color = ~pal(log(barca_1000$PRICE)),
    stroke = FALSE,
    fillOpacity = 0.8
  )

leaflet() |> #
  addProviderTiles(providers$OpenStreetMap) |>
  addPolygons(
    data = loudness
  )

leaflet() |>
  addProviderTiles(providers$OpenStreetMap) |>
  addPolygons(data = barca_barrios)

leaflet() |> # Public transportation stations
  addProviderTiles(providers$OpenStreetMap) |>
  addCircleMarkers(
    data = transports,
    color = ~pal2(transports$CODI_CAPA),
    stroke = FALSE,
    fillOpacity = 0.8,
    label = sprintf(
      "<strong>%s</strong><br/>%s<br/>%s",
      transports$CODI_CAPA,
      transports$NOM_CAPA,
      transports$EQUIPAMENT
    ) |> lapply(htmltools::HTML)
  ) |>
  addCircleMarkers(
    data = barca_metro,
    stroke = FALSE,
    fillOpacity = 0.3
  )

