#devtools::install_github("paezha/idealista18")
#pak::pak("paezha/idealista18")

pacman::p_load(tidyverse, idealista18, sf)

df <- idealista18::Barcelona_Sale |> 
  sf::st_drop_geometry() |>
  tibble::as_tibble() |> 
  dplyr::rename_with(tolower)

# Descriptives: Continuous variables
plot_data_cont <- df |> 
  select(where(is.numeric)) |> 
  # remove dummies here:
  select(-where(\(x) all(x[!is.na(x)] %in% c(0, 1)))) |> 
  # remove categoricals coded as numeric:
  select(-amenityid)
  

  plot_data_cont

