# devtools::install_github("paezha/idealista18")
# pak::pak("paezha/idealista18")

pacman::p_load(tidyverse, idealista18, sf, skimr, patchwork, ggrastr)

# settings:
dpi_raster = 200

# Setting plotting themes and colors:
theme_set(theme_bw()) # boxy
bse_blue <- "#00849B"
update_geom_defaults("bar", list(fill = bse_blue)) # Bars and histograms
update_geom_defaults("point", list(colour = bse_blue))
update_geom_defaults("boxplot", list(fill = bse_blue))

# Loading data:
df <- idealista18::Barcelona_Sale |>
  sf::st_drop_geometry() |>
  tibble::as_tibble() |>
  dplyr::rename_with(tolower)

# specifiying variables:
outcome <- "unitprice"
exclude_cols <- "price"
id_cols <- "assetid"
categorical_codes <- c("period", "amenityid", "flatlocationid", "cadastralqualityid")

# Split variables into numeric and categorical columns.
plot_data_cont <- df |>
  select(-any_of(c(id_cols, exclude_cols, categorical_codes))) |>
  select(where(is.numeric)) |>
  select(-where(\(x) any(!is.na(x)) && all(x[!is.na(x)] %in% c(0, 1))))

plot_data_cat <- df |>
  select(-any_of(c(id_cols, exclude_cols, names(plot_data_cont)))) |>
  mutate(across(everything(), as.factor))

# Summary tables
summary_cont <- skimr::skim(plot_data_cont)
summary_cat <- skimr::skim(plot_data_cat)

print(summary_cont)
print(summary_cat)

pacman::p_load(rmarkdown)

dir.create("output", showWarnings = FALSE, recursive = TRUE)

writeLines(
  c(
    "---",
    'title: "Summary statistics"',
    "output: pdf_document",
    "geometry: [landscape, margin=0.2in]",
    "fontsize: 10pt",
    "---",
    "",
    "## Continuous variables",
    "",
    "```{r, echo=FALSE, skimr_include_summary=FALSE}",
    "skimr::skim_without_charts(plot_data_cont)",
    "```",
    "",
    "\\newpage",
    "",
    "## Categorical variables",
    "",
    "```{r, echo=FALSE, skimr_include_summary=FALSE}",
    "skimr::skim_without_charts(plot_data_cat)",
    "```"
  ),
  "output/summary_tables.Rmd"
)

rmarkdown::render(
  "output/summary_tables.Rmd",
  envir = environment()
)

# Univariate plots
plots_uni <- list()

for (variable in names(plot_data_cont)) {
  plot_df <- tibble(value = plot_data_cont[[variable]])
  plots_uni[[variable]] <- ggplot(plot_df, aes(x = value)) +
    geom_histogram(bins = 30, na.rm = TRUE) +
    labs(x = variable, y = "Count")
}

for (variable in names(plot_data_cat)) {
  plot_df <- tibble(level = plot_data_cat[[variable]])
  plots_uni[[variable]] <- ggplot(plot_df, aes(y = level)) +
    geom_bar() +
    labs(x = "Count", y = variable)
}

# Bivariate plots of asking price against each predictor.
# Unit price is computed using asking price, so exclude it from the predictors.
predictors_cont <- setdiff(names(plot_data_cont), c(outcome, "unitprice"))
plots_bi <- list()

for (predictor in predictors_cont) {
  plot_df <- tibble(x = plot_data_cont[[predictor]], y = df[[outcome]])

  plots_bi[[predictor]] <- ggplot(plot_df, aes(x = x, y = y)) +
    ggrastr::rasterise(
      geom_point(alpha = 0.15, na.rm = TRUE),
      dpi = dpi_raster
    ) +
    labs(x = predictor, y = outcome)
}

for (predictor in names(plot_data_cat)) {
  plot_df <- tibble(x = plot_data_cat[[predictor]], y = df[[outcome]]) |>
    drop_na()
  plots_bi[[predictor]] <- ggplot(plot_df, aes(x = x, y = y)) +
    geom_boxplot() +
    labs(x = predictor, y = outcome)
}

# Plot grids
grid_ncol <- 4
plots_uni_cont <- plots_uni[predictors_cont]
plots_uni_cat <- plots_uni[names(plot_data_cat)]
plots_bi_cont <- plots_bi[predictors_cont]
plots_bi_cat <- plots_bi[names(plot_data_cat)]

grid_uni_cont <- patchwork::wrap_plots(plots_uni_cont, ncol = grid_ncol) +
  patchwork::plot_annotation(title = "Continuous predictors: histograms")

grid_uni_cat <- patchwork::wrap_plots(plots_uni_cat, ncol = grid_ncol) +
  patchwork::plot_annotation(title = "Categorical predictors: bar plots")

grid_bi_cont <- patchwork::wrap_plots(plots_bi_cont, ncol = grid_ncol) +
  patchwork::plot_annotation(title = "Continuous predictors: scatterplots")

grid_bi_cat <- patchwork::wrap_plots(plots_bi_cat, ncol = grid_ncol) +
  patchwork::plot_annotation(title = "Categorical predictors: box plots")

#print(grid_uni_cont)
#print(grid_uni_cat)
#print(grid_bi_cont)
#print(grid_bi_cat)

# Display the asking price and unit price histograms separately.
# print(plots_uni[[outcome]])
# print(plots_uni[["unitprice"]])

# Export the full grids at a readable size
ggsave("output/continuous_histograms.pdf", grid_uni_cont, width = 14,
       height = 2.6 * ceiling(length(plots_uni_cont) / grid_ncol))
ggsave("output/categorical_bar_plots.pdf", grid_uni_cat, width = 14,
       height = 2.6 * ceiling(length(plots_uni_cat) / grid_ncol))
ggsave("output/continuous_scatterplots.pdf", grid_bi_cont, width = 14,
       height = 2.6 * ceiling(length(plots_bi_cont) / grid_ncol))
ggsave("output/categorical_box_plots.pdf", grid_bi_cat, width = 14,
       height = 2.6 * ceiling(length(plots_bi_cat) / grid_ncol))


