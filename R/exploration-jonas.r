pacman::p_load(tidyverse, skimr, patchwork, ggrastr, rmarkdown)

# Settings
dpi_raster <- 200
theme_set(theme_bw())
bse_blue <- "#00849B"
plot_heading_theme <- theme(
  plot.title = element_text(size = 22, face = "bold"),
  plot.subtitle = element_text(size = 16, margin = margin(b = 8))
)

update_geom_defaults("bar", list(fill = bse_blue))
update_geom_defaults("point", list(colour = bse_blue))
update_geom_defaults("boxplot", list(fill = bse_blue))

# Load the cleaned sample, using the column names from the CSV.
df <- readr::read_csv("data/barcelona_listings.csv", show_col_types = FALSE)
train <- df |> filter(is_train == 1L)

outcome <- "UNITPRICE"
exclude_cols <- c(
  "PRICE", "ASSETID", "NEWID", "LOCATIONID", "is_train",
  "SPATIAL_GROUP", "PRICE_GROUP", "N_DUPLICATES", "X", "Y",
  "CONSTRUCTIONYEAR", "BUILTTYPEID_1", "BUILTTYPEID_2", "BUILTTYPEID_3",
  "FLOORIMPUTED", "FLOOR_IMPUTED", "PERIOD"
)
categorical_codes <- c("AMENITYID", "FLATLOCATIONID", "CADASTRALQUALITYID")
neighborhood <- "LOCATIONNAME"
full_sample_label <- paste0("Full cleaned sample (n = ", nrow(df), ")")
train_sample_label <- paste0("Training sample only (n = ", nrow(train), ")")

# Split variables into numeric and categorical columns.
plot_data_cont <- df |>
  select(-any_of(c(exclude_cols, categorical_codes))) |>
  select(where(is.numeric)) |>
  select(-where(\(x) any(!is.na(x)) && all(x[!is.na(x)] %in% c(0, 1))))

plot_data_cat <- df |>
  select(-any_of(c(exclude_cols, names(plot_data_cont), outcome))) |>
  mutate(across(everything(), as.factor))

# Summary tables
summary_cont <- skimr::skim(plot_data_cont)
summary_cat <- skimr::skim(plot_data_cat)

print(summary_cont)
print(summary_cat)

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
    full_sample_label,
    "",
    "```{r, echo=FALSE, skimr_include_summary=FALSE}",
    "skimr::skim_without_charts(plot_data_cont)",
    "```",
    "",
    "\\newpage",
    "",
    "## Categorical variables",
    "",
    full_sample_label,
    "",
    "```{r, echo=FALSE, skimr_include_summary=FALSE}",
    "skimr::skim_without_charts(plot_data_cat)",
    "```"
  ),
  "output/summary_tables.Rmd"
)

rmarkdown::render("output/summary_tables.Rmd", envir = environment())

# Univariate plots
plots_uni <- list()

for (variable in names(plot_data_cont)) {
  plot_df <- tibble(value = plot_data_cont[[variable]])
  plots_uni[[variable]] <- ggplot(plot_df, aes(x = value)) +
    geom_histogram(bins = 30, na.rm = TRUE) +
    labs(x = variable, y = "Count")
}

predictors_cat <- setdiff(names(plot_data_cat), neighborhood)

for (variable in predictors_cat) {
  plot_df <- tibble(level = plot_data_cat[[variable]])
  plots_uni[[variable]] <- ggplot(plot_df, aes(y = level)) +
    geom_bar() +
    labs(x = "Count", y = variable)
}

# Bivariate plots of unit price using training rows only.
predictors_cont <- setdiff(names(plot_data_cont), outcome)
plots_bi <- list()

for (predictor in predictors_cont) {
  plot_df <- tibble(x = train[[predictor]], y = train[[outcome]])

  plots_bi[[predictor]] <- ggplot(plot_df, aes(x = x, y = y)) +
    ggrastr::rasterise(
      geom_point(alpha = 0.15, na.rm = TRUE),
      dpi = dpi_raster
    ) +
    labs(x = predictor, y = outcome)
}

for (predictor in predictors_cat) {
  plot_df <- tibble(x = factor(train[[predictor]]), y = train[[outcome]]) |>
    drop_na()
  plots_bi[[predictor]] <- ggplot(plot_df, aes(x = x, y = y)) +
    geom_boxplot() +
    labs(x = predictor, y = outcome)
}

# Put the highest-median neighborhood at the top.
neighborhood_data <- tibble(
  name = train[[neighborhood]],
  unit_price = train[[outcome]]
) |>
  drop_na()

plot_neighborhood <- ggplot(
  neighborhood_data,
  aes(x = unit_price, y = forcats::fct_reorder(name, unit_price, median))
) +
  geom_boxplot(orientation = "y") +
  scale_x_continuous(labels = scales::label_comma()) +
  labs(title = "Neighborhood", x = "Unit price (€/m²)", y = NULL) +
  theme(plot.title = element_text(size = 17, face = "bold"))

# Plot grids
grid_ncol <- 4
plots_uni_cont <- plots_uni[predictors_cont]
plots_uni_cat <- plots_uni[predictors_cat]
plots_bi_cont <- plots_bi[predictors_cont]
plots_bi_cat <- plots_bi[predictors_cat]

grid_uni_cont <- patchwork::wrap_plots(plots_uni_cont, ncol = grid_ncol) +
  patchwork::plot_annotation(
    title = "Continuous predictors: histograms",
    subtitle = full_sample_label,
    theme = plot_heading_theme
  )

grid_uni_cat <- patchwork::wrap_plots(plots_uni_cat, ncol = grid_ncol) +
  patchwork::plot_annotation(
    title = "Categorical predictors: bar plots",
    subtitle = full_sample_label,
    theme = plot_heading_theme
  )

grid_bi_cont <- patchwork::wrap_plots(plots_bi_cont, ncol = grid_ncol) +
  patchwork::plot_annotation(
    title = "Continuous predictors: scatterplots",
    subtitle = train_sample_label,
    theme = plot_heading_theme
  )

# Keep the smaller box plots at the top left and use the full height on the right.
cat_grid_height <- 2.6 * ceiling(length(plots_bi_cat) / grid_ncol)
cat_page_height <- max(
  cat_grid_height + 2,
  2 + 0.24 * n_distinct(neighborhood_data$name)
)
cat_panels <- patchwork::wrap_plots(plots_bi_cat, ncol = grid_ncol)
cat_left <- patchwork::wrap_plots(
  cat_panels, patchwork::plot_spacer(),
  ncol = 1,
  heights = c(cat_grid_height, cat_page_height - cat_grid_height)
)

grid_bi_cat <- patchwork::wrap_plots(
  cat_left, plot_neighborhood,
  nrow = 1,
  widths = c(14, 7)
) +
  patchwork::plot_annotation(
    title = "Categorical predictors: box plots",
    subtitle = train_sample_label,
    theme = plot_heading_theme
  )

# Display the unit price histogram separately if needed.
# print(plots_uni[[outcome]] +
#   labs(title = "Unit price", subtitle = full_sample_label) +
#   plot_heading_theme)

# Export the full grids at a readable size.
ggsave("output/continuous_histograms.pdf", grid_uni_cont, width = 14,
       height = 2.6 * ceiling(length(plots_uni_cont) / grid_ncol))
ggsave("output/categorical_bar_plots.pdf", grid_uni_cat, width = 14,
       height = 2.6 * ceiling(length(plots_uni_cat) / grid_ncol))
ggsave("output/continuous_scatterplots.pdf", grid_bi_cont, width = 14,
       height = 2.6 * ceiling(length(plots_bi_cont) / grid_ncol))
ggsave("output/categorical_box_plots.pdf", grid_bi_cat, width = 21,
       height = cat_page_height)

message("EDA exports written to ", normalizePath("output"))
