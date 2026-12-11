# Exploratory analysis of asking prices per square metre in Barcelona.
# Run from the project root.
source("R/config.r")
pacman::p_load(patchwork, ggrastr)

dpi_raster <- 200
output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

plot_heading_theme <- theme(
  plot.title = ggtext::element_markdown(size = 22, face = "bold"),
  plot.subtitle = ggtext::element_markdown(size = 16, margin = ggplot2::margin(b = 8))
)

# The config supplies the target, predictor groups, theme and colours.
df <- import("data/barcelona_listings.csv")
neighborhood <- "NEIGHBORHOOD"
if (!neighborhood %in% names(df) && "LOCATIONNAME" %in% names(df)) {
  df[[neighborhood]] <- df$LOCATIONNAME
}
required <- unique(c(target, cont_predictors, cat_predictors, "is_train"))
missing_columns <- setdiff(required, names(df))
if (length(missing_columns)) {
  stop("Missing EDA columns in the cleaned CSV: ",
       paste(missing_columns, collapse = ", "))
}

condition_levels <- c("to_restore", "good", "new")
floor_levels <- c("missing", "basement", "ground", "above_ground", "top")

order_levels <- function(x, level_order) {
  values <- trimws(tolower(as.character(x)))
  values <- gsub("[ -]+", "_", values)
  observed <- sort(unique(values[!is.na(values)]))
  factor(values, levels = union(level_order, observed))
}

df <- df |>
  mutate(
    across(all_of(cat_predictors), factor),
    CONDITION = order_levels(CONDITION, condition_levels),
    FLOOR_TYPE = order_levels(coalesce(as.character(FLOOR_TYPE), "missing"),
                              floor_levels)
  )

train <- df |> filter(is_train == 1L)
outcome <- target[[1]]
predictors_cont <- cont_predictors
predictors_cat <- setdiff(cat_predictors, neighborhood)
cont_variables <- unique(c(outcome, predictors_cont))
full_sample_label <- paste0("Full cleaned sample (n = ", nrow(df), ")")
train_sample_label <- paste0("Training sample only (n = ", nrow(train), ")")
unit_price_label <- "Asking price (€/m²)"
axis_number <- scales::label_number(big.mark = ",")

# One table on one portrait A4 page. The modal share uses nonmissing observations.
one_decimal <- function(x) {
  ifelse(is.finite(x), formatC(x, digits = 1, format = "f", big.mark = ","), "–")
}

continuous_rows <- do.call(rbind, lapply(cont_variables, function(variable) {
  values <- df[[variable]]
  observed <- values[is.finite(values)]
  c(
    variable, length(observed), sum(is.na(values)),
    one_decimal(c(
      mean(observed), sd(observed), median(observed),
      if (length(observed)) min(observed) else NA_real_,
      if (length(observed)) max(observed) else NA_real_
    ))
  )
}))

categorical_rows <- do.call(rbind, lapply(cat_predictors, function(variable) {
  values <- df[[variable]]
  counts <- sort(table(values), decreasing = TRUE)
  counts <- counts[counts > 0]
  modal_level <- if (length(counts)) names(counts)[1] else "–"
  modal_share <- if (length(counts)) 100 * counts[1] / sum(counts) else NA_real_
  c(variable, sum(counts), sum(is.na(values)), length(counts), modal_level,
    "", "", one_decimal(modal_share))
}))

draw_summary_table <- function(path) {
  grDevices::cairo_pdf(path, width = 210 / 25.4, height = 297 / 25.4)
  on.exit(grDevices::dev.off())

  grid::grid.newpage()
  grid::grid.text("Summary statistics", x = 0.06, y = 0.952, just = "left",
                  gp = grid::gpar(fontfamily = "serif", fontsize = 19,
                                  fontface = "bold"))
  grid::grid.text(full_sample_label, x = 0.06, y = 0.922, just = "left",
                  gp = grid::gpar(fontfamily = "serif", fontsize = 10))

  table_rows <- rbind(
    c("Panel A. Continuous variables", rep("", 7)),
    c("Variable", "N", "Missing", "Mean", "SD", "Median", "Min", "Max"),
    continuous_rows,
    c("Panel B. Categorical variables", rep("", 7)),
    c("Variable", "N", "Missing", "Levels", "Most frequent level", "", "", "Share (%)"),
    categorical_rows
  )
  panel_rows <- c(1, nrow(continuous_rows) + 3L)
  header_rows <- panel_rows + 1L
  row_height <- min(0.022, 0.831 / nrow(table_rows))
  body_size <- min(9, row_height * 297 / 25.4 * 72 * 0.72)
  column_x <- c(0.072, 0.390, 0.480, 0.570, 0.660, 0.750, 0.839, 0.929)
  table_top <- 0.892
  for (boundary in c(0, header_rows, panel_rows[2] - 1L, nrow(table_rows))) {
    rule_y <- table_top - boundary * row_height
    grid::grid.lines(
      x = c(0.06, 0.94), y = rep(rule_y, 2),
      gp = grid::gpar(lwd = if (boundary %in% c(0, nrow(table_rows))) 1.1 else 0.5)
    )
  }

  for (row in seq_len(nrow(table_rows))) {
    y <- table_top - (row - 0.5) * row_height
    is_panel <- row %in% panel_rows
    is_header <- row %in% header_rows
    is_categorical <- row >= panel_rows[2]

    values <- table_rows[row, ]
    x <- column_x
    justify <- c("left", rep("right", 7))
    if (is_categorical) {
      x[5] <- 0.595
      justify[5] <- "left"
      values[5] <- stringr::str_trunc(values[5], width = 36)
    }

    for (column in which(nzchar(values))) {
      grid::grid.text(
        values[column], x = x[column], y = y, just = justify[column],
        gp = grid::gpar(
          fontfamily = "serif", fontsize = body_size,
          fontface = if (is_panel) "bold.italic" else if (is_header) "bold" else "plain"
        )
      )
    }
  }

  grid::grid.text(
    "Categorical shares are calculated among nonmissing observations.",
    x = 0.06, y = table_top - nrow(table_rows) * row_height - 0.018, just = "left",
    gp = grid::gpar(fontfamily = "serif", fontsize = 8)
  )
}

draw_summary_table(file.path(output_dir, "summary_tables.pdf"))

# Univariate plots use all cleaned observations.
plots_uni <- list()
for (variable in cont_variables) {
  plots_uni[[variable]] <- ggplot(df, aes(x = .data[[variable]])) +
    geom_histogram(bins = 30, fill = bse_blue, na.rm = TRUE) +
    labs(x = variable, y = "Count")
}

for (variable in predictors_cat) {
  plots_uni[[variable]] <- ggplot(df, aes(y = .data[[variable]])) +
    geom_bar(fill = bse_blue) +
    labs(x = "Count", y = variable)
}

# Scatterplots and their fitted LOESS curves use training observations.
# Jitter only the points, horizontally, so the LOESS uses the original counts.
plots_bi <- list()
for (predictor in predictors_cont) {
  plot_df <- tibble(x = train[[predictor]], y = train[[outcome]]) |>
    filter(is.finite(x), is.finite(y))
  position <- if (predictor %in% c("ROOMNUMBER", "BATHNUMBER")) {
    position_jitter(width = 0.09, height = 0, seed = 123)
  } else {
    "identity"
  }

  plots_bi[[predictor]] <- ggplot(plot_df, aes(x = x, y = y)) +
    ggrastr::rasterise(
      geom_point(alpha = 0.15, colour = bse_blue, position = position),
      dpi = dpi_raster
    ) +
    scale_y_continuous(labels = axis_number) +
    labs(x = predictor, y = unit_price_label)

  distinct_x <- n_distinct(plot_df$x)
  if (distinct_x >= 3L) {
    few_values <- distinct_x <= 20L
    plots_bi[[predictor]] <- plots_bi[[predictor]] +
      geom_smooth(
        method = "loess", formula = y ~ x, se = FALSE,
        span = if (few_values) 1 else 0.75,
        method.args = list(
          degree = if (few_values) 1L else 2L,
          control = stats::loess.control(statistics = "none")
        ),
        colour = "#183641", linewidth = 0.6
      )
  }
}

for (predictor in predictors_cat) {
  plot_df <- tibble(x = train[[predictor]], y = train[[outcome]]) |>
    drop_na()
  plots_bi[[predictor]] <- ggplot(plot_df, aes(x = x, y = y)) +
    geom_boxplot(fill = bse_blue, outlier.size = 0.45, outlier.alpha = 0.3) +
    scale_y_continuous(labels = axis_number) +
    labs(x = predictor, y = unit_price_label)
}

# Keep the requested factor order and use readable labels in both figures.
condition_labels <- c(to_restore = "To restore", good = "Good", new = "New")
floor_labels <- c(missing = "Missing", basement = "Basement", ground = "Ground",
                  above_ground = "Above ground", top = "Top")
category_labels <- list(CONDITION = condition_labels, FLOOR_TYPE = floor_labels)
for (predictor in names(category_labels)) {
  labels <- category_labels[[predictor]]
  plots_bi[[predictor]] <- plots_bi[[predictor]] +
    scale_x_discrete(labels = labels, guide = guide_axis(angle = 35))
  plots_uni[[predictor]] <- plots_uni[[predictor]] +
    scale_y_discrete(limits = rev, labels = labels)
}

# Give the neighborhood labels a full-height panel in both categorical grids.
neighborhood_counts <- tibble(name = df[[neighborhood]]) |>
  filter(!is.na(name)) |>
  count(name)
neighborhood_title <- theme(plot.title = ggtext::element_markdown(size = 17, face = "bold"))
plot_neighborhood_counts <- ggplot(
  neighborhood_counts,
  aes(x = n, y = forcats::fct_reorder(name, n))
) +
  geom_col(fill = bse_blue) +
  scale_x_continuous(labels = axis_number) +
  labs(title = "Neighborhood", x = "Count", y = NULL) +
  neighborhood_title

# Put the highest-median neighborhood at the top.
neighborhood_data <- tibble(name = train[[neighborhood]],
                            unit_price = train[[outcome]]) |>
  drop_na()

plot_neighborhood <- ggplot(
  neighborhood_data,
  aes(x = unit_price, y = forcats::fct_reorder(name, unit_price, median))
) +
  geom_boxplot(orientation = "y", fill = bse_blue, outlier.size = 0.45) +
  scale_x_continuous(labels = axis_number) +
  labs(title = "Neighborhood", x = unit_price_label, y = NULL) +
  neighborhood_title

# Appendix grids.
grid_ncol <- 4
appendix_grid <- function(plots, title, subtitle) {
  patchwork::wrap_plots(plots, ncol = grid_ncol) +
    patchwork::plot_annotation(title = title, subtitle = subtitle,
                               theme = plot_heading_theme)
}

grid_uni_cont <- appendix_grid(plots_uni[cont_variables],
                               "Continuous variables: histograms", full_sample_label)
grid_bi_cont <- appendix_grid(plots_bi[predictors_cont],
                              "Continuous predictors: scatterplots", train_sample_label)

cat_grid_height <- 2.6 * ceiling(length(predictors_cat) / grid_ncol)
cat_page_height <- max(cat_grid_height + 2,
                       2 + 0.24 * nrow(neighborhood_counts))
categorical_appendix <- function(plots, neighborhood_plot, title, subtitle) {
  cat_left <- patchwork::wrap_plots(
    patchwork::wrap_plots(plots[predictors_cat], ncol = grid_ncol),
    patchwork::plot_spacer(),
    ncol = 1, heights = c(cat_grid_height, cat_page_height - cat_grid_height)
  )
  patchwork::wrap_plots(cat_left, neighborhood_plot, nrow = 1, widths = c(14, 7)) +
    patchwork::plot_annotation(title = title, subtitle = subtitle,
                               theme = plot_heading_theme)
}
grid_uni_cat <- categorical_appendix(
  plots_uni, plot_neighborhood_counts, "Categorical predictors: bar plots",
  full_sample_label
)
grid_bi_cat <- categorical_appendix(
  plots_bi, plot_neighborhood, "Categorical predictors: box plots",
  train_sample_label
)

save_plot <- function(filename, plot, width, height) {
  ggsave(file.path(output_dir, filename), plot, width = width, height = height,
         units = "in", device = grDevices::cairo_pdf, bg = "white")
}

save_plot("continuous_histograms.pdf", grid_uni_cont, 14,
          0.6 + 2.6 * ceiling(length(cont_variables) / grid_ncol))
save_plot("categorical_bar_plots.pdf", grid_uni_cat, 21, cat_page_height)
save_plot("continuous_scatterplots.pdf", grid_bi_cont, 14,
          0.6 + 2.6 * ceiling(length(predictors_cont) / grid_ncol))
save_plot("categorical_box_plots.pdf", grid_bi_cat, 21, cat_page_height)

# Four square panels for the paper. All reuse the training-only plots above.
paper_variables <- c("DISTANCE_TO_DIAGONAL", "BATHNUMBER", "CONDITION", "FLOOR_TYPE")
paper_labels <- c("Distance to Diagonal (km)", "Bathrooms", "Condition", "Floor type")
paper_theme <- theme(
  aspect.ratio = 1,
  axis.title = ggtext::element_markdown(size = 8),
  axis.text = element_text(size = 7),
  plot.margin = ggplot2::margin(4, 4, 4, 4)
)
paper_plots <- lapply(seq_along(paper_variables), function(i) {
  plots_bi[[paper_variables[i]]] +
    labs(x = paper_labels[i], y = if (i == 1L) unit_price_label else NULL) +
    paper_theme
})
paper_row <- patchwork::wrap_plots(paper_plots, nrow = 1)
save_plot("paper_eda_panels.pdf", paper_row, 8.4, 2.55)

# Map the training-sample median asking price in each Idealista neighborhood.
if (!requireNamespace("idealista18", quietly = TRUE)) {
  stop("Install idealista18 to generate the Barcelona price map.")
}
polygons <- sf::st_transform(idealista18::Barcelona_Polygons, 25831)

if ("LOCATIONID" %in% names(train)) {
  polygons$map_key <- as.character(polygons$LOCATIONID)
  listing_key <- as.character(train$LOCATIONID)
} else {
  polygons$map_key <- trimws(as.character(polygons$LOCATIONNAME))
  listing_key <- trimws(as.character(train[[neighborhood]]))
}
map_prices <- tibble(map_key = listing_key, unit_price = train[[outcome]]) |>
  filter(!is.na(map_key), is.finite(unit_price)) |>
  group_by(map_key) |>
  summarise(median_price = median(unit_price), .groups = "drop")

map_data <- left_join(polygons, map_prices, by = "map_key")
if (all(is.na(map_data$median_price))) {
  stop("The cleaned neighborhood IDs or names did not match Barcelona_Polygons.")
}
unmatched <- setdiff(map_prices$map_key, polygons$map_key)
if (length(unmatched)) {
  warning(length(unmatched), " training neighborhood keys did not match the map.")
}

price_map <- ggplot(map_data) +
  geom_sf(aes(fill = median_price), colour = "#FFFFFF", linewidth = 0.22) +
  scale_fill_gradient(
    low = "#E8F4F6", high = bse_blue, na.value = "#E3E5E6",
    labels = axis_number, name = "Median asking price (€/m²)",
    guide = guide_colourbar(title.position = "top",
                            barwidth = grid::unit(32, "mm"),
                            barheight = grid::unit(2.5, "mm"))
  ) +
  theme_void(base_size = 9, base_family = "serif") +
  theme(
    legend.position = "bottom",
    legend.margin = ggplot2::margin(0, 0, 0, 0),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
    plot.margin = ggplot2::margin(4, 4, 4, 4)
  )
save_plot("paper_barcelona_price_map.pdf", price_map, 3.9, 3.55)

message("EDA exports written to ", normalizePath(output_dir))

