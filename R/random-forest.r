# Random forest for asking price per square metre in Barcelona
source("R/config.r")

# Set this manually after inspecting the elbow plot.
n_clusters <- 20L

# 1. Load the cleaned data and check the modeling columns.
data <- import("data/barcelona_listings.csv")
if (anyNA(data[, c(target, predictors)])) {
  stop("Missing values in the target or predictors.")
}

# 2. Use the existing train/test split.
train <- data |> filter(is_train == 1L)
test  <- data |> filter(is_train == 0L)

# Give each neighborhood one row. The cluster inputs use training prices only.
neighborhood_stats <- train |>
  group_by(NEIGHBORHOOD) |>
  summarise(
    mean_price = mean(.data[[target]]),
    sd_price = sd(.data[[target]]),
    .groups = "drop"
  ) |>
  filter(is.finite(sd_price))

cluster_inputs <- scale(neighborhood_stats[, c("mean_price", "sd_price")])
if (any(!is.finite(cluster_inputs))) {
  stop("K-means requires variation in both neighborhood price summaries.")
}

k_values <- seq_len(min(25L, nrow(unique(cluster_inputs))))
cluster_fits <- lapply(k_values, function(k) {
  kmeans(cluster_inputs, centers = k, nstart = 50)
})
elbow <- tibble(
  k = k_values,
  explained_variance = vapply(cluster_fits, function(fit) {
    max(0, 1 - fit$tot.withinss / fit$totss)
  }, numeric(1))
)

p_elbow <- ggplot(elbow, aes(k, explained_variance)) +
  geom_line(colour = bse_blue) +
  geom_point(colour = bse_blue, size = 2.5) +
  scale_x_continuous(breaks = k_values) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
  labs(
    title = "**Neighborhood clusters:** elbow plot",
    x = "Number of clusters",
    y = "Variance explained",
    caption = paste(
      "Explained variance = 1 − (within-cluster sum of squares / total sum of squares).",
      "Inputs are the standardized neighborhood mean and SD of asking price per m², using training listings.",
      sep = "<br>"
    )
  )

ggsave("output/random-forest-neighborhood-elbow.pdf", p_elbow,
       width = 7, height = 4, device = grDevices::cairo_pdf, bg = "white")
print(p_elbow)

if (!n_clusters %in% k_values) {
  stop("Choose n_clusters from the values shown in the elbow plot.")
}

# Use one fixed lookup throughout OOB tuning and held-out prediction.
cluster_lookup <- setNames(
  cluster_fits[[n_clusters]]$cluster,
  as.character(neighborhood_stats$NEIGHBORHOOD)
)
train_cluster <- unname(cluster_lookup[as.character(train$NEIGHBORHOOD)])
fallback_cluster <- as.integer(names(which.max(table(train_cluster))))

# Neighborhoods without an estimated SD or absent from training use the
# cluster with the most training listings.
add_cluster <- function(data) {
  cluster <- unname(cluster_lookup[as.character(data$NEIGHBORHOOD)])
  cluster[is.na(cluster)] <- fallback_cluster
  data$NEIGHBORHOOD_CLUSTER <- factor(cluster, levels = seq_len(n_clusters))
  data
}

cat_vars <- setdiff(cat_predictors, "NEIGHBORHOOD")
rf_vars <- replace(predictors, predictors == "NEIGHBORHOOD", "NEIGHBORHOOD_CLUSTER")

train <- add_cluster(train) |> mutate(across(all_of(cat_vars), factor))
test <- add_cluster(test) |> mutate(across(
  all_of(cat_vars), ~ factor(.x, levels = levels(train[[cur_column()]]))
))

X_train <- train[, rf_vars, drop = FALSE]
y_train <- train[[target]]
X_test <- test[, rf_vars, drop = FALSE]
y_test <- test[[target]]

# 3. Tune the forest using OOB RMSE and the fixed training-only cluster lookup.
# OOB prices contributed to the lookup. Use test RMSE to report performance.
length(predictors)
sqrt(32)

tuning <- expand.grid(
  mtry = c(8, 12, 16, 18, 20, 22, 24, 32),
  nodesize = c(5, 10, 15, 20)
)
tuning$oob_rmse <- NA_real_
tuning$oob_mse <- NA_real_

# Setting n trees and storage for MSE vectors for all trees:
n_trees = 100
rmse_by_tree <- matrix(
  NA_real_,
  nrow = n_trees,
  ncol = nrow(tuning)
)

# looping over parameter grid:
for (i in seq_len(nrow(tuning))) {
  print(paste0("forest ", i, "/", nrow(tuning)))

  # Fit forest:
  fit <- randomForest::randomForest(
    x = X_train,
    y = y_train,
    mtry = tuning$mtry[i],
    nodesize = tuning$nodesize[i],
    ntree = n_trees,
    do.trace = 20
  )

  # Save performance metrics:
  rmse_by_tree[, i] <- sqrt(fit$mse)
  tuning$oob_mse[i] <- tail(fit$mse,1)
  tuning$oob_rmse[i] <- sqrt(tail(fit$mse, 1))
}

print(tuning)
648.8462^2
# Plotting hyperparameter search:
p_hyperparams <- ggplot(
  tuning, aes(x = mtry, y = oob_rmse, colour = factor(nodesize)))+
  geom_line()+
  geom_point(size = 2.5)+
  scale_x_continuous(breaks = sort(unique(tuning$mtry)))+
  scale_y_continuous(labels = scales::label_comma())+
  scale_colour_manual(values = unname(jonas_colors))+
  theme(legend.title.position = "left") +
  guides(colour = guide_legend(nrow = 1))+
  labs(
    title = "**Random forest:** hyperparameter search",
    x = "Predictors considered at each split",
    y = "OOB RMSE (€/m²)",
    colour = "Node size"
  )

rmse_by_size <- data.frame(
  n_trees = seq_len(nrow(rmse_by_tree)),
  mean_oob_rmse = rowMeans(rmse_by_tree)
)

p_forest_size <- ggplot(
  rmse_by_size, aes(n_trees, mean_oob_rmse))+
  geom_line(colour = "black", linewidth = 0.8)+
  scale_y_continuous(labels = scales::label_comma())+
  labs(
    title = "forest size",
    x = "Number of trees",
    y = "Mean OOB RMSE (€/m²)"
  )
p_hyperparams

# Combine plots 
p_combined <- patchwork::wrap_plots(
  p_hyperparams + labs(caption = NULL),
  p_forest_size,
  nrow = 1,
  widths = c(2, 1))+
  patchwork::plot_annotation(
    caption = glue::glue("Number of trees per forest: {n_trees}")
  )

p_combined

# Export tuning plot:
ggsave("output/random-forest-tuning.pdf", p_combined,
       height = 3.5, width = 8, device = grDevices::cairo_pdf, bg = "white")

# 4. Fit the final forest and evaluate test RMSE
best_hyperparams <- tuning[which.min(tuning$oob_rmse), ]

rf <- randomForest::randomForest(
  x = X_train,
  y = y_train,
  mtry = best_hyperparams$mtry,
  nodesize = best_hyperparams$nodesize,
  ntree = 250,
  importance = TRUE,
  do.trace = 20
)

# Predict on test data:
predictions <- predict(rf, newdata = X_test)
pred_rf <- predictions
test_rmse <- sqrt(mean((y_test - predictions)^2))
print(test_rmse)

# 5. Rank predictors by out-of-bag permutation importance.
# The full-training cluster lookup is also used for these OOB predictions.
imp <- randomForest::importance(rf, type = 1, scale = FALSE)

predictor_importance <- data.frame(
  predictor = rownames(imp),
  increase_in_mse = imp[, 1],
  row.names = NULL
) |>
  dplyr::arrange(dplyr::desc(increase_in_mse))

# Plot the 10 most important predictors
p_importance <- ggplot(
  head(predictor_importance, 10),
  aes(x = reorder(predictor, increase_in_mse), y = increase_in_mse)
) +
  geom_col(fill = bse_blue, width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    title = "**Random forest:** top 10 predictors",
    x = NULL,
    y = "Increase in OOB MSE after permuting each predictor"
  )

print(p_importance)

ggsave("output/random-forest-importance-top10.pdf", p_importance, height = 4, width = 6)

# Write predictor importance to file to be picked up by downstream script:
head(predictor_importance, 10) |> write_csv("output/rf_imp.csv")

# Plot all predictors:
p_importance_all <- ggplot(
  predictor_importance,
  aes(x = reorder(predictor, increase_in_mse), y = increase_in_mse)
) +
  geom_col(fill = bse_blue, width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    title = "**Random forest:** predictor importance",
    x = NULL,
    y = "Increase in OOB MSE after permuting each predictor"
  )

print(p_importance_all)
ggsave("output/random-forest-importance-all.pdf", p_importance_all, height = 8, width = 6)

# Writing file with predictions for downstream script:
prediction_data <- tibble(
  actual = y_test,
  predicted = predictions
)
write.csv(prediction_data, "output/random-forest-predictions.csv")

price_range <- range(prediction_data$actual, prediction_data$predicted)

p_predictions <- ggplot(prediction_data, aes(x = actual, y = predicted)) +
  geom_point(colour = bse_blue, alpha = 0.25, size = 1.2) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
  geom_smooth(color="black", se=F, linewidth=.6)+
  coord_equal(xlim = price_range, ylim = price_range) +
  labs(
    title = "**Random forest:** predicted versus actual asking prices",
    x = "Actual asking price (€/m²)",
    y = "Predicted asking price (€/m²)"
  )
p_predictions

ggsave("output/random-forest-predictions.pdf", p_predictions, height = 8, width = 6)

