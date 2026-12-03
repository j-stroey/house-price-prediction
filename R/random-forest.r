# Random forest for asking price per square metre in Barcelona
source("R/config.r")

#listings <- sf::st_drop_geometry(idealista18::Barcelona_Sale)

# 1: load in clean data set and define variables:
data <- import("data/barcelona_listings.csv")

# Making sure there are no more missings:
if(nrow(data) != nrow(na.omit(data[, c(target, predictors)]))){
  stop("Missing values were dropped.. this should not happen here!")}

# 2. Split the data 80/20
train <- data |> filter(is_train==1)
test <- data |> filter(is_train==0)

# Keep at most 53 neighborhood levels for randomForest.
# Use training frequencies so the test set does not affect the grouping.
neighborhood_counts <- sort(table(as.character(train$NEIGHBORHOOD)), decreasing = TRUE)
if (length(neighborhood_counts) > 53L) {
  kept_neighborhoods <- names(neighborhood_counts)[seq_len(52L)]
  train$NEIGHBORHOOD <- ifelse(
    train$NEIGHBORHOOD %in% kept_neighborhoods, as.character(train$NEIGHBORHOOD), "Other"
  )
  test$NEIGHBORHOOD <- ifelse(
    test$NEIGHBORHOOD %in% kept_neighborhoods, as.character(test$NEIGHBORHOOD), "Other"
  )
}

train <- train |> mutate(across(all_of(cat_predictors), factor))
test <- test |> mutate(across(all_of(cat_predictors), factor))

X_train <- train[, predictors]
y_train <- train[[target]]
X_test <- test[, predictors]
y_test <- test[[target]]

# 3. Hyperparameter tuning, based on OOB:
length(predictors)

tuning <- expand.grid(
  mtry = c(16, 20, 22, 24, 26, 28, 32),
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

  # Fit tree:
  fit <- randomForest::randomForest(
    x = X_train,
    y = y_train,
    mtry = tuning$mtry[i],
    nodesize = tuning$nodesize[i],
    ntree = n_trees,
    do.trace = 10
  )

  # Save performance metrics:
  rmse_by_tree[, i] <- sqrt(fit$mse)
  tuning$oob_mse[i] <- tail(fit$mse,1)
  tuning$oob_rmse[i] <- sqrt(tail(fit$mse, 1))
}

print(tuning)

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

# Export tuning plot:
p_combined |> ggsave(filename="output/random-forest-tuning.pdf", height=3.5, width=8)

# 4. Fit the final forest and evaluate test RMSE
best_hyperparams <- tuning[which.min(tuning$oob_rmse), ]

rf <- randomForest::randomForest(
  x = X_train,
  y = y_train,
  mtry = best_hyperparams$mtry,
  nodesize = best_hyperparams$nodesize,
  ntree = 200,
  importance = TRUE,
  do.trace = 10
)

predictions <- predict(rf, newdata = X_test)
test_rmse <- sqrt(mean((y_test - predictions)^2))

# 5. Rank predictors by out-of-bag permutation importance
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

p_importance |> ggsave(filename="output/random-forest-importance-top10.pdf", height=4, width=6)


# Plot all predictors:
p_importance_all <- ggplot(
  predictor_importance,
  aes(x = reorder(predictor, increase_in_mse), y = increase_in_mse)) +
  geom_col(fill = bse_blue, width = 0.7) +
  coord_flip() +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    title = "**Random forest:** predictor importance",
    x = NULL,
    y = "Increase in OOB MSE after permuting each predictor"
  )

print(p_importance_all)

p_importance_all |> ggsave(filename="output/random-forest-importance-all.pdf", height=8, width=6)


