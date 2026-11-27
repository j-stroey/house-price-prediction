# Random forest for total asking price in Barcelona
source("R/config.r")

# 1. Select the target and a small set of predictors.
# Use listing characteristics available at prediction time.
# (for now i dont use all variables)
listings <- sf::st_drop_geometry(idealista18::Barcelona_Sale)

# Save backup version of data:
#listings |> rio::export("data/barcelona_data_not_clean.csv")

predictors <- c(
  "CONSTRUCTEDAREA", "ROOMNUMBER", "BATHNUMBER", "HASTERRACE",
  "HASLIFT", "DISTANCE_TO_CITY_CENTER", "DISTANCE_TO_METRO"
)
target <- "UNITPRICE"

# For now just dropping all missings:
data <- na.omit(listings[, c(target, predictors)])

# 2. Split the data 80/20
set.seed(123)
train_rows <- sample.int(nrow(data), size = floor(0.8 * nrow(data)))
train <- data[train_rows, ]
test <- data[-train_rows, ]

X_train <- train[, predictors]
y_train <- train[,target]
X_test <- test[, predictors]
y_test <- test[,target]

# 3. Try a few values of mtry (the number of candidates at each split).
# Select mtry using out-of-bag RMSE from the training data.
tuning <- expand.grid(
  mtry = c(2, 4, 6),
  nodesize = c(5, 10, 20, 40)
)
tuning$oob_rmse <- NA_real_
tuning$oob_mse <- NA_real_

for (i in seq_len(nrow(tuning))) {

  # Fit tree:
  fit <- randomForest::randomForest(
    x = X_train,
    y = y_train,
    mtry = tuning$mtry[i],
    nodesize = tuning$nodesize[i],
    ntree = 10,
    do.trace = 10
  )

  # Save performance metrics:
  tuning$oob_mse[i] <- fit$mse
  tuning$oob_rmse[i] <- sqrt(tail(fit$mse, 1))
}

print(tuning)


ggplot(tuning, aes(x = mtry, y = oob_rmse, colour = factor(nodesize))) +
  geom_line() +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = sort(unique(tuning$mtry))) +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    x = "Predictors considered at each split (mtry)",
    y = "Out-of-bag RMSE (€)",
    colour = "nodesize"
  ) +
  theme_bw() +
  theme(legend.position = "bottom")



# Picking the best model:
best_hyperparams <- tuning$mtry[which.min(tuning$oob_rmse)]

# 4. Fit the final forest and calculate test RMSE in euros.
rf <- randomForest::randomForest(
  x = X_train,
  y = y_train,
  mtry = best_mtry,
  ntree = 200,
  do.trace=10
)

predictions <- predict(rf, newdata = X_test)
test_rmse <- sqrt(mean((y_test - predictions)^2))

cat(sprintf("Selected mtry: %d\nTest RMSE: EUR %.2f\n", best_mtry, test_rmse))
