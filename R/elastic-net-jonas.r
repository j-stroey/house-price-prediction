# Elastic net for asking price per square metre in Barcelona
source("R/config.r")

# 1. Load the clean data set
data <- import("data/barcelona_listings.csv")

if (anyNA(data[, c(target, predictors)])) {
  stop("Missing values in the target or predictors.")
}

# 2. Use the existing train/test split
train <- data |> filter(is_train == 1)
test <- data |> filter(is_train == 0)

category_levels <- lapply(train[cat_predictors], function(x) sort(unique(x)))

make_matrix <- function(listings) {
  X <- as.matrix(listings[, cont_predictors, drop = FALSE])

  # One indicator per training level. Unseen levels get all zeros.
  for (predictor in cat_predictors) {
    levels <- category_levels[[predictor]]
    indicators <- 1L * outer(listings[[predictor]], levels, "==")
    colnames(indicators) <- paste(predictor, levels, sep = "=")
    X <- cbind(X, indicators)
  }

  X
}

X_train <- make_matrix(train)
y_train <- train[[target]]
X_train

# 3. Tune alpha and lambda by 10-fold cross-validation
# Use the same folds for every alpha. The seed is set in config.r.
foldid <- sample(rep(1:10, length.out = nrow(train)))

tuning <- data.frame(
  alpha = c(0, 0.25, 0.5, 0.75, 1),
  lambda = NA_real_,
  cv_rmse = NA_real_
)
cv_fits <- vector("list", nrow(tuning))

for (i in seq_len(nrow(tuning))) {
  fit <- glmnet::cv.glmnet(
    x = X_train,
    y = y_train,
    alpha = tuning$alpha[i],
    foldid = foldid,
    type.measure = "mse",
    grouped = FALSE,
    standardize = TRUE
  )

  cv_fits[[i]] <- fit
  tuning$lambda[i] <- fit$lambda.min
  tuning$cv_rmse[i] <- sqrt(fit$cvm[match(fit$lambda.min, fit$lambda)])
}

print(tuning)

# 4. Use the selected fit from the full training set and evaluate test RMSE
best_row <- which.min(tuning$cv_rmse)
best_hyperparams <- tuning[best_row, ]
elastic_net <- cv_fits[[best_row]]

X_test <- make_matrix(test)
y_test <- test[[target]]

predictions <- as.numeric(predict(elastic_net, newx = X_test, s = "lambda.min"))
test_rmse <- sqrt(mean((y_test - predictions)^2))

print(best_hyperparams)
print(test_rmse)
