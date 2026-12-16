library(tidyverse)
library(sf)
library(FNN)
set.seed(123)

#Data Prep

bcn <- read.csv("C:/Users/tomfa/OneDrive/Documents/BSE/Economics Programme/Term 1/Data Science/Group Project/barcelona_listings.csv")
bcn <- subset(bcn, select = -PRICE)


bcn <-
  bcn |>
  mutate(
    FLOOR_TYPE = factor(
      FLOOR_TYPE,
      levels = c("above_ground", "basement", "ground", "top", "missing")
    ),
    AMENITYID = factor(
      AMENITYID,
      levels = c("kitchen_furniture", "none", "kitchen")
    ),
    FLATLOCATIONID = factor(
      FLATLOCATIONID,
      levels = c("exterior", "interior", "unknown")
    ),
    CONDITION = factor(
      CONDITION,
      levels = c("good", "to_restore", "new")
    ),
    NEIGHBORHOOD = factor(NEIGHBORHOOD)
  )

#view(bcn)

library(fastDummies)

bcn <- bcn |>
  dummy_cols(
    select_columns = c("FLOOR_TYPE", "AMENITYID", "FLATLOCATIONID",
                       "CONDITION", "NEIGHBORHOOD"),
    remove_selected_columns = TRUE,
    remove_first_dummy = FALSE
  )

#view(bcn)
bcn_2 <- bcn |>
  select(-starts_with("NEIGHBORHOOD_"))


train <- subset(bcn, is_train == 1, select = -is_train)
test  <- subset(bcn, is_train == 0, select = -is_train)
#view(train)
#view(test)
y.train <- train$UNITPRICE
y.test  <- test$UNITPRICE
x.train <- train[, names(train) != "UNITPRICE"]
x.test  <- test[,  names(test)  != "UNITPRICE"]


#Scaling

num_cols <- which(sapply(as.data.frame(x.train), function(v) !all(v %in% c(0, 1))))

x.train.s <- x.train
x.test.s  <- x.test

train_scaled <- scale(x.train[, num_cols, drop = FALSE])
x.train.s[, num_cols] <- train_scaled

x.test.s[, num_cols] <- scale(x.test[, num_cols, drop = FALSE],
                              center = attr(train_scaled, "scaled:center"),
                              scale  = attr(train_scaled, "scaled:scale"))

#Tuning and 5 fold cross validation

set.seed(123)
k_values <- 1:30
folds <- sample(rep(1:5, length.out = nrow(x.train)))

cv_mse <- sapply(k_values, function(k) {
  mean(sapply(1:5, function(f) {
    x.fit  <- x.train[folds != f, , drop = FALSE]
    x.hold <- x.train[folds == f, , drop = FALSE]
    
    # Standardise using the four fitting folds only
    fit_scaled <- scale(x.fit[, num_cols, drop = FALSE])
    x.fit[, num_cols] <- fit_scaled
    x.hold[, num_cols] <- scale(x.hold[, num_cols, drop = FALSE],
                                center = attr(fit_scaled, "scaled:center"),
                                scale  = attr(fit_scaled, "scaled:scale"))
    
    fit <- knn.reg(train = x.fit,
                   test  = x.hold,
                   y     = y.train[folds != f],
                   k     = k)
    mean((y.train[folds == f] - fit$pred)^2)
  }))
})


best_k <- k_values[which.min(cv_mse)]
best_k

plot(k_values, cv_mse, type = "b", pch = 16,
     xlab = "Number of neighbours (k)", ylab = "5-fold CV MSE",
     main = "KNN: choosing k by 5-fold cross-validation")

abline(v = best_k, col = "red", lty = 2)
points(best_k, min(cv_mse), col = "red", pch = 16, cex = 1.5)

legend("topright", legend = paste("Optimal k =", best_k),
       col = "red", lty = 2, pch = 16)

#Running the model
knn.fit <- knn.reg(train = x.train.s, test = x.test.s, y = y.train, k = best_k)
test_mse <- mean((y.test - knn.fit$pred)^2)
test_mse
pred <- knn.fit$pred
rmse <- sqrt(test_mse)

#Plots


results_df <- data.frame(
  actual    = y.test,
  predicted = knn.fit$pred,
  residual  = y.test - knn.fit$pred
)

write.csv(results_df, "data/knn_predictions.csv", row.names = FALSE)

### EXTENSION: VALIDATING WITH AND WITHOUT NEIGHBORHOODS



n_train <- sum(bcn$is_train == 1)

# Same validation rows and CV folds for both models
set.seed(123)
val_idx <- sample(n_train, size = round(0.2 * n_train))
folds <- sample(rep(1:5, length.out = n_train - length(val_idx)))
k_values <- 1:30

validate_knn <- function(data) {
  train_full <- subset(data, is_train == 1, select = -is_train)
  train <- train_full[-val_idx, ]   # 80% for fitting
  val   <- train_full[val_idx, ]    # 20% for validation
  
  y.train <- train$UNITPRICE
  y.val   <- val$UNITPRICE
  x.train <- as.matrix(train[, names(train) != "UNITPRICE"])
  x.val   <- as.matrix(val[, names(val) != "UNITPRICE"])
  
  num_cols <- which(apply(x.train, 2, function(v) !all(v %in% c(0, 1))))
  
  # 5-fold CV to choose k
  cv_mse <- sapply(k_values, function(k) {
    mean(sapply(1:5, function(f) {
      x.fit  <- x.train[folds != f, , drop = FALSE]
      x.hold <- x.train[folds == f, , drop = FALSE]
      
      # Standardise using the four fitting folds only
      fit_scaled <- scale(x.fit[, num_cols, drop = FALSE])
      x.fit[, num_cols] <- fit_scaled
      x.hold[, num_cols] <- scale(x.hold[, num_cols, drop = FALSE],
                                  center = attr(fit_scaled, "scaled:center"),
                                  scale  = attr(fit_scaled, "scaled:scale"))
      
      fit <- knn.reg(train = x.fit,
                     test  = x.hold,
                     y     = y.train[folds != f],
                     k     = k)
      mean((y.train[folds == f] - fit$pred)^2)
    }))
  })
  best_k <- k_values[which.min(cv_mse)]
  
  # Standardise non-binary columns using the 80% only
  scaled <- scale(x.train[, num_cols, drop = FALSE])
  x.train[, num_cols] <- scaled
  x.val[, num_cols] <- scale(x.val[, num_cols, drop = FALSE],
                             center = attr(scaled, "scaled:center"),
                             scale  = attr(scaled, "scaled:scale"))
  
  # Validation performance
  pred <- knn.reg(train = x.train, test = x.val, y = y.train, k = best_k)$pred
  val_mse <- mean((y.val - pred)^2)
  
  data.frame(best_k = best_k, val_mse = val_mse, val_rmse = sqrt(val_mse))
}

results <- rbind(
  with_neighbourhood    = validate_knn(bcn),
  without_neighbourhood = validate_knn(bcn_2)
)
results