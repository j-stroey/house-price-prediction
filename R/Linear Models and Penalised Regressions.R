set.seed(123)
devtools::install_github("paezha/idealista18")

library(dplyr) 
library(ggplot2) 
library(idealista18) 
library(sf) 
library(skimr) 
library(glmnet)
library(xgboost)


# Parameters
training_split <- 0.8 #Share of data to be used on training
n_folds <- 10 # For LASSO/RIDGE
results <- list() # Will return list

# Getting polygons to support identifying neighbourhood fixed effects
bcn_polys <- idealista18::Barcelona_Polygons |>
  st_transform(st_crs(Barcelona_Sale)) |>      # match the CRS of the sales points
  select(NEIGHBOURHOOD = LOCATIONNAME) 

# Temporary data cleaning
df <- Barcelona_Sale |>
  st_join(bcn_polys, left = TRUE) %>% #Adding neighbour
  sf::st_drop_geometry() %>% 
  mutate(PERIOD=factor(PERIOD), log_area=log(CONSTRUCTEDAREA),
         row_id = row_number()) %>%  #Adding log area, sampling handle
  select(-ASSETID, -UNITPRICE, -PARKINGSPACEPRICE,
         -ISPARKINGSPACEINCLUDEDINPRICE,
         -CONSTRUCTIONYEAR) %>% #Removing assetid, parking variables, construction year
  na.omit() # For now removing NA values

# Quick skimr readout on the filtered data
df %>% skim()

# Splitting the data into testing and training
train <- df |> slice_sample(prop = training_split)
test  <- anti_join(df, train, by = "row_id")
train <- select(train, -row_id)
test  <- select(test, -row_id)

# Prepping X to be in matrices form
x_train <- model.matrix(PRICE~.,data=train)[,-1]
x_test <- model.matrix(PRICE~.,data=test)[,-1]
y_train <- train$PRICE
y_test <- test$PRICE

# Showing dimensions of the test data
cat("x_train:", dim(x_train), "\n")
cat("x_test: ", dim(x_test), "\n")
cat("y_train:", length(y_train), "\n")
cat("y_test: ", length(y_test), "\n")

#### LINEAR REGRESSIONS ####
# Running simple linear model on training and predicting on test
# Currently uses all columns

regression <- lm(PRICE~., data=train)
predict_lm <- predict(regression,test)

results[["linear_base"]] <- data.frame(
  actual    = y_test,
  predicted = as.numeric(predict_lm),
  residual = y_test - as.numeric(predict_lm),
  squared_error = (y_test - as.numeric(predict_lm))^2
)

## Using a log transformation of price ##
regression_log <- lm(log(PRICE) ~ . , data = train)
# Transforming back to euros so we can compare
predict_lm_log <- exp(predict(regression_log,test))

results[["log"]] <- data.frame(
  actual    = y_test,
  predicted = as.numeric(predict_lm_log),
  residual = y_test - as.numeric(predict_lm_log),
  squared_error = (y_test - as.numeric(predict_lm_log))^2
)

#### LASSO/RIDGE #### 
# Alpha = 0 is ridge, 1 LASSO
alphas <- c(0, 0.25, 0.5, 0.75, 1)
fits    <- list()   
for(i in alphas){
  # Storing in dictionary so we can pull
  key <- paste0("LASSO_RIDGE_Alpha:", i)
  fits[[key]] <- cv.glmnet(x_train,y_train,alpha=i,nfolds=n_folds)
  
  #Using 1 SE away values
  pred <- as.numeric(predict(fits[[key]], newx = x_test, s = "lambda.1se"))
  
  results[[key]] <- data.frame(
    actual    = y_test,
    predicted = as.numeric(pred),
    residual = y_test - as.numeric(pred),
    squared_error = (y_test - as.numeric(pred))^2
  )
}

# Trying gboosting on raw price
xgb_fit <- xgboost(data = x_train, label = y_train, nrounds = 500, eta = 0.05, max_depth = 6, subsample = 0.8, colsample_bytree = 0.8, verbose = 0)
results[["xgb_log"]] <- data.frame(
  actual = y_test, predicted = predict(xgb_fit, x_test)) |> mutate(residual = actual - predicted, squared_error = residual^2)

# Comparing results
results_all <- bind_rows(results, .id = "key")

comparison_all <- results_all |>
  group_by(key) |>
  summarise(
    n     = n(),
    MSE   = mean(squared_error),
    RMSE  = sqrt(MSE),
    MAE   = mean(abs(residual)),
    MedAE = median(abs(residual)),
    MedAPE = median(abs(residual) / actual)
  ) |>
  arrange(MAE)
comparison_all
