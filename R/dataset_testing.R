set.seed(123)
devtools::install_github("paezha/idealista18")

library(dplyr) 
library(ggplot2) 
library(idealista18) 
library(sf) 
library(skimr) 
library(glmnet)

# Parameters
training_split <- 0.8 #Share of data to be used on training
n_folds <- 10 # For LASSO/RIDGE

# Temporary data cleaning
df <- Barcelona_Sale |>
  sf::st_drop_geometry() %>% mutate(PERIOD=factor(PERIOD)) %>% 
  select(-ASSETID, -UNITPRICE, -PARKINGSPACEPRICE,
         -HASPARKINGSPACE, -ISPARKINGSPACEINCLUDEDINPRICE,
         -CONSTRUCTIONYEAR) %>% #Removing assetid, parking variables, construction year
  na.omit() %>% # For now removing NA values
  mutate(row_id = row_number()) #Adding a rowid for sampling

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
# Running simlpe linear model on training and predicting on test
# Currently uses all columns

regression <- lm(PRICE~., data=train)
predict_lm <- predict(regression,test)

results_lm <- data.frame(
  actual    = y_test,
  predicted = as.numeric(predict_lm),
  residual = y_test - as.numeric(predict_lm),
  squared_error = (y_test - as.numeric(predict_lm))^2
)

summary(regression)
summary(results_lm)

# Using a log transformation

# NOTE: USING LOG TRANFORM OF AREA TO CORRECT?
regression_log <- lm(log(PRICE) ~ . - CONSTRUCTEDAREA + log(CONSTRUCTEDAREA), data = train)
# Transforming back to euros so we can compare
predict_lm_log <- exp(predict(regression_log,test))

results_lm_log <- data.frame(
  actual    = y_test,
  predicted = as.numeric(predict_lm_log),
  residual = y_test - as.numeric(predict_lm_log),
  squared_error = (y_test - as.numeric(predict_lm_log))^2
)

summary(regression_log)
summary(results_lm_log)

# Further comparisons of linear models
comparison <- data.frame(
  model = c("lm: PRICE", "lm: log(PRICE)"),
  MSE   = c(mean(results_lm$squared_error),  mean(results_lm_log$squared_error)),
  MAE   = c(mean(abs(results_lm$residual)),  mean(abs(results_lm_log$residual))),
  MedAE = c(median(abs(results_lm$residual)), median(abs(results_lm_log$residual)))
)
comparison

#### LASSO #### 
cv_fit <- cv.glmnet(x_train,y_train,alpha=1,nfolds=n_folds)
coef(cv_fit, s = "lambda.1se") # Using predictors 1SE away like in class

pred <- predict(cv_fit, newx = x_test, s = "lambda.1se")

results <- data.frame(
  actual    = y_test,
  predicted = as.numeric(pred),
  residual = y_test - as.numeric(pred),
  squared_error = (y_test - as.numeric(pred))^2
)

ggplot(results, aes(x = actual, y = predicted)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, colour = "red", linetype = "dashed") +
  labs(
    title = "LASSO: predicted vs actual PRICE",
    x = "Actual PRICE",
    y = "Predicted PRICE"
  ) +
  theme_minimal()

print(paste0("LASSO model MSE:",mean(results$squared_error)))
print(paste0("Difference between LASSO and linear MSE",mean(results$squared_error) - mean(results_lm$squared_error)))
