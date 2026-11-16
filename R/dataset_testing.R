set.seed(123)
devtools::install_github("paezha/idealista18")

library(dplyr) 
library(ggplot2) 
library(idealista18) 
library(sf) 
library(skimr) 
library(glmnet)

#> #Dont' want ASSETID for now, no price or unit price either
df <- Barcelona_Sale |>
  sf::st_drop_geometry() %>% mutate(PERIOD=factor(PERIOD)) %>% 
  select(-ASSETID, -UNITPRICE) %>%
  na.omit() %>% # For now removing NA values
  mutate(row_id = row_number()) #Adding a rowid for sampling

# 80/20 split of test and train data
train <- df |> slice_sample(prop = 0.8) 
test  <- anti_join(df, train, by = "row_id")

train <- select(train, -row_id)
test  <- select(test, -row_id)

# Prepping X 
x_train <- model.matrix(PRICE~.,data=train)[,-1]
x_test <- model.matrix(PRICE~.,data=test)[,-1]
y_train <- train$PRICE
y_test <- test$PRICE

#LM is pretty simple and powerful. Here just on train
regression <- lm(PRICE~., data=train)
predict_lm <- predict(regression,test)

results_lm <- data.frame(
  actual    = y_test,
  predicted = as.numeric(predict_lm),
  residual = y_test - as.numeric(predict_lm),
  squared_error = (y_test - as.numeric(predict_lm))^2
)

print(paste0("Linear model MSE:",mean(results_lm$squared_error)))

# LASSO
cv_fit <- cv.glmnet(x_train,y_train,alpha=0.5,nfolds=10)
coef(cv_fit, s = "lambda.1se") # What my predictors at 1se away are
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
