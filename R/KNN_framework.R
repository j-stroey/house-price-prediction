#0. Preamble

# install.packages("devtools")
# 
#devtools::install_github("paezha/idealista18")
#pak::pak("paezha/idealista18")

# install.packages("glmnet")
#install.packages("xtable")
#install.packages("pROC")
#install.packages("repr")
#install.packages("FNN")
#install.packages("randomForest")
#install.packages("gbm")
#install.packages("xgboost")
#install.packages("tidyverse")

#install.packages("leaflet")
#install.packages("sf")


library(tidyverse)
library(sf)
#library(idealista18)
#library(leaflet)
#library(jsonlite)

set.seed(123)
#d_old <- as.data.frame(Barcelona_Sale)
d1 <- read.csv("C:/Users/tomfa/OneDrive/Documents/BSE/Economics Programme/Term 1/Data Science/Group Project/barcelona_listings.csv")



#Model 1: Linear- already done
# Model 2 Logistic- not doing because its for classified data
#Model 3: K-Nearest Neighbors


# 1: Simplifying the data for testing- removing 30 columns
#d_small <- d1
#d_small <- d_small[, -((ncol(d_small) - 29):ncol(d_small))]

# 2: Create training data and test data
n <- nrow(d1)
train.idx <- sample(n, size = round(0.8 * n))   # 80% training/test split rather than arbitrary 40k rows

train.ds <- d1[train.idx, ]
test.ds  <- d1[-train.idx, ]

#install.packages("FNN")
library(FNN)

# 3. Separate the target from the predictors
y.train <- train.ds$UNITPRICE
y.test  <- test.ds$UNITPRICE

x.train <- train.ds[, names(train.ds) != "UNITPRICE"]
x.test  <- test.ds[,  names(test.ds)  != "UNITPRICE"]

# 4. Keep numeric predictors only (KNN can't use character/factor columns directly)
num_cols <- sapply(x.train, is.numeric)
x.train <- x.train[, num_cols]
x.test  <- x.test[,  num_cols]

# 5. Handle missing values (KNN fails on NAs). Simplest option: drop incomplete rows
ok.train <- complete.cases(x.train, y.train)
ok.test  <- complete.cases(x.test,  y.test)
x.train <- x.train[ok.train, ];  y.train <- y.train[ok.train]
x.test  <- x.test[ok.test, ];    y.test  <- y.test[ok.test]

#VERY VERY IMPORTANT STEP
# 6. Scale using the TRAINING means/SDs, and apply the same to the test set
x.train.s <- scale(x.train)
x.test.s  <- scale(x.test,
                   center = attr(x.train.s, "scaled:center"),
                   scale  = attr(x.train.s, "scaled:scale"))

drop_cols <- c("PERIOD", "BUILTTYPEID_1")

x.train <- x.train[, !colnames(x.train) %in% drop_cols]
x.test  <- x.test[,  !colnames(x.test)  %in% drop_cols]

x.train.s <- scale(x.train)
x.test.s  <- scale(x.test,
                   center = attr(x.train.s, "scaled:center"),
                   scale  = attr(x.train.s, "scaled:scale"))

#Basically you want variables that have higher means and standard deviations to not overpower the other variables
#So each column is rescaled to a standard normal
#The test set is scaled using the training set’s mean and standard deviation (stored as attributes by scale()), not its own. This is important because:
# Using the test set’s own statistics would leak information from the test data and make the two sets inconsistently scaled
# 

# 7. Fit and predict
k_1 <- 5
knn.fit <- knn.reg(train = x.train.s, test = x.test.s, y = y.train, k = k_1)

# 8. Evaluate
pred <- knn.fit$pred
rmse <- sqrt(mean((pred - y.test)^2))
rmse


#colSums(is.na(x.train.s))
#colSums(is.na(x.test.s))
#sum(is.na(y.train))
#class(x.train.s)
#as.data.frame(x.train.s) %>% filter(is.na(PERIOD)) %>% glimpse()
#nrow(d1[d1$PERIOD == "201803", ])

#This is our root means sq error
#Obvs just the square root of MSE that we use
#Root of it is basically st dev from mean
#Currently getting a value of 56, 474.9 which is okay
#Considering avg house prices are >100,000

mean(d1$UNITPRICE) #395,770.6
(rmse/ mean(d1$UNITPRICE))*100
#14.27% 

#9. Trying different k values
k_vals <- c(1:50)
rmse_k <- sapply(k_vals, function(k) {
  p <- knn.reg(x.train.s, x.test.s, y.train, k = k)$pred
  sqrt(mean((p - y.test)^2))
})
data.frame(k = k_vals, rmse = rmse_k)

#10. Visualise- These are all q basic so could beef them up w/ ggplot before presenting

# a. Predicted vs actual value line
plot(y.test, pred, xlab = "Actual price", ylab = "Predicted price",
     main = "KNN: predicted vs actual", pch = 16, col = rgb(0, 0, 0, 0.3))
abline(0, 1, col = "red", lwd = 2)

#b. RMSE vs Chosen value of K for bias variance trade off
plot(k_vals, rmse_k, type = "b", xlab = "k", ylab = "RMSE", main = "Error by k")
points(k_vals[which.min(rmse_k)], min(rmse_k), col = "red", pch = 19, cex = 1.5)


#c. Residual histogram (are errors centred on zero, or skewed?)
resid <- y.test - pred
hist(resid, breaks = 50, main = "Residuals", xlab = "Actual - predicted")

#d. Summary table of metrics
data.frame(
  RMSE     = rmse,
  MAE      = mean(abs(resid)),
  Baseline = sd(y.test),
  R2       = 1 - sum(resid^2) / sum((y.test - mean(y.test))^2)
)
