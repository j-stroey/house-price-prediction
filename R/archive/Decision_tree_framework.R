#Note: I have no idea if this code works cos my R studio kept crashing lol so maybe one of you
# can test and debug it if necessary

#0 pt a. Set up
devtools::install_github("paezha/idealista18")
pak::pak("paezha/idealista18")
library(tidyverse)
library(sf)
library(idealista18)
library(leaflet)
library(jsonlite)

set.seed(123)
d1 <- as.data.frame(Barcelona_Sale)


#. Data frame set up
d_small <- d1
d_small <- d_small[, -((ncol(d_small) - 29):ncol(d_small))]


#Steps of Building a tree as per the textbook


# 1. Use recursive binary splitting to grow a large tree on the training
# data, stopping only when each terminal node has fewer than some
# minimum number of observations.

# 2. Apply cost complexity pruning to the large tree in order to obtain a
# sequence of best subtrees, as a function of α.

# 3. Use K-fold cross-validation to choose α. That is, divide the training
# observations into K folds. For each k =1,...,K:
#   (a) Repeat Steps 1 and 2 on all but the kth fold of the training data.
# (b) Evaluate the mean squared prediction error on the data in the
# left-out kth fold, as a function of α.
# Average the results for each value of α, and pick α to minimize the
# average error.

# 4. Return the subtree from Step 2 that corresponds to the chosen value
# of α.

#0 pt b. Creating test and training data
if( !require(rpart)) {install.packages('rpart')}
if( !require(rpart.plot)) {install.packages('rpart.plot')}
set.seed(123)
n <- nrow(d_small)
train.idx <- sample(n, size = round(0.7 * n))   # 70% training/test split rather than arbitrary 40k rows

train.ds <- d_small[train.idx, ]
test.ds  <- d_small[-train.idx, ]

#nrow(train.ds); nrow(test.ds)   # sanity check

#1. Growing large tree w/ recursive binary splitting
library(rpart) # already loaded above but just in case
library(rpart.plot)

big.tree <- rpart(PRICE ~ ., data = train.ds, method = "anova",
                  control = rpart.control(minsplit = 20, cp = 0))
#Explanation:
#method = "anova" means regression tree rather than calssification
#This is good bec price is obvs a number

#cp = 0 removes the complexity penalty so the tree grows as large as the other rules allow.

#minsplit (and minbucket) control the minimum observations for a split or terminal node, matching the textbook’s 
#“stopping only when each terminal node has fewer than some minimum number of observations.”


#2. Cost complexity pruning to get a sequence of subtrees as a function of α

# This happens automatically inside the same rpart() call. When the large tree is grown, rpart 
# also computes the whole sequence of best subtrees, one for each value of the complexity parameter cp 
# (the textbook’s α, rescaled by the error of the root node). You can see that sequence here:

printcp(big.tree)

#3: K-fold cross-validation to choose α
# Also done inside the rpart() call, controlled by xval in rpart.control() (default xval = 10, i.e. K = 10). 
# For each fold, rpart repeats steps 1 and 2 on the other nine folds, then measures the error on 
# the held-out fold, for every cp value. The averaged result is the xerror column of the cp table.


plotcp(big.tree)    # visualises cross-validated error against cp
# shows the averaged CV error for each α.

best.cp <- big.tree$cptable[which.min(big.tree$cptable[, "xerror"]), "CP"]
# picks the α that minimises the average cross-validated error


#4. Return the subtree corresponding to the chosen α
pruned.tree <- prune(big.tree, cp = best.cp)

#5. Visualising the pruned tree
rpart.plot(pruned.tree)                                 

#6. Test on test data
pred <- predict(pruned.tree, newdata = test.ds)

#7. Test RMSE
sqrt(mean((pred - test.ds$price)^2, na.rm = TRUE))



