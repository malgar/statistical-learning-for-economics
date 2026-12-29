# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# Resampling: train-test split, LOOCV and k-fold cross-validation
# Course: Superior Statistics - Introduction to Statistical Learning
# Author: Miguel Alvarez (miguel.alvarez@urjc.es)
#
# Case: BURGO, a chain of 500 fast-food stores. We predict the annual sales of
# a store (in logs) with a linear regression that uses many predictors.
#
# The question of this lab: how well will the model predict stores it has
# never seen? The training data alone gives a number that is too optimistic.
# Cross-validation gives a better estimate, using only the training data.
#


# 0. Your seed ----------------------------------------------------------------
# Write your own number here (for example, the last 4 digits of your student ID).
# Everyone gets a different split and different results.
# Use the same number all through the lab.
my_seed <- 2026


# 1. Load the data ------------------------------------------------------------
burgo <- read.csv("data/burgo_stores_clean.csv")
dim(burgo)   # 500 stores

## 1.1. Target: log of annual sales (as in Unit 3)
burgo$log_sales <- log(burgo$annual_sales)

## 1.2. Predictors: every numeric store and area variable, except
##  - identifiers, names and coordinates
##  - the sales results themselves (sales, transactions, ticket, costs, profitable)
##  - n_employees: stores hire staff because they sell more, not the other way round
##  - the copies of columns ending in _log or _imputed
drop <- c("store_id", "city", "province", "region", "lat", "lon",
          "city_type", "location_type", "opening_year", "store_age_years", "area_m2", "n_seats", "n_employees", "rent_month", "cogs_pct",
          "annual_sales", "n_transactions", "avg_ticket", "operating_cost",
          "profitable", "n_employees")
keep <- !(names(burgo) %in% drop) & !grepl("_log$|_imputed$", names(burgo))
stores <- burgo[, keep]
ncol(stores) - 1   
names(stores)

## 1.3. A function for the mean squared error
mse <- function(actual, predicted) mean((actual - predicted)^2)


# 2. One train-test split ----------------------------------------------------
# Imagine BURGO had only 150 stores to learn from. We train on 150 stores
# and keep the other 350 as new stores the model has never seen.
set.seed(my_seed)
train_index <- sample(1:nrow(stores), size = 150)
train <- stores[train_index, ]
test  <- stores[-train_index, ]

## 2.1. Fit the model on the training stores. "log_sales ~ ." uses every
## other column as a predictor.
model <- lm(log_sales ~ ., data = train)

## 2.2. Error on the training stores and on the test stores
train_mse <- mse(train$log_sales, predict(model, train))
test_mse  <- mse(test$log_sales,  predict(model, test))
round(c(train_MSE = train_mse, test_MSE = test_mse), 4)

## 2.3. The same comparison with R2
r2 <- function(actual, predicted) 1 - sum((actual - predicted)^2) /
                                      sum((actual - mean(actual))^2)
round(c(train_R2 = r2(train$log_sales, predict(model, train)),
        test_R2  = r2(test$log_sales,  predict(model, test))), 3)

# The model looks much better on the stores it was trained on.


# 3. Cross-validation by hand -------------------------------------------------
# Idea: repeat the train-test split INSIDE the training data.
#  1. Cut the training stores into k groups (folds).
#  2. Fit the model on k-1 folds and compute the error on the fold left out.
#  3. Repeat until every fold has been left out once.
#  4. The cross-validation error is the average of the k errors.

cv_mse <- function(data, k) {
  # Give every store a fold number from 1 to k, at random
  folds <- sample(rep(1:k, length.out = nrow(data)))
  fold_errors <- numeric(k)
  for (j in 1:k) {
    fit <- lm(log_sales ~ ., data = data[folds != j, ])          # fit without fold j
    fold_errors[j] <- mse(data$log_sales[folds == j],
                          predict(fit, data[folds == j, ]))      # error on fold j
  }
  list(fold_errors = fold_errors, cv_error = mean(fold_errors))
}


# 4. 5-fold and 10-fold cross-validation --------------------------------------
## 4.1. 5 folds
set.seed(my_seed)
folds_check <- sample(rep(1:5, length.out = nrow(train)))
table(folds_check)               # 30 stores in each fold

set.seed(my_seed)
cv5 <- cv_mse(train, k = 5)
round(cv5$fold_errors, 4)        # one error per fold
round(cv5$cv_error, 4)           # their average

## 4.2. 10 folds
set.seed(my_seed)
cv10 <- cv_mse(train, k = 10)
round(cv10$fold_errors, 4)
round(cv10$cv_error, 4)


# 5. Leave-one-out cross-validation (LOOCV) -----------------------------------
# LOOCV is k-fold with k = number of stores: each fold is a single store.
loocv <- cv_mse(train, k = nrow(train))
round(loocv$cv_error, 4)


# 6. Compare all the estimates ------------------------------------------------
results <- c(
  Training = train_mse,
  CV_5fold = cv5$cv_error,
  CV_10fold = cv10$cv_error,
  LOOCV = loocv$cv_error,
  Test = test_mse
)
round(results, 4)

barplot(results, col = c("grey70", "#4472C4", "#4472C4", "#4472C4", "#D62728"),
        ylab = "MSE (log sales)", main = "Error estimates vs the real test error")
abline(h = test_mse, lty = 2, col = "#D62728")


# 7. Questions ---------------------------------------------------------------
# Answer with YOUR numbers (your seed).
#
# Q1. Why can't we use variable store_age_years as predictor?
#
# Q2. Why do we need a train-test split when training a predictive model? What percentage of 
#     data is used for training and testing in this script?
#
# Q3. Write your training and test MSE and R2. Which one is better?
#     Why should we expect the model to do better on the training stores?
#
# Q4. In section 4.1, look at the five fold errors. What are these errors (on what data split are they calculated)?
#     How different are they? Why is the average of the five more reliable than any single one?
#
# Q5. Given the train-test split in this script, how many stores per fold are used in 
#     5-fold, 10-fold, and leave-one-out cross-validation?
#
# Q6. Which is closer to the test MSE: the training MSE or the cross-validation
#     errors? Why is this expected?
#
# Q7. Write your 5-fold, 10-fold, and leave-one-out CV errors. Which one would you say 
#     is more reliable for estimating the error the preditive model will have in the future? Why?
#
# Q8. BURGO's manager asks: "How much error should I expect when I use this
#     model for a store we have not opened yet?" Which number would you give? Why?
