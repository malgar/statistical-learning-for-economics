# Unit 6 take-home: find the mistakes
# Course: Superior Statistics - Introduction to Statistical Learning
# Author: Miguel Alvarez (miguel.alvarez@urjc.es)
#
# Case: BURGO wants a model to predict the annual sales of a new store before
# it opens. A colleague wrote this script. It compares three ways of keeping
# the model simple: forward stepwise selection, ridge regression and the lasso.
# The script runs without errors, and your colleague is happy with the results.
#
# THIS SCRIPT CONTAINS 5 MISTAKES. Some are in the code, some are in the
# conclusions and/or observations written in the comments.
#
# Your task. For each mistake:
#   1. Where it is (section and line).
#   2. What is wrong.
#   3. Why it is a mistake, and what in the output or in the plots shows it.
# You do not need to correct the code, but running parts of it again with a
# change is often the best way to prove a mistake.
# Hand in an R script with your answers as comments.
#
# AI may be used to explain conceptrs or verify specific parts of the script
# but not to outsource all the work.


# 0. Libraries ----------------------------------------------------------------
# install.packages(c("leaps", "glmnet"))     # once
library(leaps)    # regsubsets()
library(glmnet)   # glmnet(), cv.glmnet()


# 1. Data -----------------------------------------------------------------------
burgo <- read.csv("data/burgo_stores_clean.csv")
burgo$log_sales     <- log(burgo$annual_sales)
burgo$city_type     <- factor(burgo$city_type)
burgo$location_type <- factor(burgo$location_type)

## 1.1. Candidate predictors: everything we know about the store and its area
candidates <- c("dist_center_km", "area_m2", "n_seats", "n_employees", "rent_month",
                "has_drive_thru", "has_terrace", "has_delivery", "is_franchise",
                "pop_1000", "income", "food_spend", "n_pois_1000", "n_fast_food_1000",
                "n_competitors_1500", "top3_mean_dist", "footfall_daily",
                "n_offices_500", "n_schools_1000", "transit_stops_500", "tourist_index",
                "p_00_14", "p_15_24", "p_25_44", "p_45_64", "pct_university",
                "unemployment_rate", "pct_single_hh", "n_pharmacies_1000",
                "n_bank_branches_1000", "pct_green_space", "avg_building_year",
                "air_quality_index", "city_type", "location_type")
f_all <- reformulate(candidates, response = "log_sales")

## 1.2. Train-test random split: 350 (70%) for training and 150 (30%) for testing
set.seed(2026)
train_index <- sample(1:nrow(burgo), 350)
train <- burgo[train_index, ]
test  <- burgo[-train_index, ]

## 1.3. Test R2: how much better the model predicts the test stores than a
## model that predicts the training mean for every store (0 = no better, 1 = perfect)
test_r2 <- function(pred) {
  1 - mean((test$log_sales - pred)^2) / mean((test$log_sales - mean(train$log_sales))^2)
}


# 2. Forward stepwise selection ----------------------------------------------------
## 2.1. We start by checking what predictors get selected with forward selection using the training dataset.
## We don't run best subset selection because it is computationally expensive with 40 candidate predictors.
## We don't run backward subset selection because the result we will obtain is the same as with forward when using cross-validation (CV).
## We can see that n_employees is the first variable to be selected, followed by n_pois_1000, and food_spend
n_pred <- ncol(model.matrix(f_all, train)) - 1   # 40 columns once the factors become 0/1 columns
fwd <- regsubsets(f_all, data = train, nvmax = n_pred, method = "forward")
summary(fwd)$which[1:10, ]       # this tells us what predictors were selected at each step

## 2.1. regsubsets() has no predict() function, so we implement it ourselves
predict.regsubsets <- function(object, newdata, id, ...) {
  form  <- eval(object$call[[2]])
  mat   <- model.matrix(form, newdata)
  coefi <- coef(object, id = id)
  mat[, names(coefi)] %*% coefi
}

## 2.2. We run 10-fold cross validation on the training split and calculate the MSE
## on every fold and for each forward selection iteration, as well as the mean MSE for
## every iteration
k <- 10
set.seed(2026)
folds <- sample(rep(1:k, length = nrow(train)))
cv_errors <- matrix(NA, k, n_pred)
for (j in 1:k) {
  fit_j <- regsubsets(f_all, data = train[folds != j, ], nvmax = n_pred, method = "forward")
  for (i in 1:n_pred) {
    pred <- predict(fit_j, train[folds == j, ], id = i)
    cv_errors[j, i] <- mean((train$log_sales[folds == j] - pred)^2)
  }
}
mean_cv_errors <- apply(cv_errors, 2, mean)
mean_cv_errors

## 2.3. Number of predictors: the model with the lowest error
## In order to select the number of predictors to keep we use the minimum MSE
## obtained when using the whole training data
## Best option with forward selection is to keep all predictors
best_size <- which.min(summary(fwd)$rss)
best_size

## The following plot compares the training errors with the mean CV errors and
## highlights why all predictors are selected.
train_errors <- summary(fwd)$rss / nrow(train)

plot(mean_cv_errors, type = "b", pch = 1, col = "black",
     ylim = range(c(mean_cv_errors, train_errors)),
     xlab = "number of predictors", ylab = "MSE")
lines(train_errors, type = "b", pch = 2, col = "blue")
points(best_size, train_errors[best_size], col = "red", cex = 2, pch = 20)
legend("topright",
       legend = c("CV error (10 folds)", "training error", "chosen size (training minimum)"),
       col = c("black", "blue", "red"), pch = c(1, 2, 20), lty = c(1, 1, NA))

## 2.4. The final model, fitted on all 350 training stores, and its test R2
## These are the coefficients of the best linear regression model under forward selection
## We can observe:
##   - Predictors with a positive effect on sales: income, population density, food spend, tourism, etc.
##   - Predictors with a negative effect on sales: number of competitors, unemployment rate, etc.
coef(fwd, best_size)
r2_forward <- test_r2(predict(fwd, test, id = best_size))
r2_forward


# 3. Ridge regression -------------------------------------------------------------
## We now run Ridge regression to shrink the coefficients of the least important predictors
## We use cross-validation to determine the regularization term (lambda)
x_train <- model.matrix(f_all, train)[, -1]
x_test  <- model.matrix(f_all, test)[, -1]
y_train <- train$log_sales

set.seed(2026)
cv_ridge <- cv.glmnet(x_train, y_train, alpha = 0)

## 3.1. Optimal lambda
## Looking at the CV errors by lambda value, we should take the largest lambda
## This makes sense because the largest lambda shrinks the coefficients the most, which is the safest choice against overfitting

plot(cv_ridge, sign.lambda = 1)

## We manually extract the maximum lambda
best_lambda_ridge <- max(cv_ridge$lambda)
best_lambda_ridge

## Include a vertical line in the plot to visualise it
abline(v = log(best_lambda_ridge), col = "red", lwd = 2)

## And calculate the R2 of this model, compared to the one obtained with forward selection
## Interestingly, we get an R2 of 0 with Ridge, which probably means this is not the best technique for this problem
r2_ridge <- test_r2(predict(cv_ridge, s = best_lambda_ridge, newx = x_test))
cat(sprintf("Forward selection R2: %.2f - Ridge R2: %.2f\n", r2_forward, r2_ridge))

## 3.2. Coefficient paths. 
## Here we check how coefficients shrink as lambda increases
ridge_fit <- glmnet(x_train, y_train, alpha = 0)
plot(ridge_fit, xvar = "lambda", sign.lambda = 1)
# As lambda grows, ridge shrinks the coefficients towards zero


# 4. The lasso -------------------------------------------------------------------
## Next, we compare forward selection and ridge with LASSO. We use cross-validation.
## In this case, we decide not to standardise predictors (standardize = FALSE) to favour those
## measured in larger unis (income, footfall, etc. vs percentages and binary variables)
set.seed(2026)
cv_lasso <- cv.glmnet(x_train, y_train, alpha = 1, standardize = FALSE)
plot(cv_lasso, sign.lambda = 1)

best_lambda_lasso <- cv_lasso$lambda.1se
r2_lasso <- test_r2(predict(cv_lasso, s = best_lambda_lasso, newx = x_test))
r2_lasso

lasso_coef <- coef(cv_lasso, s = best_lambda_lasso)
lasso_coef
sum(lasso_coef[-1] != 0)        # number of predictors the lasso keeps

lasso_fit <- glmnet(x_train, y_train, alpha = 1, standardize = FALSE)
plot(lasso_fit, xvar = "lambda", sign.lambda = 1)

# The best lambda is 3.13 for which 8 predictors get selected, being the area of the store and the 
# average food spending of the demographics around the store the two strongest predictors.
# All selected predictors have a positive effect on sales.


# 5. Conclusion ---------------------------------------------------------------------
round(c(forward = r2_forward, ridge = r2_ridge, lasso = r2_lasso), 3)
# These are the R2 obtained on the test set. Hence, these are the R2 we should share with 
# BURGO management.
# We can commit with BURGO to deliver a predictive model with an R2 of 0.879 using
# a linear regression model with 40 predictors.

# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

