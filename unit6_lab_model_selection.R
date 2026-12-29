# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# Unit 6 lab: choosing a classifier and its predictors
# Course: Superior Statistics - Introduction to Statistical Learning
# Author: Miguel Alvarez (miguel.alvarez@urjc.es)
#
# Case: a French motor insurer is thinking of hiring us. Before they decide,
# they want to see how we work, so they have shared a small sample of their
# policy database: 200 policies.
#
# Their question: which customers buy less than full cover?
# Every policy has one of four cover levels: Mini, Median1, Median2 or Maxi
# (full cover). If we can tell which customers will not buy Maxi, the insurer
# knows whom to offer an upgrade.
#
# Our job: decide which technique (logistic regression, LDA or KNN) and which
# predictors to use, say how well the model will work on new customers, and
# defend that choice.
#


# 0. Setup ----------------------------------------------------------------------
library(MASS)    # lda()
library(class)   # knn(), knn.cv()

my_seed <- 15    # the seed used in class


# 1. The data the prospect shared ------------------------------------------------
policies <- read.csv("data/motor_insurance.csv", stringsAsFactors = TRUE)

## 1.1. Target: "Yes" if the customer bought less than full cover
policies$partial_cover <- factor(ifelse(policies$coverage == "Maxi", "No", "Yes"),
                                 levels = c("No", "Yes"))

## 1.2. A weight of 0 kg means "not recorded" (see the data dictionary)
policies$vehicle_weight_kg[policies$vehicle_weight_kg == 0] <- NA

## 1.3. Categorical variables as 0/1 columns. Some levels are very rare
## (Hybrid fuel, AllTrips use), so we group them. pay_as_you_drive (4% of
## policies) is left out: in 200 policies it would appear about 8 times.
policies$diesel        <- as.numeric(policies$fuel == "Diesel")
policies$commercial    <- as.numeric(policies$vehicle_type == "Commercial")
policies$male          <- as.numeric(policies$driver_sex == "M")
policies$second_driver <- as.numeric(policies$has_second_driver == "Yes")
policies$retired_use   <- as.numeric(policies$vehicle_use == "Retired")
policies$pro_use       <- as.numeric(policies$vehicle_use %in% c("Professional", "AllTrips"))
policies$pays_monthly  <- as.numeric(policies$payment_frequency == "Monthly")
policies$pays_yearly   <- as.numeric(policies$payment_frequency == "Yearly")

## 1.4. The candidate predictors: everything the insurer knows when it sells
## the policy. Not the claims (they happen after the sale) and not the make
## (101 brands for 200 policies).
candidates <- c("bonus_malus", "policy_years", "years_since_change",
                "driver_age", "licence_years", "vehicle_age",
                "engine_cc", "engine_power_hp", "max_speed_kmh",
                "vehicle_value_eur", "vehicle_weight_kg",
                "diesel", "commercial", "male", "second_driver",
                "retired_use", "pro_use", "pays_monthly", "pays_yearly")
length(candidates)   # It should be 19

## 1.5. The prospect's sample: 200 policies with no missing values
policies <- na.omit(policies[, c("partial_cover", candidates)])
set.seed(my_seed)
pilot <- policies[sample(1:nrow(policies), 200), ]
table(pilot$partial_cover)
mean(pilot$partial_cover == "Yes")   # 0.38 in this sample (0.355 in the full portfolio)
# Predicting "No" for everyone would already get 62% right. That is the bar to beat.


# 2. A first look ------------------------------------------------------------------
# We already know this kind of data from Unit 4, so we only check how each
# predictor differs between the two groups.

## 2.1. Numeric predictors: boxplots by group
numeric_vars <- candidates[1:11]
par(mfrow = c(3, 4))
for (v in numeric_vars) boxplot(pilot[[v]] ~ pilot$partial_cover, main = v,
                                xlab = "partial cover", ylab = "")
par(mfrow = c(1, 1))

## 2.2. 0/1 predictors: share of policies with a 1, in each group
binary_vars <- candidates[12:19]
round(sapply(binary_vars, function(v) tapply(pilot[[v]], pilot$partial_cover, mean)), 2)

# Which predictors look different between the two groups? Which look the same?


# 3. Train-test split --------------------------------------------------------------
# We keep 50 policies aside and do not touch them until the very end.
set.seed(my_seed)
train_index <- sample(1:200, 150)
train <- pilot[train_index, ]
test  <- pilot[-train_index, ]

## 3.1. Standardise with the training means and SDs (KNN needs it; for
## logistic regression and LDA it changes nothing)
mu  <- colMeans(train[, candidates])
sdv <- apply(train[, candidates], 2, sd)
train[, candidates] <- scale(train[, candidates], mu, sdv)
test[, candidates]  <- scale(test[, candidates], mu, sdv)


# 4. Tools ---------------------------------------------------------------------------

## 4.1. Accuracy, precision and recall, with "Yes" as the class we want to find
measures <- function(pred, actual) {
  tp <- sum(pred == "Yes" & actual == "Yes")
  c(accuracy  = mean(pred == actual),
    precision = ifelse(sum(pred == "Yes") > 0, tp / sum(pred == "Yes"), 0),
    recall    = tp / sum(actual == "Yes"))
}

## 4.2. Fit a technique on fit_data with some predictors (vars) and predict
## the classes of new_data. For KNN, the number of neighbours K is chosen in
## section 5.

fit_predict <- function(technique, fit_data, new_data, vars) {
  if (technique == "logistic") {
    fit  <- suppressWarnings(glm(reformulate(vars, "partial_cover"),
                                 data = fit_data, family = binomial))
    prob <- predict(fit, new_data, type = "response")
    return(ifelse(prob > 0.5, "Yes", "No"))
  }
  if (technique == "LDA") {
    fit <- lda(reformulate(vars, "partial_cover"), data = fit_data)
    return(as.character(predict(fit, new_data)$class))
  }
  if (technique == "KNN") {
    return(as.character(knn(fit_data[, vars, drop = FALSE], new_data[, vars, drop = FALSE],
                            fit_data$partial_cover, k = K)))
  }
}

## 4.3. Training accuracy. For KNN we use knn.cv(), which leaves each policy
## out when it looks for its neighbours; otherwise every policy would count
## itself as one of its own neighbours. If a model cannot be fitted (LDA fails
## when a 0/1 predictor has the same mean in both groups), its accuracy is 0,
## so forward selection never picks it.
train_accuracy <- function(technique, data, vars) {
  if (technique == "KNN") {
    pred <- knn.cv(data[, vars, drop = FALSE], data$partial_cover, k = K)
  } else {
    pred <- tryCatch(fit_predict(technique, data, data, vars), error = function(e) NA)
  }
  ifelse(is.na(mean(pred == data$partial_cover)), 0, mean(pred == data$partial_cover))
}

## 4.4. Forward stepwise selection: start with no predictors and, at each step,
## add the one that gives the highest training accuracy. Returns the
## predictors in the order they were added.
forward_order <- function(technique, data) {
  chosen <- c()
  while (length(chosen) < length(candidates)) {
    left   <- setdiff(candidates, chosen)
    acc    <- sapply(left, function(v) train_accuracy(technique, data, c(chosen, v)))
    chosen <- c(chosen, left[which.max(acc)])
  }
  chosen
}

## 4.5. Five folds, the same ones for every technique
set.seed(my_seed)
folds <- sample(rep(1:5, length = nrow(train)))
table(folds)


# 5. KNN: choose K once, with all the predictors ------------------------------------
Ks <- c(1, 3, 5, 7, 9, 11, 13, 15, 21, 31, 51)
cv_by_K <- sapply(Ks, function(k) {
  pred <- rep(NA, nrow(train))
  for (f in 1:5) {
    pred[folds == f] <- as.character(knn(train[folds != f, candidates], train[folds == f, candidates],
                                         train$partial_cover[folds != f], k = k))
  }
  mean(pred == train$partial_cover)
})
names(cv_by_K) <- Ks

plot(Ks, cv_by_K, type = "b", pch = 19, log = "x",
     xlab = "K (number of neighbours, log scale)", ylab = "CV accuracy (mean of 5 folds)",
     main = "KNN: choosing K")
abline(h = mean(train$partial_cover == "No"), lty = 2, col = "grey") # predict "No" for everyone
abline(v = Ks[which.max(cv_by_K)], lty = 2, col = "red") # the K we keep

round(cv_by_K, 3)
K <- Ks[which.max(cv_by_K)]   # the K with the highest CV accuracy
K


# 6. Cross-validation: how many predictors? -------------------------------------------
# For each fold:
#   1. run forward selection on the other four folds only,
#   2. for each number of predictors (1 to 19), fit the model with the first
#      predictors of that order and measure it on the left-out fold.
# The selection must happen inside each fold. If we chose the predictors with
# all 150 policies first, the left-out fold would have helped choose them,
# and the CV results would look better than they really are.

cv_results <- data.frame()
for (technique in c("logistic", "LDA", "KNN")) {
  for (f in 1:5) {
    fit_data <- train[folds != f, ]
    held_out <- train[folds == f, ]
    order_f  <- forward_order(technique, fit_data)
    for (size in 1:length(candidates)) {
      pred <- fit_predict(technique, fit_data, held_out, order_f[1:size])
      cv_results <- rbind(cv_results,
                          data.frame(technique, fold = f, size,
                                     t(measures(pred, held_out$partial_cover))))
    }
  }
}
head(cv_results)

## 6.1. The five folds summarised: mean, median, minimum and maximum
summary_stats <- function(x) round(c(mean = mean(x), median = median(x),
                                     min = min(x), max = max(x)), 3)
for (technique in c("logistic", "LDA", "KNN")) {
  cat("\n=====", technique, "=====\n")
  r <- cv_results[cv_results$technique == technique, ]
  for (m in c("accuracy", "precision", "recall")) {
    cat("\n", m, "\n")
    print(t(sapply(split(r[[m]], r$size), summary_stats)))
  }
}

## 6.2. Mean CV accuracy by number of predictors, for the three techniques
cv_mean <- aggregate(cbind(accuracy, precision, recall) ~ technique + size,
                     data = cv_results, FUN = mean)
plot(NULL, xlim = c(1, 19), ylim = c(0.6, 0.95), xlab = "number of predictors",
     ylab = "CV accuracy (mean of 5 folds)")
cols <- c(logistic = "black", LDA = "blue", KNN = "red")
for (technique in names(cols)) {
  r <- cv_mean[cv_mean$technique == technique, ]
  lines(r$size, r$accuracy, type = "b", pch = 19, col = cols[technique])
}
abline(h = mean(train$partial_cover == "No"), lty = 2, col = "grey")   # predict "No" for everyone
legend("bottomright", names(cols), col = cols, lty = 1, pch = 19)

## 6.3. The number of predictors with the highest mean CV accuracy
best_size <- sapply(c("logistic", "LDA", "KNN"), function(technique) {
  r <- cv_mean[cv_mean$technique == technique, ]
  r$size[which.max(r$accuracy)]
})
best_size
cv_mean[paste(cv_mean$technique, cv_mean$size) %in% paste(names(best_size), best_size), ]


# 7. Training accuracy keeps rising, CV accuracy does not ------------------------------
# Forward selection on all 150 training policies, and the training accuracy
# of each model along the way.
final_order <- list()
train_curve <- data.frame()
for (technique in c("logistic", "LDA", "KNN")) {
  final_order[[technique]] <- forward_order(technique, train)
  for (size in 1:length(candidates)) {
    acc <- train_accuracy(technique, train, final_order[[technique]][1:size])
    train_curve <- rbind(train_curve, data.frame(technique, size, train_accuracy = acc))
  }
}

for (technique in c("logistic", "LDA", "KNN")) {
  tr <- train_curve[train_curve$technique == technique, ]
  cv <- cv_mean[cv_mean$technique == technique, ]
  plot(tr$size, tr$train_accuracy, type = "b", pch = 19, ylim = c(0.6, 1),
       xlab = "number of predictors", ylab = "accuracy", main = technique)
  lines(cv$size, cv$accuracy, type = "b", pch = 19, col = "red")
  abline(v = best_size[technique], lty = 2)
  legend("bottomright", c("training", "cross-validation"), col = c("black", "red"),
         lty = 1, pch = 19)
}


# 8. The final models -----------------------------------------------------------------
# Cross-validation told us HOW MANY predictors. WHICH ones comes from forward
# selection on all 150 training policies (section 7).
final_vars <- lapply(names(best_size), function(t) final_order[[t]][1:best_size[t]])
names(final_vars) <- names(best_size)
final_vars

# Which technique do we choose? Look at the CV results at the chosen size
# (section 6.3), not at the test set. Then, and only then, test once.


# 9. Test once -------------------------------------------------------------------------
test_results <- t(sapply(names(final_vars), function(t)
  measures(fit_predict(t, train, test, final_vars[[t]]), test$partial_cover)))
all_19 <- t(sapply(names(final_vars), function(t)
  measures(fit_predict(t, train, test, candidates), test$partial_cover)))
round(test_results, 3)   # chosen predictors
round(all_19, 3)         # all 19 predictors
# Only 50 test policies: one policy more or less right moves accuracy by 0.02.


# 10. We got the contract: the full portfolio -------------------------------------------
# The insurer hired us and sent the whole database. Same question, about
# 99,000 policies instead of 200. Does adding predictors still hurt?
# (KNN is too slow on this many policies, so we use logistic regression and
# the order of predictors chosen in the pilot.)
set.seed(my_seed)
full_index <- sample(1:nrow(policies), round(0.7 * nrow(policies)))
full_train <- policies[full_index, ]
full_test  <- policies[-full_index, ]

full_curve <- data.frame()
for (size in 1:length(candidates)) {
  vars <- final_order[["logistic"]][1:size]
  full_curve <- rbind(full_curve, data.frame(
    size,
    train_accuracy = mean(fit_predict("logistic", full_train, full_train, vars) == full_train$partial_cover),
    test_accuracy  = mean(fit_predict("logistic", full_train, full_test,  vars) == full_test$partial_cover)))
}
round(full_curve, 3)

plot(full_curve$size, full_curve$train_accuracy, type = "b", pch = 19, ylim = c(0.6, 1),
     xlab = "number of predictors", ylab = "accuracy", main = "Full portfolio, logistic")
lines(full_curve$size, full_curve$test_accuracy, type = "b", pch = 19, col = "red")
legend("bottomright", c("training", "test"), col = c("black", "red"), lty = 1, pch = 19)

# With 200 policies, extra predictors made the model worse on new customers.
# With 99,000 they no longer hurt, but they barely help either. So why would we
# still present the small model?
