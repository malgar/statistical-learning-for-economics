# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# Classification: KNN, logistic regression and LDA
# Course: Superior Statistics - Introduction to Statistical Learning
# Author: Miguel Alvarez (miguel.alvarez@urjc.es)
#
# Case: a French car insurer (one year, 2017). Will a new customer make a claim?
# Two predictors only (vehicle age and vehicle value), so every model can be
# drawn and explained.
#

# 0. Libraries & Functions ----------------------------------------------------
# class, MASS and nnet come with every R installation. pROC must be installed once.
library(class)    # knn()
library(MASS)     # lda()
library(nnet)     # multinom(), logistic regression with 3+ classes
library(ggplot2)
library(dplyr)

# Function for frequency bar plots for categorical classes
plot_categories <- function(variable) {
  
  df <- mi %>%
    count(.data[[variable]]) %>%
    mutate(
      percentage = 100 * n / sum(n),
      label = paste0(n, " (", round(percentage, 1), "%)")
    )
  
  ggplot(df, aes(x = reorder(.data[[variable]], -n), y = n)) +
    geom_col(fill = "#4472C4", width = 0.7) +
    geom_text(aes(label = label), vjust = -0.5, size = 4) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(
      title = paste("Distribution of", variable),
      x = variable,
      y = "Frequency"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank()
    )
}

# Function for nice histograms
plot_histogram <- function(variable, bins = 30) {
  
  x <- mi[[variable]]
  x <- x[!is.na(x)]
  
  # Summary statistics
  avg <- mean(x)
  med <- median(x)
  std <- sd(x)
  q1  <- quantile(x, 0.25)
  q3  <- quantile(x, 0.75)
  
  # Vertical lines
  stats <- data.frame(
    value = c(avg, med, avg - std, avg + std, q1, q3),
    statistic = factor(
      c("Mean", "Median", "Mean - SD", "Mean + SD", "Q1 (25%)", "Q3 (75%)"),
      levels = c("Mean", "Median", "Mean - SD", "Mean + SD",
                 "Q1 (25%)", "Q3 (75%)")
    )
  )
  
  ggplot(data.frame(x = x), aes(x = x)) +
    geom_histogram(
      bins = bins,
      fill = "#4472C4",
      color = "white",
      alpha = 0.75
    ) +
    geom_vline(
      data = stats,
      aes(xintercept = value, color = statistic,
          linetype = statistic),
      linewidth = 0.5
    ) +
    scale_color_manual(values = c(
      "Mean"      = "#D62728",
      "Median"    = "#2CA02C",
      "Mean - SD" = "#FF7F0E",
      "Mean + SD" = "#FF7F0E",
      "Q1 (25%)"  = "#9467BD",
      "Q3 (75%)"  = "#9467BD"
    )) +
    scale_linetype_manual(values = c(
      "Mean"      = "solid",
      "Median"    = "dashed",
      "Mean - SD" = "dotdash",
      "Mean + SD" = "dotdash",
      "Q1 (25%)"  = "dotted",
      "Q3 (75%)"  = "dotted"
    )) +
    labs(
      title = paste("Distribution of", variable),
      x = variable,
      y = "Frequency",
      color = "Statistic",
      linetype = "Statistic"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}

# 1. Load the data + Quick EDA  -----------------------------------------------
mi <- read.csv("data/motor_insurance.csv", stringsAsFactors = TRUE)

## 1.1. Look at the data
dim(mi)   # 99,999 policies: one row per insured vehicle
head(mi)

## 1.2. Decide what a row is: A policy is identified by client AND vehicle
sum(duplicated(mi$client_id))                              # clients with several cars
sum(duplicated(mi[, c("client_id", "vehicle_id")]))        # 0: this pair is the key

## 1.3. Type of every column

sapply(mi, class)
## 1.4. Count missing values
?sapply
sapply(mi, function(x) sum(is.na(x)))

### 1.4.1. Decisions on missing values
#### - Create a binary variable whether there is driver 2
mi$has_driver2 = as.integer(is.na(mi$driver2_age))
#### - Remove driver 2 variables (driver2_age, driber2_sex, licence_years2)
mi = mi[, !names(mi) %in% c("driver2_age", "driver2_sex", "licence_years2")]
head(mi)
#### - Remove rows (client-policy) with missing licence_years or vehicle_value_eur
mi = na.omit(mi)
#### FiNaL CHeCK: No missing values, and only 58 rows removed
sapply(mi, function(x) sum(is.na(x)))
dim(mi)

## 1.13. Create a binary (yes/no) target variable "claim"
mi$claim = as.integer(mi$n_claims > 0)

## 1.7. Categorical descriptive stats
plot_categories("claim")
plot_categories("coverage")
plot_categories("payment_frequency")

## 1.8. Numeric descriptive stats
summary(mi)
plot_histogram("policy_years")
plot_histogram("driver_age")


## 1.11. Relationship of categorical and numeric variables
### We are most interested in the relationship between variables claim and coverage with numeric variables
tapply(mi$vehicle_age, mi$claim, summary)
tapply(mi$vehicle_value_eur, mi$claim, summary)
tapply(mi$licence_year, mi$claim, summary)

tapply(mi$vehicle_age, mi$coverage, summary)
tapply(mi$vehicle_value_eur, mi$coverage, summary)
tapply(mi$licence_year, mi$coverage, summary)


# 1.12. Relationship between categorical variables
?prop.table
prop.table(table(mi$claim, mi$coverage), margin=1)
prop.table(table(mi$coverage, mi$claim), margin=1)

prop.table(table(mi$claim, mi$fuel), margin=1)
prop.table(table(mi$coverage, mi$fuel), margin=1)


# 2. Train-test split --------------------------------------------------------
## iMPoRTaNT: After randomly splitting the data, we need to check that the 
## proportions of claim vs no claim, and coverage types in the train and test
## splits resemble those in the entire data


set.seed(42)
train_index <- sample(1:nrow(mi), size=0.7*nrow(mi))
train <- mi[train_index,]
test <- mi[-train_index,]

prop.table(table(mi$claim))
prop.table(table(train$claim))
prop.table(table(test$claim))

prop.table(table(mi$coverage))
prop.table(table(train$coverage))
prop.table(table(test$coverage))

# 3. Train KNN, Logistic Regression, and LDA classification models

# Predictors: policy_years, vehicle_age, vehicle_value_eur
# Target: claim (0 = no claim, 1 = claim)


predictors <-c("policy_years", "vehicle_age", "vehicle_value_eur")


# A simple function to evaluate predictions on the test set
# Rows = predicted classes; columns = actual classes
show_results <- function(predictions) {
  cm <- table(
    Predicted = factor(predictions, levels = c(0, 1)),
    Actual = factor(test$claim, levels = c(0, 1))
  )
  print(cm)
  
  
  accuracy <- sum(diag(cm)) / sum(cm)
  precision <- cm["1", "1"] / sum(cm["1", ])
  recall <- cm["1", "1"] / sum(cm[, "1"])
  
  
  print(round(c(Accuracy = accuracy, Precision = precision, Recall = recall), 3))
}


# 3.1. K-nearest neighbours (KNN) ---------------------------------------------
# KNN uses distances, so predictors must be on comparable scales.
# Use training-set means and SDs to scale both train and test.
train_x <- scale(train[, predictors])
test_x <- scale(
  test[, predictors],
  center = attr(train_x, "scaled:center"),
  scale = attr(train_x, "scaled:scale")
)


set.seed(42) # Reproducible tie-breaking (if needed)
knn_pred <- knn(train = train_x, test = test_x,
                cl = train$claim, k = 5)
cat("\nKNN (k = 5)\n")
show_results(knn_pred)


# 3.2. Logistic regression --------------------------------------------------
logit_model <- glm(
  claim ~ policy_years + vehicle_age + vehicle_value_eur,
  data = train, family = binomial
)


logit_prob <- predict(logit_model, newdata = test, type = "response")
# IMPORTANT: Here we determine the theshold to determine fi a clustomer will claim
threshold <- 0.5
logit_pred <- ifelse(logit_prob >= threshold, 1, 0)
cat("\nLogistic regression\n")
show_results(logit_pred)


# 3.3. Linear discriminant analysis (LDA) -----------------------------------
lda_model <- lda(
  factor(claim) ~ policy_years + vehicle_age + vehicle_value_eur,
  data = train
)


lda_pred <- predict(lda_model, newdata = test)$class
cat("\nLDA\n")
show_results(lda_pred)



# 4. Predicting coverage (4 classes): LDA vs KNN ------------------------------
# New target: the coverage type the customer buys (Mini, Median1, Median2, Maxi).
# With more than two classes we look at precision and recall for each class,
# and then at their average.
#
# A new target may need new predictors. The level of coverage a customer buys
# depends mostly on the car: few people pay for full cover on an old, cheap car.
# So we use three vehicle variables.

cov_predictors <- c("vehicle_age", "vehicle_value_eur", "engine_cc")

# Baseline: a model that always predicts the most common class
prop.table(table(test$coverage))

# A function to evaluate predictions of a target with several classes
# Rows = predicted classes; columns = actual classes
show_results_multi <- function(predictions) {
  classes <- levels(train$coverage)
  cm <- table(
    Predicted = factor(predictions, levels = classes),
    Actual = factor(test$coverage, levels = classes)
  )
  print(cm)
  
  # By class
  precision <- diag(cm) / rowSums(cm)   # of those predicted as the class, % correct
  recall <- diag(cm) / colSums(cm)      # of those actually in the class, % found
  print(round(rbind(Precision = precision, Recall = recall), 3))
  
  # Global: accuracy, and the average precision and recall across classes
  accuracy <- sum(diag(cm)) / sum(cm)
  print(round(c(Accuracy = accuracy,
                Avg_Precision = mean(precision, na.rm = TRUE),
                Avg_Recall = mean(recall)), 3))
}


# 4.1. LDA -------------------------------------------------------------------
lda_cov <- lda(
  coverage ~ vehicle_age + vehicle_value_eur + engine_cc,
  data = train
)
lda_cov_pred <- predict(lda_cov, newdata = test)$class
cat("\nLDA - coverage\n")
show_results_multi(lda_cov_pred)


# 4.2. KNN -------------------------------------------------------------------
# As in 3.1, scale both sets with the training-set means and SDs.
train_cov_x <- scale(train[, cov_predictors])
test_cov_x <- scale(
  test[, cov_predictors],
  center = attr(train_cov_x, "scaled:center"),
  scale = attr(train_cov_x, "scaled:scale")
)

set.seed(42)
knn_cov_pred <- knn(train = train_cov_x, test = test_cov_x,
                    cl = train$coverage, k = 25)
cat("\nKNN (k = 25) - coverage\n")
show_results_multi(knn_cov_pred)

# Questions:
# - How much better than the baseline is the accuracy of each model?
# - Which classes does each model find well, and which does it miss?
# - How often does LDA predict Median1? Why could that be?
#
# Exercise: fit the same two models with driver variables only
# (bonus_malus, driver_age, licence_years). How do they compare with the
# baseline? What does this tell you about choosing predictors for each target?
