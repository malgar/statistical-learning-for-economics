# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# Superior Statistics · URJC · Miguel Alvarez
# Linear Regression Lab

# 0. Load packages
library(dplyr)
library(readr)

# 1. Load the file
file_path <- "data/burgo_stores_clean.csv"
stores <- read_csv(
  file_path, na = c("", "NA"), trim_ws = FALSE, show_col_types = FALSE,
  col_types = cols(
    .default = col_double(), store_id = col_character(),
    city = col_character(), province = col_character(), region = col_character(),
    city_type = col_character(), location_type = col_character()
  )
)

# Watch out! The clean version contains 18 new columns
dim(stores)
head(stores)
sum(is.na(stores))

# Group variables by type
numeric_names <- names(select(stores, where(is.numeric)))
label_names <- names(select(stores, where(is.character)))
binary_names <- c("has_drive_thru", "has_terrace", "has_delivery",
                  "is_franchise", "profitable")
categorical_names <- c(setdiff(label_names, "store_id"), binary_names)

# 2. First linear regression model
?lm
## Train the model
fit <- lm(annual_sales ~ footfall_daily + food_spend + n_competitors_1500, 
          data=stores)
## Evaluate coefficients
summary(fit)

## RMSE
pred <- predict(fit, stores)
sqrt(mean((stores$annual_sales - pred)^2))

# 3. Train a linear regression model with 3, 6, 9, and ALL *numeric* predictors. 
# Evaluate coefficients and performance (R2 and RMSE)
## Hint: Use dput(numeric_names)



# 4.Include 1 categorical predictor to the best performing model in step 3.
# Evaluate coefficients and performance (R2 and RMSE)


# 5. Randomly split the data into train (70%) and test (30%) with seed 42.
# Train a linear regression model *on the training set* with the 3, 6, 9, ALL
# predictors used in step 3.
# Evaluate coefficients (training) and performance (test).
# Are the conclusions the same as in step 3? Why?





