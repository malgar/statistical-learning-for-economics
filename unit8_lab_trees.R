# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# Tree-based methods: a short lab
# Course: Superior Statistics - Introduction to Statistical Learning
# Author: Miguel Alvarez (miguel.alvarez@urjc.es)
#
# Case: BURGO, a chain of 500 fast-food stores. Before opening a store, BURGO
# wants to predict two things:
#   - regression:     its operating margin = (sales - operating cost) / sales
#   - classification: whether the store will make a loss (1) or not (0)
#
# For each problem we fit four models: a decision tree, bagging, a random
# forest and boosting. Each model has a few parameters at the top of its
# block. Change them, run the block again and see what happens to the result.
#
# All models are trained on 350 stores and evaluated on the other 150.
# We use those 150 stores to compare settings, so they work as a VALIDATION
# set. In a real project you would choose the settings with cross-validation
# and keep a separate test set for the very end (Units 5 and 6).


# 0. Your seed ----------------------------------------------------------------
# Write your own number here (for example, the last 4 digits of your student ID).
my_seed <- 2026


# 1. Packages and data --------------------------------------------------------
# install.packages(c("tree", "randomForest", "gbm"))   # once
library(tree)
library(randomForest)
library(gbm)

burgo <- read.csv("data/burgo_stores_clean.csv")
burgo$margin <- (burgo$annual_sales - burgo$operating_cost) / burgo$annual_sales
burgo$loss   <- factor(1 - burgo$profitable)          # 1 = the store made a loss
burgo$city_type     <- factor(burgo$city_type)
burgo$location_type <- factor(burgo$location_type)

# The 34 variables BURGO knows before opening a store (as in Unit 6)
cands <- c("dist_center_km", "area_m2", "n_seats", "rent_month", "pop_1000",
           "income", "food_spend", "n_pois_1000", "n_fast_food_1000",
           "n_competitors_1500", "top3_mean_dist", "footfall_daily",
           "n_offices_500", "n_schools_1000", "transit_stops_500", "tourist_index",
           "p_00_14", "p_15_24", "p_25_44", "p_45_64", "pct_university",
           "unemployment_rate", "pct_single_hh", "n_pharmacies_1000",
           "n_bank_branches_1000", "pct_green_space", "avg_building_year",
           "air_quality_index", "has_drive_thru", "has_terrace", "has_delivery",
           "is_franchise", "city_type", "location_type")
p   <- length(cands)                                   # 34 predictors
f_m <- reformulate(cands, response = "margin")         # regression
f_l <- reformulate(cands, response = "loss")           # classification

# Split: 350 training stores, 150 validation stores
set.seed(my_seed)
tr    <- sample(nrow(burgo), 350)
train <- burgo[tr, ]
valid <- burgo[-tr, ]

# Measures
r2  <- function(y, pred) 1 - sum((y - pred)^2) / sum((y - mean(train$margin))^2)
acc <- function(truth, prob) mean((prob > 0.5) == (truth == "1"))
auc <- function(truth, prob) {                         # area under the ROC curve (Unit 4)
  t1 <- truth == "1"; r <- rank(prob); n1 <- sum(t1); n0 <- sum(!t1)
  (sum(r[t1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}


# =============================================================================
# PART A. REGRESSION: the operating margin
# =============================================================================

# A1. Decision tree -----------------------------------------------------------
# Parameter: the number of leaves of the pruned tree.
n_leaves <- 6

tree_m <- tree(f_m, data = train)
cv_m   <- cv.tree(tree_m)                              # CV error by number of leaves
plot(cv_m$size, cv_m$dev, type = "b", xlab = "leaves", ylab = "CV RSS")

pruned_m <- prune.tree(tree_m, best = n_leaves)
plot(pruned_m); text(pruned_m, pretty = 0, cex = 0.8)
r2_tree <- r2(valid$margin, predict(pruned_m, valid))
r2_tree


# A2. Bagging -----------------------------------------------------------------
# Bagging is a random forest that may use ALL predictors at every split (mtry = p).
# Parameter: the number of trees.
n_trees_bag <- 300

set.seed(my_seed)
bag_m <- randomForest(f_m, data = train, mtry = p, ntree = n_trees_bag)
r2_bag <- r2(valid$margin, predict(bag_m, valid))
r2_bag


# A3. Random forest -----------------------------------------------------------
# Parameters: the number of predictors tried at each split (mtry) and the
# number of trees. The default for regression is mtry = p / 3 = 11.
mtry_rf    <- 11
n_trees_rf <- 300

set.seed(my_seed)
rf_m <- randomForest(f_m, data = train, mtry = mtry_rf, ntree = n_trees_rf)
r2_rf <- r2(valid$margin, predict(rf_m, valid))
r2_rf
varImpPlot(rf_m, n.var = 10)                           # the 10 most important predictors


# A4. Boosting ----------------------------------------------------------------
# Parameters: the number of trees, the depth of each tree and the shrinkage
# (learning rate). A smaller shrinkage needs more trees.
n_trees_boost <- 1000
depth         <- 2
shrinkage     <- 0.01

set.seed(my_seed)
boost_m <- gbm(f_m, data = train, distribution = "gaussian", n.trees = n_trees_boost,
               interaction.depth = depth, shrinkage = shrinkage)
r2_boost <- r2(valid$margin, predict(boost_m, valid, n.trees = n_trees_boost))
r2_boost
head(summary(boost_m, cBars = 10), 10)                 # relative influence, top 10


# A5. Compare with a linear regression ----------------------------------------
r2_lm <- r2(valid$margin, predict(lm(f_m, data = train), valid))
round(c(linear = r2_lm, tree = r2_tree, bagging = r2_bag,
        random_forest = r2_rf, boosting = r2_boost), 3)


# =============================================================================
# PART B. CLASSIFICATION: will the store make a loss?
# =============================================================================
mean(valid$loss == "1")        # share of loss-making stores among the 150

# B1. Decision tree -----------------------------------------------------------
n_leaves_l <- 6

tree_l   <- tree(f_l, data = train)
cv_l     <- cv.tree(tree_l, FUN = prune.misclass)      # CV errors by number of leaves
plot(cv_l$size, cv_l$dev, type = "b", xlab = "leaves", ylab = "CV errors")

pruned_l <- prune.misclass(tree_l, best = n_leaves_l)
plot(pruned_l); text(pruned_l, pretty = 0, cex = 0.8)
prob_tree <- predict(pruned_l, valid)[, "1"]


# B2. Bagging -----------------------------------------------------------------
n_trees_bag_l <- 300

set.seed(my_seed)
bag_l <- randomForest(f_l, data = train, mtry = p, ntree = n_trees_bag_l)
prob_bag <- predict(bag_l, valid, type = "prob")[, "1"]


# B3. Random forest -----------------------------------------------------------
# The default for classification is mtry = sqrt(p), about 5.
mtry_rf_l    <- 5
n_trees_rf_l <- 300

set.seed(my_seed)
rf_l <- randomForest(f_l, data = train, mtry = mtry_rf_l, ntree = n_trees_rf_l)
prob_rf <- predict(rf_l, valid, type = "prob")[, "1"]
varImpPlot(rf_l, n.var = 10)


# B4. Boosting ----------------------------------------------------------------
# gbm needs the class as a number 0/1, so we use a copy of the data.
n_trees_boost_l <- 1000
depth_l         <- 2
shrinkage_l     <- 0.01

train01 <- train; train01$loss <- as.numeric(train$loss == "1")
set.seed(my_seed)
boost_l <- gbm(f_l, data = train01, distribution = "bernoulli", n.trees = n_trees_boost_l,
               interaction.depth = depth_l, shrinkage = shrinkage_l)
prob_boost <- predict(boost_l, valid, n.trees = n_trees_boost_l, type = "response")


# B5. Compare with a logistic regression --------------------------------------
prob_glm <- predict(glm(f_l, data = train, family = binomial), valid, type = "response")

probs <- list(logistic = prob_glm, tree = prob_tree, bagging = prob_bag,
              random_forest = prob_rf, boosting = prob_boost)
round(t(sapply(probs, function(pr) c(accuracy = acc(valid$loss, pr),
                                     AUC = auc(valid$loss, pr)))), 3)


# =============================================================================
# Things to try
# =============================================================================
# Change one parameter at a time, run its block and the comparison again.
#
# 1. Tree: try 2, 4, 10 and 20 leaves. Where does the CV plot suggest you
#    should stop? Does the validation result agree?
# 2. Bagging and random forest: try 25, 100, 500 and 1,000 trees. Does the
#    result keep improving with more trees, or does it level off?
# 3. Random forest: try mtry = 2, 5, 11, 20 and 34. What happens when
#    mtry = 34? (Look at what bagging does.)
# 4. Boosting: try shrinkage = 0.1 with 1,000 and 3,000 trees. Then try
#    depth = 1 and depth = 4. Can boosting get worse when you add trees?
# 5. Change my_seed. Which models change their result the most?
# 6. Which predictors appear at the top of the importance plots? Are they the
#    same for the margin and for the loss?
# 7. Which model would you recommend to BURGO for each problem? Do the
#    tree-based models clearly beat the linear and the logistic regression?
