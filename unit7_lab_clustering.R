# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# Unsupervised learning: k-means and hierarchical clustering
# Course: Superior Statistics - Introduction to Statistical Learning
# Author: Miguel Alvarez (miguel.alvarez@urjc.es)
#
# One dataset:
#   - Car insurer: 99,997 policies. K-means and hierarchical clustering find
#     customer segments.
# There is no target column in this unit, so there is no train/test split.
#

# 0. Libraries ----------------------------------------------------------------
# Everything in this script is in base R (packages stats and graphics).
# No install.packages() needed.


# =============================================================================
# PART 3. CLUSTERING AND SEGMENTATION (car insurer)
# =============================================================================

ins <- read.csv("data/motor_insurance.csv", stringsAsFactors = TRUE)

# 3.1 The five clustering columns ---------------------------------------------
v <- c("driver_age", "bonus_malus", "policy_years", "vehicle_age", "vehicle_value_eur")
sum(!complete.cases(ins[, v]))            # 2 policies with a missing value
ins <- ins[complete.cases(ins[, v]), ]
summary(ins[, v])
cor(ins$driver_age, ins$licence_years, use = "complete")   # 0.92: left out
cor(ins$vehicle_value_eur, ins$engine_power_hp)            # 0.89: left out

# 3.2 Distance between two policies, raw and standardised -----------------------
Z <- scale(ins[, v])
ins[c(1, 3), v]
dist(ins[c(1, 3), v])          # dominated by the difference in car value
dist(Z[c(1, 3), ])             # after standardising

# 3.3 K-means WITHOUT standardising: groups are price bands of car -------------
# With 100,000 rows the default algorithm stops with warnings
# ("Quick-TRANSfer stage steps exceeded maximum"). MacQueen's algorithm reaches
# the same solution without them.
set.seed(1)
km_raw <- kmeans(ins[, v], 4, nstart = 20, iter.max = 100, algorithm = "MacQueen")
aggregate(ins[, v], list(group = km_raw$cluster), mean)

# 3.4 Choosing K: the elbow plot -------------------------------------------------
# 200 runs (10 values of K x 20 starts). One of them may print "did not converge
# in 100 iterations"; the best of the 20 starts is unaffected.
set.seed(1)
wss <- sapply(1:10, function(k)
  kmeans(Z, k, nstart = 20, iter.max = 100, algorithm = "MacQueen")$tot.withinss)
round(wss / wss[1], 3)
plot(1:10, wss / wss[1], type = "b", xlab = "Number of groups K",
     ylab = "Within-cluster variation (share of K = 1)")

# 3.5 Does the random start matter? ------------------------------------------------
for (s in 1:5) {
  set.seed(s)
  k1 <- kmeans(Z, 4, nstart = 1, iter.max = 100, algorithm = "MacQueen")
  cat("seed", s, ": total within =", round(k1$tot.withinss), "\n")
}

# 3.6 K = 4 -----------------------------------------------------------------------
set.seed(1)
km <- kmeans(Z, 4, nstart = 20, iter.max = 100, algorithm = "MacQueen")
km$size
aggregate(ins[, v], list(segment = km$cluster), median)

# Give each segment a name. The cluster numbers are arbitrary, so we name them
# by what makes each one different.
cen <- aggregate(ins[, v], list(cl = km$cluster), mean)
nm  <- character(4)
nm[which.max(cen$bonus_malus)]  <- "Young, with a penalty"
nm[which.max(cen$vehicle_age)]  <- "Old cars"
nm[which.max(cen$policy_years)] <- "Loyal seniors"
nm[nm == ""]                    <- "Mid-life, newer cars"
ins$segment <- factor(nm[km$cluster],
  levels = c("Loyal seniors", "Mid-life, newer cars", "Young, with a penalty", "Old cars"))
round(prop.table(table(ins$segment)), 3)

# Seeing the segments in 2D. The segments were found on the five columns; here
# PCA is used only to draw them. The first two components keep about 60% of the
# variation: PC1 is age and loyalty (older, long-standing customers on the left,
# high bonus-malus on the right), PC2 is the car (new and expensive at the top).
# Points that overlap in this picture may still be apart in the other 40%.
# We plot a random sample of 5,000 policies; 100,000 points would be a solid blob.
pca_ins <- prcomp(Z)
summary(pca_ins)$importance[2:3, 1:2]
round(pca_ins$rotation[, 1:2], 2)
set.seed(2)
i <- sample(nrow(Z), 5000)
plot(pca_ins$x[i, 1], pca_ins$x[i, 2], col = as.integer(ins$segment[i]),
     pch = 19, cex = 0.4, xlab = "PC1 (age and loyalty)", ylab = "PC2 (the car)")
legend("topright", legend = levels(ins$segment), col = 1:4, pch = 19, cex = 0.8)

# 3.7 Profile with columns NOT used to build the segments --------------------------
profile <- function(s) c(
  maxi_cover    = mean(s$coverage == "Maxi"),
  mini_cover    = mean(s$coverage == "Mini"),
  pays_monthly  = mean(s$payment_frequency == "Monthly"),
  had_claim     = mean(s$had_claim),
  retired_use   = mean(s$vehicle_use == "Retired"),
  second_driver = mean(s$has_second_driver == "Yes"))
round(t(sapply(split(ins, ins$segment), profile)), 3)
round(profile(ins), 3)                                    # whole portfolio
round(prop.table(table(ins$segment, ins$coverage), 1), 2)


# =============================================================================
# PART 4. HIERARCHICAL CLUSTERING (car insurer, a sample of 500 policies)
# =============================================================================

# 4.1 Four linkages on the same 500 policies -------------------------------------
# All 99,997 policies would need about 40 GB for the distance matrix, so we take
# a random sample of 500 and standardise the five columns within the sample.
set.seed(7)
s   <- sample(nrow(Z), 500)
smp <- ins[s, ]
D   <- dist(scale(smp[, v]))

hc_complete <- hclust(D, method = "complete")
hc_average  <- hclust(D, method = "average")
hc_single   <- hclust(D, method = "single")
hc_ward     <- hclust(D, method = "ward.D2")

par(mfrow = c(2, 2))
plot(hc_complete, labels = FALSE, main = "Complete linkage", xlab = "", sub = "")
plot(hc_average,  labels = FALSE, main = "Average linkage",  xlab = "", sub = "")
plot(hc_single,   labels = FALSE, main = "Single linkage",   xlab = "", sub = "")
plot(hc_ward,     labels = FALSE, main = "Ward linkage",     xlab = "", sub = "")
par(mfrow = c(1, 1))

# Sizes of the four groups for each linkage. Single and average linkage put
# almost every policy in one group; complete and Ward give groups we can use.
sapply(list(complete = hc_complete, average = hc_average,
            single = hc_single, ward = hc_ward),
       function(h) sort(table(cutree(h, 4)), decreasing = TRUE))

# 4.2 Ward linkage, four groups: profile them as we did with k-means ----------------
plot(hc_ward, labels = FALSE, main = "Ward linkage, 500 policies", xlab = "", sub = "")
rect.hclust(hc_ward, k = 4)

# describe(): size, medians of the five clustering columns, and the shares of
# the columns we did NOT cluster on (profile() from section 3.7).
describe <- function(rows, groups) {
  cbind(n = as.vector(table(groups)),
        aggregate(smp[rows, v], list(group = groups), median),
        round(t(sapply(split(smp[rows, ], groups), profile)), 2))
}
ward4 <- cutree(hc_ward, 4)
describe(TRUE, ward4)
# Reading the table (the group numbers may differ on your computer):
#   - 196 policies, older cars (median 15 years, 12,700 EUR): only 33% Maxi cover.
#   - 181 policies, mid-life drivers (50) with newer cars (6 years, 20,750 EUR):
#     85% Maxi, 44% with a second driver.
#   - 70 policies, loyal seniors (67 years old, 26 years with the insurer):
#     90% Maxi, 54% retired use, 11% pay monthly.
#   - 53 policies, young drivers (36) with a penalty (bonus-malus 0.77):
#     57% pay monthly.
# These are the four k-means segments again.

# Compare Ward with the k-means segments of the same 500 policies
tab <- table(ward = ward4, kmeans = smp$segment)
tab
sum(apply(tab, 1, max)) / 500          # share of policies on which they agree

# 4.3 The groups are nested: 2, 4 and 6 groups ----------------------------------------
# Cutting the same tree lower gives more groups, and each new group comes from
# splitting one of the groups above it. A group never takes policies from two
# different groups of the coarser cut.
# (We use Ward here. With average linkage the 2-group cut is 496 policies and 4,
# so there is little to describe.)
ward2 <- cutree(hc_ward, 2)
ward6 <- cutree(hc_ward, 6)
table(two = ward2, four = ward4)   # each column has a single non-zero cell
table(four = ward4, six = ward6)   # same here

# One tree, three cuts. The cut for K groups lies between the heights of the
# (K-1)th and the Kth last merges.
hh  <- rev(hc_ward$height)
cut <- sapply(c(2, 4, 6), function(k) (hh[k - 1] + hh[k]) / 2)
plot(hc_ward, labels = FALSE, main = "Ward linkage: cuts for 2, 4 and 6 groups",
     xlab = "", sub = "")
abline(h = cut, col = c("red", "blue", "darkgreen"), lty = 2, lwd = 2)
legend("topright", legend = c("2 groups", "4 groups", "6 groups"),
       col = c("red", "blue", "darkgreen"), lty = 2, lwd = 2, bg = "white")

par(mfrow = c(3, 1), mar = c(1, 4, 2, 1))
for (k in c(2, 4, 6)) {
  plot(hc_ward, labels = FALSE, main = paste(k, "groups"), xlab = "", sub = "")
  rect.hclust(hc_ward, k = k, border = 2:(k + 1))
}
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

# 4.4 Following one group as it splits ------------------------------------------------
# With 2 groups, Ward separates the young drivers with a penalty (53 policies)
# from everyone else (447). The young group stays the same at 4 and 6 groups.
# The large group is the interesting one: it splits as we cut lower.
describe(TRUE, ward2)
big <- ward2 == as.integer(names(which.max(table(ward2))))

# At 4 groups, the 447 "established customers" split into three:
describe(big, ward4[big])
# older cars (196), mid-life with newer cars (181) and loyal seniors (70).
# All three have the best bonus-malus (0.50); what separates them is car age,
# car value, years with the insurer and driver age.

# At 6 groups, two of these split again:
describe(big, ward6[big])
#   - older cars (196) -> retired drivers, age 71, 81% retired use (63)
#                       + the oldest and cheapest cars, 17 years, 24% Mini (133)
#   - mid-life, newer cars (181) -> expensive cars, median 45,500 EUR (15)
#                                 + the rest (166)
#   - loyal seniors (70) do not change.
# A group of 15 out of 500 (3%) is probably too small to act on: this is one
# argument for stopping at 4 groups.


# =============================================================================
# PART 5. PCA, THEN CLUSTERING (BURGO location types)
# =============================================================================

burgo <- read.csv("data/burgo_stores_clean.csv")

# Variables selected
activity <- c("pop_1000_log", "n_pois_1000_log", "footfall_daily_log",
              "transit_stops_500_log", "n_competitors_1500_log", "n_offices_500_log")
money    <- c("income", "food_spend", "pct_university", "unemployment_rate")
people   <- c("p_00_14", "p_15_24", "p_25_44", "p_65_plus", "n_schools_1000", "pct_single_hh")
cols16   <- c(activity, money, people)
X <- burgo[, cols16]
dim(X)

# PCA
pca <- prcomp(X, scale. = TRUE)
names(pca)
pca$sdev^2  

# Cluster the stores on their first three component scores, then describe the
# groups with the original columns.
set.seed(1)
km_loc <- kmeans(pca$x[, 1:3], 4, nstart = 20)
km_loc$size
round(km_loc$centers, 2)
aggregate(burgo[, c("pop_1000", "income", "p_25_44", "p_65_plus")],
          list(group = km_loc$cluster), median)
round(prop.table(table(km_loc$cluster, burgo$city_type), 1), 2)
round(prop.table(table(km_loc$cluster, burgo$location_type), 1), 2)
tapply(burgo$annual_sales, km_loc$cluster, median)    # sales were not used
