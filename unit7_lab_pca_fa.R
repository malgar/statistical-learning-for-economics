# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# Unsupervised learning: PCA, factor analysis
# Course: Superior Statistics - Introduction to Statistical Learning
# Author: Miguel Alvarez (miguel.alvarez@urjc.es)
#
# One dataset:
#   - BURGO: 16 columns describing the neighbourhood of each of 500 stores.
#     PCA and factor analysis summarise them with a few numbers.
#

# 0. Libraries ----------------------------------------------------------------
# Everything in this script is in base R (packages stats and graphics).
# No install.packages() needed.


# =============================================================================
# PART 1. PRINCIPAL COMPONENTS ANALYSIS (BURGO)
# =============================================================================

burgo <- read.csv("data/burgo_stores_clean.csv")

# 1.1 The 16 neighbourhood columns --------------------------------------------
# Counts with long right tails enter in logs (the *_log columns).
# The five age shares add up to 1, so one of them (p_45_64) is left out.
activity <- c("pop_1000_log", "n_pois_1000_log", "footfall_daily_log",
              "transit_stops_500_log", "n_competitors_1500_log", "n_offices_500_log")
money    <- c("income", "food_spend", "pct_university", "unemployment_rate")
people   <- c("p_00_14", "p_15_24", "p_25_44", "p_65_plus", "n_schools_1000", "pct_single_hh")
cols16   <- c(activity, money, people)
X <- burgo[, cols16]
dim(X)

# 1.2 Correlations: which columns move together? ------------------------------
R <- cor(X)
round(R, 2)
heatmap(R, Rowv = NA, Colv = NA, symm = TRUE, scale = "none",
        col = hcl.colors(21, "Blue-Red 3"), margins = c(10, 10))

# 1.3 Why we standardise -------------------------------------------------------
sort(apply(X, 2, var), decreasing = TRUE)[1:3]    # income is in euros: huge variance
pca_raw <- prcomp(X, scale. = FALSE)
round(pca_raw$sdev^2 / sum(pca_raw$sdev^2), 4)[1:3]   # PC1 keeps 99.9% ...
round(pca_raw$rotation[, 1], 3)                        # ... and it is just income

# 1.4 PCA on standardised columns ----------------------------------------------
pca <- prcomp(X, scale. = TRUE)
names(pca)
pca$sdev^2                                  # variance of each component

pve <- pca$sdev^2 / sum(pca$sdev^2)         # proportion of variance explained
round(pve, 3)
round(cumsum(pve), 3)

par(mfrow = c(1, 2))
plot(pve, type = "b", xlab = "Principal component", ylab = "PVE", ylim = c(0, 0.5))
plot(cumsum(pve), type = "b", xlab = "Number of components",
     ylab = "Cumulative PVE", ylim = c(0, 1))
par(mfrow = c(1, 1))

# 1.5 Loadings: what does each component measure? -------------------------------
# The sign of a component is arbitrary. If PC1 has negative loadings on the
# activity columns, flip it so that it reads "more density" (as in the ISLR lab).
round(pca$rotation[, 1:3], 2)
if (sum(pca$rotation[activity, 1]) < 0) {
  pca$rotation[, 1] <- -pca$rotation[, 1]; pca$x[, 1] <- -pca$x[, 1]
}
if (pca$rotation["income", 2] < 0) {
  pca$rotation[, 2] <- -pca$rotation[, 2]; pca$x[, 2] <- -pca$x[, 2]
}
round(pca$rotation[, 1:3], 2)

# 1.6 Scores: one row per store ---------------------------------------------------
head(pca$x[, 1:3])
plot(pca$x[, 1], pca$x[, 2], col = factor(burgo$city_type), pch = 19, cex = 0.6,
     xlab = "PC1 (density)", ylab = "PC2 (affluence)")
legend("topright", legend = levels(factor(burgo$city_type)),
       col = 1:4, pch = 19, title = "City size")
aggregate(pca$x[, 1:3], list(city_type = burgo$city_type), median)

# Biplot: dots are stores, arrows are columns. Arrows pointing the same way are
# columns that move together. We draw stores as dots (500 labels would hide the
# arrows) and give the columns short names, only for this plot.

# biplot(pca, scale = 0, xlabs = rep(".", nrow(X)), cex = c(1, 0.7))
pca_bp <- pca
rownames(pca_bp$rotation) <- c("pop", "POIs", "footfall", "transit", "competitors",
                               "offices", "income", "food", "univ", "unemp",
                               "age 0-14", "age 15-24", "age 25-44", "age 65+",
                               "schools", "single hh")
biplot(pca_bp, scale = 0, xlabs = rep(".", nrow(X)), cex = c(1, 0.8))

# 1.7 A density index from the six activity columns -----------------------------
pca_act <- prcomp(burgo[, activity], scale. = TRUE)
round(pca_act$sdev^2 / sum(pca_act$sdev^2), 3)     # PC1 keeps 81%
round(pca_act$rotation[, 1], 2)                     # almost equal weights
burgo$density_index <- pca_act$x[, 1]
if (cor(burgo$density_index, burgo$pop_1000_log) < 0) burgo$density_index <- -burgo$density_index
head(burgo[order(-burgo$density_index), c("store_id", "city", "location_type", "density_index")], 5)
head(burgo[order(burgo$density_index), c("store_id", "city", "location_type", "density_index")], 5)
tapply(burgo$density_index, burgo$city_type, median)
cor(burgo$density_index, log(burgo$annual_sales))   # sales were not used to build it


# =============================================================================
# PART 2. FACTOR ANALYSIS (BURGO)
# =============================================================================

# 2.1 Three factors, varimax rotation --------------------------------------------
fa3 <- factanal(X, factors = 3, rotation = "varimax", scores = "regression")
print(fa3$loadings, cutoff = 0.3)        # loadings below 0.3 are hidden
round(sort(fa3$uniquenesses, decreasing = TRUE), 2)
head(fa3$scores)

# 2.2 Without rotation: same fit, harder to name ----------------------------------
fa3_none <- factanal(X, factors = 3, rotation = "none")
print(fa3_none$loadings, cutoff = 0.3)
all.equal(fa3_none$uniquenesses, fa3$uniquenesses, tolerance = 1e-6)

# 2.3 Two and four factors --------------------------------------------------------
print(factanal(X, factors = 2, rotation = "varimax")$loadings, cutoff = 0.3)
print(factanal(X, factors = 4, rotation = "varimax")$loadings, cutoff = 0.3)
# factanal() also prints a test of "m factors are enough". With 500 stores it
# rejects 2, 3 and 4 factors. Use the elbow and the interpretation instead.

# 2.4 PCA and factor analysis side by side ----------------------------------------
# Factor loadings are correlations between a column and a factor. For PCA, the
# same quantity is cor(column, component score).
round(cbind(cor(X, pca$x[, 1:3]), unclass(fa3$loadings)), 2)
