# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# BURGO: exploratory data analysis of stores in FY2025
# Edit only the path below. Run with an internet connection if packages are absent.
# The original data are retained; nothing is imputed, modelled or corrected.
file_path <- "data/burgo_stores.csv"
packages <- c("readr", "dplyr", "tidyr", "ggplot2", "e1071")
needed <- setdiff(packages, rownames(installed.packages()))
if (length(needed) > 0) install.packages(needed, repos = "https://cloud.r-project.org")
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
theme_set(theme_minimal(base_size = 12))
options(tibble.width = Inf, pillar.sigfig = 5)

?tibble

# 1. Load the file; inspect its first rows and structure ---------------------
# Preserve label spellings and whitespace. Only empty fields and "NA" are missing.
# Numeric fields are read as doubles; integer requirements are checked in step 5.
stores <- read_csv(
  file_path, na = c("", "NA"), trim_ws = FALSE, show_col_types = FALSE,
  col_types = cols(
    .default = col_double(), store_id = col_character(),
    city = col_character(), province = col_character(), region = col_character(),
    city_type = col_character(), location_type = col_character()
  )
)
cat("\n1. First rows and structure\n")
print(head(stores))
str(stores)

# 2. Establish the observational unit --------------------------------------
cat("\n2. One row is intended to represent one store\n")
print(tibble(
  rows = nrow(stores),
  distinct_nonmissing_ids = n_distinct(stores$store_id, na.rm = TRUE),
  missing_ids = sum(is.na(stores$store_id)),
  duplicate_rows_beyond_first = sum(duplicated(stores))
))
cat("Dictionary expects 500 rows and 50 columns; observed:", dim(stores), "\n")
# A mismatch is reported, not repaired. Duplicate rows remain in every analysis.

# 3. Check every column's type ---------------------------------------------
cat("\n3. Imported column types\n")
print(tibble(column = names(stores), type = sapply(stores, class)), n = Inf)
numeric_names <- names(select(stores, where(is.numeric)))
label_names <- names(select(stores, where(is.character)))
binary_names <- c("has_drive_thru", "has_terrace", "has_delivery",
                  "is_franchise", "profitable")
categorical_names <- c(setdiff(label_names, "store_id"), binary_names)
# The dictionary abbreviates the middle age-band names; use those in the file.
age_names <- grep("^p_", names(stores), value = TRUE)
cat("Age-share columns found (dictionary expects five):", age_names, "\n")

# 4. Missing values and their distribution ---------------------------------
cat("\n4. Missing values; percentages use all imported rows\n")
missing_table <- tibble(
  column = names(stores), missing = colSums(is.na(stores)),
  percent = 100 * missing / nrow(stores)
) |> arrange(desc(missing))
print(filter(missing_table, missing > 0), n = Inf)
missing_columns <- filter(missing_table, missing > 0)$column

if (length(missing_columns) > 0) {
  missing_long <- stores |>
    mutate(row_number = row_number()) |>
    select(row_number, all_of(missing_columns)) |>
    mutate(across(-row_number, is.na)) |>
    pivot_longer(-row_number, names_to = "column", values_to = "missing")
  print(ggplot(missing_long, aes(column, row_number, fill = missing)) +
          geom_tile() + scale_fill_manual(values = c("#DFE8EE", "#D95743")) +
          labs(title = "Missing values by file row", x = NULL, y = "File row") +
          theme(axis.text.x = element_text(angle = 45, hjust = 1)))
  
  for (group in c("city_type")) {
    pattern <- stores |>
      mutate(group_level = coalesce(as.character(.data[[group]]), "<missing>")) |>
      group_by(group_level) |>
      summarise(group_n = n(),
                across(all_of(missing_columns), ~ sum(is.na(.x))),
                .groups = "drop") |>
      pivot_longer(all_of(missing_columns), names_to = "column",
                   values_to = "missing") |>
      mutate(percent = 100 * missing / group_n)
    cat("\nMissingness by", group, "(all rows retained):\n")
    print(pattern, n = Inf)
    print(ggplot(pattern, aes(column, group_level, fill = percent)) +
            geom_tile(colour = "white") +
            geom_text(aes(label = paste0(round(percent, 1), "%"))) +
            scale_fill_gradient(low = "#F1F6FA", high = "#25858B") +
            labs(title = paste("Missingness by", group), x = NULL, y = NULL))
  }
}

# 5. Ranges, labels and dictionary checks ----------------------------------
cat("\n5. Numeric ranges; finite observations only\n")
long <- stores |> mutate(file_row = row_number()) |>
  select(file_row, all_of(numeric_names)) |>
  pivot_longer(-file_row, names_to = "column", values_to = "value")
print(long |> group_by(column) |>
        summarise(n_used = sum(is.finite(value)),
                  missing = sum(is.na(value)),
                  infinite = sum(is.infinite(value)), .groups = "drop"), n = Inf)
finite_long <- filter(long, is.finite(value))
print(finite_long |> group_by(column) |>
        summarise(n_used = n(), minimum = min(value),
                  p025 = quantile(value, .025), p975 = quantile(value, .975),
                  maximum = max(value), .groups = "drop"), n = Inf)
cat("All distinct text labels, sorted; quotation marks expose whitespace:\n")
for (column in label_names) {
  cat("\n", column, ":\n")
  print(sort(unique(stores[[column]]), na.last = TRUE), max = nrow(stores) + 1)
}
# Checks below report counts; flagged values stay in the data.
for (column in binary_names) {
  x <- stores[[column]]
  cat(column, ": nonmissing =", sum(!is.na(x)),
      "; outside 0/1 =", sum(!is.na(x) & !(x %in% c(0, 1))), "\n")
}
integer_names <- c("opening_year", "store_age_years", "n_seats", "n_employees",
                  "pop_1000", "n_pois_1000", "n_fast_food_1000",
                  "n_competitors_1500", "n_offices_500", "n_schools_1000",
                  "transit_stops_500", "n_pharmacies_1000",
                  "n_bank_branches_1000", "avg_building_year", "n_transactions")
for (column in integer_names) {
  x <- stores[[column]]
  cat(column, ": finite =", sum(is.finite(x)),
      "; noninteger =", sum(is.finite(x) & x != round(x), na.rm = TRUE), "\n")
}
share_names <- c(age_names, "cogs_pct", "pct_university", "unemployment_rate",
                 "pct_single_hh", "pct_green_space")
for (column in numeric_names) {
  x <- stores[[column]]
  lower <- 0; upper <- Inf
  if (column %in% share_names) upper <- 1
  if (column == "lat") { lower <- -90; upper <- 90 }
  if (column == "lon") { lower <- -180; upper <- 180 }
  if (column == "tourist_index") upper <- 100
  if (column == "opening_year") { lower <- 2009; upper <- 2024 }
  if (column == "avg_building_year") upper <- 2025
  cat(column, ": outside [", lower, ",", upper, "] =",
      sum(is.finite(x) & (x < lower | x > upper), na.rm = TRUE), "\n")
}
if (length(age_names) == 5) {
  age_data <- as.matrix(stores[age_names])
  valid_age <- rowSums(!is.finite(age_data)) == 0
  cat("Age shares: checked =", sum(valid_age), "; excluded =", sum(!valid_age),
      "; sums differing from 1 (tolerance 1e-8) =",
      sum(abs(rowSums(age_data[valid_age, , drop = FALSE]) - 1) > 1e-8), "\n")
}

# 6. Possible redundant or related columns — discussion only ---------------
# store_age_years may equal 2025 - opening_year.
# annual_sales may approximately equal n_transactions * avg_ticket.
# profitable may encode whether annual_sales exceeds operating_cost.
# The five age shares sum to one, so one can be recovered from the other four.
# city, province and region are nested; coordinates may also identify geography.

# 7. Categorical distributions --------------------------------------------
cat("\n7. Counts and percentages; missing is a displayed category\n")
for (column in categorical_names) {
  frequency <- stores |>
    transmute(level = coalesce(as.character(.data[[column]]), "<missing>")) |>
    count(level, name = "count") |> mutate(percent = 100 * count / nrow(stores))
  cat("\n", column, ": denominator =", nrow(stores),
      "; nonmissing levels =", n_distinct(stores[[column]], na.rm = TRUE), "\n")
  if (nrow(frequency) > 12) print(head(arrange(frequency, count, level), 5))
  else print(frequency, n = Inf)
}

# Frequency bar plots
variable <- "city_type"

counts <- stores |>
  mutate(category = coalesce(as.character(.data[[variable]]), "<missing>")) |>
  count(category, name = "stores")

print(
  ggplot(counts, aes(x = reorder(category, stores), y = stores)) +
    geom_col(fill = "#25858B") +
    coord_flip() +
    labs(
      title = paste(variable, ": all", nrow(stores), "rows"),
      x = NULL,
      y = "Stores"
    )
)

# 8. Numeric summaries and histograms -------------------------------------
cat("\n8. Finite observations; exclusions by column were printed in step 5\n")
numeric_summary <- finite_long |> group_by(column) |>
  summarise(n_used = n(), mean = mean(value), median = median(value),
            sd = sd(value), IQR = IQR(value),
            skewness = if (n() >= 3 && sd(value) > 0)
              e1071::skewness(value, type = 2) else NA_real_, .groups = "drop") |>
  mutate(excluded = nrow(stores) - n_used,
         label = sprintf("n=%d; excluded=%d\nmean=%.2f; median=%.2f\nSD=%.2f; IQR=%.2f",
                         n_used, excluded, mean, median, sd, IQR))
print(select(numeric_summary, -label), n = Inf)
# Six panels per page keep labels legible on a projector.
## Calculate the endpoints of the IQR.
quartiles <- finite_long |>
  group_by(column) |>
  summarise(
    Q1 = quantile(value, 0.25),
    Q3 = quantile(value, 0.75),
    .groups = "drop"
  )

## Six panels per page.
for (start in seq(1, nrow(numeric_summary), by = 6)) {
  page <- numeric_summary[start:min(start + 5, nrow(numeric_summary)), ] |>
    left_join(quartiles, by = "column")
  
  print(
    ggplot(filter(finite_long, column %in% page$column), aes(value)) +
      geom_histogram(bins = 25, fill = "#25858B", colour = "white") +
      facet_wrap(~ column, scales = "free", ncol = 2) +
      geom_vline(data = page,
                 aes(xintercept = mean, linetype = "Mean", colour = "Mean")) +
      geom_vline(data = page,
                 aes(xintercept = median, linetype = "Median", colour = "Median")) +
      geom_vline(data = page,
                 aes(xintercept = mean - sd, linetype = "Mean ± SD",
                     colour = "Mean ± SD"), na.rm = TRUE) +
      geom_vline(data = page,
                 aes(xintercept = mean + sd, linetype = "Mean ± SD",
                     colour = "Mean ± SD"), na.rm = TRUE) +
      geom_vline(data = page,
                 aes(xintercept = Q1, linetype = "Q1 / Q3", colour = "Q1 / Q3")) +
      geom_vline(data = page,
                 aes(xintercept = Q3, linetype = "Q1 / Q3", colour = "Q1 / Q3")) +
      scale_linetype_manual(
        name = NULL,
        values = c("Mean" = "solid", "Median" = "longdash",
                   "Mean ± SD" = "dashed", "Q1 / Q3" = "dotted")
      ) +
      scale_colour_manual(
        name = NULL,
        values = c("Mean" = "#B22222", "Median" = "#202020",
                   "Mean ± SD" = "#B22222", "Q1 / Q3" = "#542788")
      ) +
      labs(title = "Numeric distributions", x = NULL, y = "Stores") +
      theme(legend.position = "bottom")
  )
}

# 9. Extremes of annual sales ---------------------------------------------
sales <- stores |> mutate(file_row = row_number()) |> filter(is.finite(annual_sales))
cat("\n9. Sales: used =", nrow(sales), "; excluded (missing/infinite) =",
    nrow(stores) - nrow(sales), "\n")
q <- quantile(sales$annual_sales, c(.25, .75), na.rm = TRUE)
fences <- c(q[1] - 1.5 * diff(q), q[2] + 1.5 * diff(q))
sales <- sales |> mutate(
  box_flag = annual_sales < fences[1] | annual_sales > fences[2],
  z = if (n() > 1 && sd(annual_sales) > 0)
    (annual_sales - mean(annual_sales)) / sd(annual_sales) else NA_real_
)
cat("Boxplot fences:", fences, "; flagged:", sum(sales$box_flag), "\n")
cat("|z| > 3: assessed =", sum(is.finite(sales$z)),
    "; flagged =", sum(abs(sales$z) > 3, na.rm = TRUE), "\n")
print(sales |> filter(abs(z) > 3) |> select(file_row, store_id, annual_sales, z), n = Inf)
print(ggplot(sales, aes(x = "", y = annual_sales)) + geom_boxplot(fill = "#82C7C0") +
        labs(title = "Annual sales: extremes retained", x = NULL, y = "Annual sales (€)"))

# 10. Numeric correlations, pair-specific counts and heatmap ---------------
# Analytical copy only: missing/infinite values are unavailable for correlation.
cor_data <- stores |> select(all_of(numeric_names)) |>
  mutate(across(everything(), ~ replace(.x, !is.finite(.x), NA_real_)))
r <- cor(cor_data, use = "pairwise.complete.obs")
pair_n <- crossprod(!is.na(as.matrix(cor_data)))
cat("\n10. Pearson correlations and number of rows available for each pair\n")
print(round(r, 2)); print(pair_n)
indices <- which(upper.tri(r), arr.ind = TRUE)
pairs <- tibble(first = rownames(r)[indices[, 1]], second = colnames(r)[indices[, 2]],
                correlation = r[indices], n_used = pair_n[indices]) |>
  mutate(excluded = nrow(stores) - n_used)
cat("Strongest positive pairs:\n")
print(pairs |> filter(correlation > 0) |> arrange(desc(correlation)) |> head(10))
cat("Strongest negative pairs:\n")
print(pairs |> filter(correlation < 0) |> arrange(correlation) |> head(10))
# Undefined correlations (e.g. constant columns) remain NA.
targets <- c("annual_sales", "profitable", "n_transactions", "avg_ticket", "operating_cost")
order_names <- c(targets, setdiff(numeric_names, targets))
heat <- as.data.frame(as.table(r), responseName = "r")
print(ggplot(heat, aes(factor(Var2, levels = order_names),
                      factor(Var1, levels = rev(order_names)), fill = r)) +
        geom_tile() + coord_equal() +
        scale_fill_gradient2(low = "#4267AC", mid = "white", high = "#CD5148",
                             limits = c(-1, 1), na.value = "grey75") +
        labs(title = "Pearson correlations: possible targets first", x = NULL, y = NULL) +
        theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 7),
              axis.text.y = element_text(size = 7)))


# Correlations with annual sales, excluding its correlation with itself.
sales_cor <- tibble(
  variable = rownames(r),
  correlation = r[, "annual_sales"],
  n_used = pair_n[, "annual_sales"]
) |>
  filter(variable != "annual_sales") |>
  mutate(excluded = nrow(stores) - n_used)

cat("Variables with undefined correlations:",
    sum(is.na(sales_cor$correlation)), "\n")

strongest <- sales_cor |>
  filter(!is.na(correlation)) |>
  arrange(desc(abs(correlation))) |>
  head(20)

# Table: strongest first, with counts for each result.
print(strongest, n = Inf)

# Plot: strongest at the top; bars retain the correlation's sign.
print(
  ggplot(strongest,
         aes(x = reorder(variable, abs(correlation)), y = correlation)) +
    geom_col(fill = "#25858B") +
    geom_hline(yintercept = 0, colour = "grey40") +
    coord_flip() +
    scale_y_continuous(limits = c(-1, 1)) +
    labs(
      title = "Strongest correlations with annual sales",
      subtitle = "Ranked by absolute correlation; sample sizes in the table",
      x = NULL,
      y = "Pearson correlation"
    )
)

# 11. Annual sales within every categorical variable -----------------------
cat("\n11. Group summaries; missing group labels retained\n")
for (column in categorical_names) {
  cat("\nGrouping:", column, "\n")
  print(stores |>
          mutate(group = coalesce(as.character(.data[[column]]), "<missing>")) |>
          group_by(group) |>
          summarise(group_n = n(), n_used = sum(is.finite(annual_sales)),
                    excluded = group_n - n_used,
                    mean = mean(annual_sales[is.finite(annual_sales)]),
                    median = median(annual_sales[is.finite(annual_sales)]),
                    sd = sd(annual_sales[is.finite(annual_sales)]), .groups = "drop"),
        n = Inf)
}

variable <- "location_type" # Change this to any categorical column name

print(
  ggplot(sales, aes(coalesce(as.character(.data[[variable]]), "<missing>"),
                    annual_sales)) +
    geom_boxplot(fill = "#82C7C0") +
    coord_flip() +
    labs(title = paste("Sales by", variable, ": n =", nrow(sales)),
         x = NULL, y = "Annual sales (€)")
)

# 12. Cross two labels -----------------------------------------------------
cross <- table(coalesce(stores$city_type, "<missing>"),
               coalesce(stores$location_type, "<missing>"),
               dnn = c("City type", "Location type"))
cat("\n12. Contingency table: all", sum(cross), "rows; none excluded\n")
print(addmargins(cross))
cat("Row percentages (last column totals 100%):\n")
print(round(cbind(100 * prop.table(cross, margin = 1), Total = 100), 1))

# 13. Possible derived variables — discussion only -------------------------
# Operating profit = annual_sales - operating_cost: a possible outcome.
# Sales per m² = annual_sales / area_m2: a possible outcome; requires positive area.
# Competitors per 1,000 residents = 1000 * n_fast_food_1000 / pop_1000:
# a possible predictor; requires positive population and compatible catchments.

# 14. Availability when deciding where to open — discussion only -----------
# AVAILABLE (assumes site measurements and proposed design are known):
# city, province, region, lat, lon, city_type, location_type, dist_center_km;
# area_m2, n_seats, has_drive_thru, has_terrace, has_delivery, is_franchise;
# pop_1000, income, food_spend, n_pois_1000, n_fast_food_1000,
# n_competitors_1500, top3_mean_dist, footfall_daily, n_offices_500,
# n_schools_1000, transit_stops_500, tourist_index;
# all five p_* age shares, pct_university, unemployment_rate, pct_single_hh;
# n_pharmacies_1000, n_bank_branches_1000, pct_green_space,
# avg_building_year, air_quality_index.
# NOT AVAILABLE as observed values for a nonexistent restaurant:
# store_id: existing-store identifier; a new identifier conveys no trading history.
# opening_year: actual opening has not occurred; a planned year is different.
# store_age_years: no trading history yet.
# n_employees: no actual payroll yet.
# rent_month: observed operating rent; a quotation requires separate verification.
# cogs_pct: realised cost share requires operations.
# annual_sales: future revenue.
# n_transactions: future transactions.
# avg_ticket: future customer spending.
# operating_cost: future realised costs.
# profitable: future trading result.
# ===== CLASS DECISIONS: target, prediction date, availability, actions =====
# [Fill in during class.]

# 15. Script decisions and denominator record ------------------------------
# No rows were deleted from stores; duplicates and flagged outliers were retained.
# Numeric fields were parsed as doubles; text labels were not cleaned or factored.
# Empty fields, "NA", and reported numeric parsing failures were read as missing.
# Numeric summaries/plots excluded missing and infinite values per column.
# Correlations used pairwise finite observations; pair_n records every denominator.
# Sales analyses excluded only nonfinite sales; group labels could remain missing.
# Categorical counts include missing labels and use all rows as the denominator.
# Step 7 shows only five rarest categories when there are more than 12 levels.
# Integer/range checks used finite values; binary checks used nonmissing values.
# The age-sum check required all five shares finite; its exclusions were printed.
# No imputation, outlier removal, transformations, model or business conclusion.