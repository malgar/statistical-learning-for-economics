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

# 2. Decide what a row is --------------------------------------------------


# 3. Check every column's type ---------------------------------------------


# 4. Missing values and their distribution ---------------------------------


# 5. Look for impossible values --------------------------------------------


# 6. Possible redundant or related columns  --------------------------------

# 7. Categorical distributions --------------------------------------------


# 8. Numeric summaries and histograms -------------------------------------


# 9. Extremes --------------- ---------------------------------------------


# 10. Numeric correlations, pair-specific counts and heatmap ---------------




# 11. Annual sales within every categorical variable -----------------------




# 12. Cross two labels -----------------------------------------------------




# 13. Possible derived variables — discussion only -------------------------




# 14. Availability when deciding where to open — discussion only -----------




# 15. Script decisions and denominator record ------------------------------



