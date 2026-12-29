# Statistical Learning for Economics - Universidad Rey Juan Carlos
# Material docente en abierto de la Universidad Rey Juan Carlos
# Copyright (c) 2026 Miguel Alvarez Garcia (miguel.alvarez@urjc.es)
# SPDX-License-Identifier: MIT
# Distributed under the MIT licence: https://opensource.org/license/mit
# Run from the folder that contains data/ (see README.md)

# R crash course
#
# In class, this script is combined with the R lab of chapter 2 of ISLR (vectors,
# matrices, random numbers, graphics and indexing), which is not reproduced here:
# James, Witten, Hastie and Tibshirani, An Introduction to Statistical Learning with
# Applications in R, 2nd edition, section 2.3. Free at https://www.statlearning.com

## Basic Assignments. Data types

### integer
i <- 23
i

### double
d <- 2.3
d

### string
s <- 'hello world'
s

### boolean
b <- TRUE
b

# add a new item to the end of a vector
v = c(1, 2, 3)
v[4] = 4
v

rm(v)

# define custom function
mysum <- function(a, b, c) {
  sum <- a + b + c
  return(sum)
}
# call custom function
mysum(1,2,3)


# Loading Data
## 1. Upload the BURGO dataset available in Contents > Datasets
## 2. Check the size of the file (use function: `dim()`)
## 3. What are the top 10 cities by number of restaurants (use functions: `table()`, `sort()`, `head()`, `barplot()`)
## 4. Identify the best and worst performers (use functions: `which.max()`, `which.min()`)
## 5. Plot annual sales distribution
## 6. Visualise the relationship between annual sales and any other numerical variable


