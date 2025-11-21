
<!-- README.md is generated from README.Rmd. Please edit that file -->

# epiaf

<!-- badges: start -->

<!-- badges: end -->

**epiaf** (Epidemiological Analysis Functions) is an R package designed
for public health researchers, providing convenient functions for:

  - Creating publication-ready Table 1 (descriptive statistics)
  - Generating odds ratio tables from logistic regression models
  - **Survey-weighted analysis** for complex survey data
  - Variable search and documentation lookup
  - Data recoding and cleaning
  - Excel export for tables and models

The package includes the **Korean Working Conditions Survey (KWCS) 7th
wave** data (2023) with comprehensive metadata.

## Installation

You can install the development version of epiaf from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("jinhaslab/epiaf")
```

## Key Features

### 1\. Weighted Survey Analysis ⭐

For survey data like KWCS, **always use weighted functions** to ensure
representative results:

``` r
library(epiaf)
data(kwcs_2023_7th)

# Weighted Table 1 (essential for survey data!)
tab1 <- tabf_w(kwcs_2023_7th,
               stratas = "gender",
               catVars = c("age_group"),
               conVars = c("work_hours"),
               weight = "wt1")
```

### 2\. Variable Search & Information

Find and explore variables easily:

``` r
# Search for variables (supports Korean!)
find_var("violence")
find_var("우울")  # Search in Korean

# Get detailed variable information
var_info("asb1")  # Shows description, statistics, analysis guide
```

### 3\. Data Cleaning & Recoding

Automate common recoding tasks:

``` r
# Clean data with one function
clean_data <- recode_common(kwcs_2023_7th)
# - Recodes missing values (8, 9, 77, 88, 99 → NA)
# - Creates age groups automatically
# - Adds gender labels

# Individual recoding functions
data <- recode_missing(data, codes = c(8, 9))
data <- recode_age_group(data)
data <- recode_binary(data, vars = c("var1", "var2"))
```

### 4\. Excel Export

Export tables and models directly to Excel:

``` r
# Export table
export_table(tab1, "results/table1.xlsx")

# Export multiple models
mod1 <- glm(outcome ~ x1, family = binomial, data = data)
mod2 <- glm(outcome ~ x1 + x2, family = binomial, data = data)
export_all_models(mod1, mod2, filename = "models.xlsx",
                  model_names = c("Model 1", "Model 2"))
```

### 5\. Table 1 Creation

Unweighted descriptive statistics:

``` r
# Column percentages (most common)
tab1 <- tabf(data,
             stratas = "gender",
             catVars = c("age_group", "education"),
             conVars = c("age", "income"))

# Row percentages
tab2 <- tabf2(data, stratas = "region", catVars = c("smoking"))
```

### 6\. Logistic Regression Tables

``` r
# Single model
mod <- glm(outcome ~ age + gender, family = binomial, data = data)
oddf(mod)  # Returns formatted OR(95% CI)

# Multiple models comparison
mod1 <- glm(depression ~ age + gender, family = binomial, data = data)
mod2 <- glm(depression ~ age + gender + work_stress, family = binomial, data = data)

# Side-by-side comparison
oddsf(mod1, mod2, model_names = c("Crude", "Adjusted"))

# HTML table
oddsTabf(mod1, mod2, model_names = c("Model 1", "Model 2"))
```

## Complete Workflow Example

``` r
library(epiaf)

# 1. Load data
data(kwcs_2023_7th)

# 2. Search for variables of interest
find_var("depression")
var_info("phq9")

# 3. Clean and recode data
clean_data <- recode_common(kwcs_2023_7th)

# 4. Create weighted Table 1
tab1 <- tabf_w(clean_data,
               stratas = "gender",
               catVars = c("age_group", "emp_type"),
               conVars = c("work_hours"),
               weight = "wt1")

# 5. Export to Excel
export_table(tab1, "table1.xlsx")

# 6. Run weighted logistic regression (if needed)
library(survey)
design <- svydesign(ids = ~1, weights = ~wt1, data = clean_data)
mod <- svyglm(depression ~ age + gender + work_stress,
              design = design, family = binomial())

# 7. Format and export results
results <- oddf(mod)
export_table(results, "logistic_model.xlsx")
```

## Available Functions

### Core Functions

  - `tabf()`, `tabf2()` - Create Table 1 (unweighted)
  - `tabf_w()` - Create Table 1 with survey weights ⭐
  - `oddf()`, `oddsf()`, `oddsTabf()` - Logistic regression tables
  - `modsmryf()` - Model summary with OR and 95% CI

### Data Cleaning

  - `recode_common()` - Apply common recoding patterns
  - `recode_missing()` - Recode missing value codes to NA
  - `recode_age_group()` - Create age groups
  - `recode_binary()` - Recode 1/2 to 0/1

### Variable Lookup

  - `find_var()` - Search variables by keyword
  - `var_info()` - Get detailed variable information

### Export

  - `export_table()` - Export table to Excel
  - `export_all_models()` - Export multiple models to Excel

## Data

  - `kwcs_2023_7th` - Korean Working Conditions Survey 7th Wave (2023)
      - 50,195 workers
      - 439 variables
      - Comprehensive metadata included
