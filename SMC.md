---
title: "Seasonality"
order: 3
weight: 3
format:
  html:
    toc: true
    toc-depth: 4
---

## Overview

Malaria transmission follows clear seasonal trends driven by environmental factors. This analysis focuses on rainfall-based seasonality to determine the most effective periods for malaria interventions. Using Sierra Leone as a case study, the **WHO-recommended threshold** was applied to classify areas suitable for seasonal malaria control strategies. The results provide evidence to guide the planning and timing of interventions such as Seasonal Malaria Chemoprevention (SMC), helping health programs optimize resources and maximize impact.

## Understanding Seasonal Transmission Patterns

Malaria transmission varies throughout the year, driven by seasonal changes in rainfall, temperature, and humidity. These environmental factors directly influence mosquito breeding cycles and parasite development rates. Recognizing these temporal patterns is essential for optimizing malaria control strategies.

## The Importance of Seasonality

In malaria-endemic regions, cases often cluster during specific months when conditions favor transmission. By identifying these high-risk periods, public health programs can strategically time interventions to maximize their effectiveness and efficiently allocate limited resources.

## Defining Seasonality

**For this analysis, seasonality refers to transmission patterns where a significant portion of annual malaria burden occurs within a concentrated timeframe.**

Following **WHO recommendations**, a region exhibits seasonal transmission when:

- Any **four consecutive months** account for **60% or more** of the total annual malaria burden or rainfall
- This pattern remains consistent across multiple years

Areas meeting these criteria are considered suitable for targeted seasonal interventions, such as Seasonal Malaria Chemoprevention (SMC).

## Analytical Approach

This analysis utilizes **CHIRPS satellite-derived rainfall data** as a proxy for malaria transmission intensity. Sierra Leone serves as the case study example.

**Data Source**: Rainfall datasets can be obtained following the procedures outlined in the [CHIRPS data extraction guide](https://ahadi-analytics.github.io/snt-code-library/english/library/data/climate/extract_raster_climate.html).

## Profiling for SMC

![Profiling seasonality for SMC targeting](https://github.com/mohamedsillahkanu/snt-package/raw/7aca50c7688bbc679b33f5543150078c978c7edf/seasonality_eligibility_v2.png)

::: {.callout-note title="Objectives" appearance="simple"}
- Determine which districts demonstrate seasonal transmission patterns suitable for SMC implementation  
- Map the timing of rainfall and malaria transmission peaks to optimize intervention scheduling for maximum impact
:::

## Step-by-Step

### Step 1: Import packages and data

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

pacman::p_load(
  readxl, dplyr, openxlsx, lubridate, ggplot2, readr, stringr, 
  here, tidyr, gridExtra, knitr, writexl, sf
)

# File path
file_path <- here::here("english/data_r/modeled", "chirps_data_2015_2023_lastest.xls")

# Load your data
data <- readxl::read_excel(file_path)
```


**To adapt the code:**

- **Line 9**: Update the file path to correctly reference the current dataset


### Step 2: Configure analysis parameters

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
# Column names required in the dataset
year_column <- "Year"
month_column <- "Month"
value_column <- "mean_rain"
admin_columns <- c("FIRST_DNAM", "FIRST_CHIE")

# Analysis parameters
analysis_start_year <- 2015
analysis_start_month <- 1
seasonality_threshold <- 60

# Output file names
#detailed_output <- "detailed_seasonality_results_09_22_2025.xlsx"
#yearly_output <- "yearly_analysis_summary.xlsx"
#location_output <- "location_seasonality_summary.xlsx"
```

**To adapt the code:**

- **Lines 2-5**: Update column names to match the dataset

- **Lines 8-10**: Adjust analysis parameters such as start year, start month, and threshold based on the analysis context

- **Lines 13-15**: Modify output file names as needed for saving the results



### Step 3: Prepare data for analysis

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
# Check if required columns exist
required_cols <- c(year_column, month_column, value_column, admin_columns)
missing_cols <- required_cols[!required_cols %in% colnames(data)]
if (length(missing_cols) > 0) {
  stop(paste("Missing columns:", paste(missing_cols, collapse = ", ")))
}

# Filter data and ensure month is numeric
filtered_data <- data |>
  dplyr::filter(
    !is.na(!!sym(year_column)) & 
    !is.na(!!sym(month_column)) & 
    !!sym(year_column) >= analysis_start_year
  ) |>
  dplyr::mutate(Month = as.numeric(!!sym(month_column)))

# Create combined grouping variable from multiple admin unit columns
if (length(admin_columns) == 1) {
  filtered_data$admin_group <- filtered_data[[admin_columns[1]]]
} else {
  filtered_data <- filtered_data |>
    dplyr::mutate(
      admin_group = paste(!!!syms(admin_columns), sep = " | ")
    )
}

# Calculate data span and validate minimum requirements
available_years <- sort(unique(filtered_data[[year_column]]))
data_span_years <- length(available_years)

if (data_span_years < 6) {
  stop(paste(
    "Insufficient data: Analysis requires at least 6 years of data, but only", 
    data_span_years, "years found."
  ))
}

num_complete_years <- data_span_years - 1
total_num_blocks <- num_complete_years * 12
```

**To adapt the code:**

- Do not change anything in the code 


### Step 4: Generate rolling time blocks

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
# Create month names for labels
month_names <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                 "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

# Generate all time blocks
blocks <- data.frame()
current_year <- analysis_start_year
current_month <- analysis_start_month

for (i in 1:total_num_blocks) {
  # 4-month period
  start_4m_year <- current_year
  start_4m_month <- current_month
  end_4m_year <- current_year
  end_4m_month <- current_month + 3
  
  if (end_4m_month > 12) {
    end_4m_year <- end_4m_year + 1
    end_4m_month <- end_4m_month - 12
  }
  
  # 12-month period  
  start_12m_year <- current_year
  start_12m_month <- current_month
  end_12m_year <- current_year
  end_12m_month <- current_month + 11
  
  if (end_12m_month > 12) {
    end_12m_year <- end_12m_year + 1
    end_12m_month <- end_12m_month - 12
  }
  
  # Create date range label
  date_range <- paste0(
    month_names[start_4m_month], " ", start_4m_year, "-",
    month_names[end_4m_month], " ", end_4m_year
  )
  
  # Store block information
  blocks <- rbind(blocks, data.frame(
    block_number = i,
    start_4m_year = start_4m_year,
    start_4m_month = start_4m_month,
    end_4m_year = end_4m_year,
    end_4m_month = end_4m_month,
    start_12m_year = start_12m_year,
    start_12m_month = start_12m_month,
    end_12m_year = end_12m_year,
    end_12m_month = end_12m_month,
    date_range = date_range
  ))
  
  # Move to next month
  current_month <- current_month + 1
  if (current_month > 12) {
    current_month <- 1
    current_year <- current_year + 1
  }
}

```

**To adapt the code:**

- Do not change anything in the code 

### Step 5: Calculate seasonality for each block

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: false
#| code-summary: "Show the code"
# Initialize results dataframe
detailed_results <- data.frame()

# Get unique administrative groups
admin_groups <- unique(filtered_data$admin_group)

# Loop through each administrative unit
for (admin_unit in admin_groups) {
  # Filter data for this administrative unit
  unit_data <- filtered_data |>
    dplyr::filter(admin_group == admin_unit)
  
  # Loop through each time block
  for (i in 1:nrow(blocks)) {
    block <- blocks[i, ]
    
    # Create year-month values for comparison
    unit_data_ym <- unit_data[[year_column]] * 12 + unit_data$Month
    
    # Calculate 4-month window
    start_4m_ym <- block$start_4m_year * 12 + block$start_4m_month
    end_4m_ym <- block$end_4m_year * 12 + block$end_4m_month
    
    data_4m <- unit_data |>
      dplyr::filter(
        unit_data_ym >= start_4m_ym & unit_data_ym <= end_4m_ym
      )
    total_4m <- sum(data_4m[[value_column]], na.rm = TRUE)
    
    # Calculate 12-month window
    start_12m_ym <- block$start_12m_year * 12 + block$start_12m_month
    end_12m_ym <- block$end_12m_year * 12 + block$end_12m_month
    
    data_12m <- unit_data |>
      dplyr::filter(
        unit_data_ym >= start_12m_ym & unit_data_ym <= end_12m_ym
      )
    total_12m <- sum(data_12m[[value_column]], na.rm = TRUE)
    
    # Calculate seasonality percentage
    percent_seasonality <- ifelse(
      total_12m > 0, 
      (total_4m / total_12m) * 100, 
      0
    )
    is_seasonal <- as.numeric(percent_seasonality >= seasonality_threshold)
    
    # Create result row
    result_row <- data.frame(
      Block = i,
      DateRange = block$date_range,
      Total_4M = total_4m,
      Total_12M = total_12m,
      Percent_Seasonality = round(percent_seasonality, 2),
      Seasonal = is_seasonal,
      stringsAsFactors = FALSE
    )
    
    # Add administrative columns
    if (length(admin_columns) > 1) {
      admin_parts <- strsplit(admin_unit, " \\| ")[[1]]
      for (j in seq_along(admin_columns)) {
        if (j <= length(admin_parts)) {
          result_row[[admin_columns[j]]] <- admin_parts[j]
        } else {
          result_row[[admin_columns[j]]] <- NA
        }
      }
    } else {
      result_row[[admin_columns[1]]] <- admin_unit
    }
    
    detailed_results <- rbind(detailed_results, result_row)
  }
}

# Save results
writexl::write_xlsx(detailed_results, detailed_output)

# Display preview
knitr::kable(head(detailed_results), caption = "Preview of Detailed Block Results")
```

::: {.callout-note title="Output" icon="false"}
```{R}
#| message: false
#| echo: false
#| eval: true
# Initialize results dataframe
detailed_results <- data.frame()

# Get unique administrative groups
admin_groups <- unique(filtered_data$admin_group)

# Loop through each administrative unit
for (admin_unit in admin_groups) {
  # Filter data for this administrative unit
  unit_data <- filtered_data |>
    dplyr::filter(admin_group == admin_unit)
  
  # Loop through each time block
  for (i in 1:nrow(blocks)) {
    block <- blocks[i, ]
    
    # Create year-month values for comparison
    unit_data_ym <- unit_data[[year_column]] * 12 + unit_data$Month
    
    # Calculate 4-month window
    start_4m_ym <- block$start_4m_year * 12 + block$start_4m_month
    end_4m_ym <- block$end_4m_year * 12 + block$end_4m_month
    
    data_4m <- unit_data |>
      dplyr::filter(
        unit_data_ym >= start_4m_ym & unit_data_ym <= end_4m_ym
      )
    total_4m <- sum(data_4m[[value_column]], na.rm = TRUE)
    
    # Calculate 12-month window
    start_12m_ym <- block$start_12m_year * 12 + block$start_12m_month
    end_12m_ym <- block$end_12m_year * 12 + block$end_12m_month
    
    data_12m <- unit_data |>
      dplyr::filter(
        unit_data_ym >= start_12m_ym & unit_data_ym <= end_12m_ym
      )
    total_12m <- sum(data_12m[[value_column]], na.rm = TRUE)
    
    # Calculate seasonality percentage
    percent_seasonality <- ifelse(
      total_12m > 0, 
      (total_4m / total_12m) * 100, 
      0
    )
    is_seasonal <- as.numeric(percent_seasonality >= seasonality_threshold)
    
    # Create result row
    result_row <- data.frame(
      Block = i,
      DateRange = block$date_range,
      Total_4M = total_4m,
      Total_12M = total_12m,
      Percent_Seasonality = round(percent_seasonality, 2),
      Seasonal = is_seasonal,
      stringsAsFactors = FALSE
    )
    
    # Add administrative columns
    if (length(admin_columns) > 1) {
      admin_parts <- strsplit(admin_unit, " \\| ")[[1]]
      for (j in seq_along(admin_columns)) {
        if (j <= length(admin_parts)) {
          result_row[[admin_columns[j]]] <- admin_parts[j]
        } else {
          result_row[[admin_columns[j]]] <- NA
        }
      }
    } else {
      result_row[[admin_columns[1]]] <- admin_unit
    }
    
    detailed_results <- rbind(detailed_results, result_row)
  }
}

# Save results
writexl::write_xlsx(detailed_results, detailed_output)

# Display preview
knitr::kable(head(detailed_results), caption = "Preview of Detailed Block Results")
```

:::

**To adapt the code:**

- Do not change anything in the code 

### Step 6: Generate yearly summary

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: false
#| code-summary: "Show the code"
# Extract start year from DateRange
detailed_results$StartYear <- sapply(detailed_results$DateRange, function(x) {
  parts <- strsplit(x, "-")[[1]]
  first_part <- trimws(parts[1])
  as.numeric(substr(first_part, nchar(first_part) - 3, nchar(first_part)))
})

# Group by administrative columns and year
yearly_summary <- detailed_results |>
  dplyr::group_by(dplyr::across(dplyr::all_of(admin_columns)), StartYear) |>
  dplyr::summarise(
    Year = dplyr::first(StartYear),
    SeasonalCount = sum(Seasonal, na.rm = TRUE),
    total_blocks_in_year = 12,
    at_least_one_seasonal_block = as.numeric(SeasonalCount > 0),
    .groups = 'drop'
  ) |>
  dplyr::mutate(
    year_period = paste0(
      "(Jan ", Year, "-Apr ", Year, ", Dec ", Year, "-Mar ", Year + 1, ")"
    )
  ) |>
  dplyr::select(
    Year, 
    dplyr::all_of(admin_columns), 
    year_period, 
    total_blocks_in_year, 
    at_least_one_seasonal_block
  ) |>
  dplyr::arrange(Year, dplyr::across(dplyr::all_of(admin_columns)))

# Save results
writexl::write_xlsx(yearly_summary, yearly_output)

# Display results
knitr::kable(
  tail(yearly_summary, 10), 
  caption = "Yearly Seasonality Summary (Last 10 rows)"
)
```


::: {.callout-note title="Output" icon="false"}
```{R}
#| message: false
#| echo: false
#| eval: true
# Extract start year from DateRange
detailed_results$StartYear <- sapply(detailed_results$DateRange, function(x) {
  parts <- strsplit(x, "-")[[1]]
  first_part <- trimws(parts[1])
  as.numeric(substr(first_part, nchar(first_part) - 3, nchar(first_part)))
})

# Group by administrative columns and year
yearly_summary <- detailed_results |>
  dplyr::group_by(dplyr::across(dplyr::all_of(admin_columns)), StartYear) |>
  dplyr::summarise(
    Year = dplyr::first(StartYear),
    SeasonalCount = sum(Seasonal, na.rm = TRUE),
    total_blocks_in_year = 12,
    at_least_one_seasonal_block = as.numeric(SeasonalCount > 0),
    .groups = 'drop'
  ) |>
  dplyr::mutate(
    year_period = paste0(
      "(Jan ", Year, "-Apr ", Year, ", Dec ", Year, "-Mar ", Year + 1, ")"
    )
  ) |>
  dplyr::select(
    Year, 
    dplyr::all_of(admin_columns), 
    year_period, 
    total_blocks_in_year, 
    at_least_one_seasonal_block
  ) |>
  dplyr::arrange(Year, dplyr::across(dplyr::all_of(admin_columns)))

# Save results
writexl::write_xlsx(yearly_summary, yearly_output)

# Display results
knitr::kable(
  tail(yearly_summary, 10), 
  caption = "Yearly Seasonality Summary (Last 10 rows)"
)
```


:::

**To adapt the code:**

- Do not change anything in the code 

### Step 7: Location-level seasonality classification

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: false
#| code-summary: "Show the code"
# Group by all administrative columns and calculate seasonality classification
location_summary <- yearly_summary |>
  dplyr::group_by(dplyr::across(dplyr::all_of(admin_columns))) |>
  dplyr::summarise(
    SeasonalYears = sum(at_least_one_seasonal_block, na.rm = TRUE),
    TotalYears = dplyr::n(),
    .groups = 'drop'
  ) |>
  dplyr::mutate(
    Seasonality = ifelse(
      SeasonalYears == TotalYears, 
      "Seasonal", 
      "Not Seasonal"
    )
  ) |>
  dplyr::arrange(dplyr::across(dplyr::all_of(admin_columns)))

# Save results
writexl::write_xlsx(location_summary, location_output)

# Display results
knitr::kable(
  head(location_summary, 10), 
  caption = "Location Seasonality Classification"
)
```

::: {.callout-note title="Output" icon="false"}

```{R}
#| message: false
#| echo: false
#| eval: true
# Group by all administrative columns and calculate seasonality classification
location_summary <- yearly_summary |>
  dplyr::group_by(dplyr::across(dplyr::all_of(admin_columns))) |>
  dplyr::summarise(
    SeasonalYears = sum(at_least_one_seasonal_block, na.rm = TRUE),
    TotalYears = dplyr::n(),
    .groups = 'drop'
  ) |>
  dplyr::mutate(
    Seasonality = ifelse(
      SeasonalYears == TotalYears, 
      "Seasonal", 
      "Not Seasonal"
    )
  ) |>
  dplyr::arrange(dplyr::across(dplyr::all_of(admin_columns)))

# Save results
writexl::write_xlsx(location_summary, location_output)

# Display results
knitr::kable(
  head(location_summary, 10), 
  caption = "Location Seasonality Classification"
)
```

:::

**To adapt the code:**

- Do not change anything in the code 

### Step 8: Rainfall peak analysis setup

#### Step 8.1: Configure peak analysis parameters

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
# Peak analysis configuration
INPUT_FILE <- here::here("english/data_r/modeled", "chirps_data_2015_2023_lastest.xls")
PEAK_ANALYSIS_OUTPUT <- "rainfall_max_percentages_by_location.xlsx"

# Analysis time range
PEAK_ANALYSIS_START_YEAR <- 2018
PEAK_ANALYSIS_END_YEAR <- 2023

# Column mappings
LOCATION_COL <- c("FIRST_DNAM", "FIRST_CHIE")
RAINFALL_COL <- "mean_rain"
YEAR_COL <- "Year"
MONTH_COL <- "Month"
```

**To adapt the code:**

- **Line 2-14** : Update parameters to match the context

#### Step 8.2: Load and process peak analysis data

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
# Load data for peak analysis
df <- readxl::read_excel(INPUT_FILE)

# Filter to analysis period
df <- df |> 
  dplyr::filter(
    !!sym(YEAR_COL) >= PEAK_ANALYSIS_START_YEAR & 
    !!sym(YEAR_COL) <= PEAK_ANALYSIS_END_YEAR
  )

# Pivot data - each month + location is a row, columns are years
df_pivot <- df |>
  dplyr::select(
    dplyr::all_of(LOCATION_COL), 
    !!sym(MONTH_COL), 
    !!sym(YEAR_COL), 
    !!sym(RAINFALL_COL)
  ) |>
  tidyr::pivot_wider(
    names_from = !!sym(YEAR_COL),
    values_from = !!sym(RAINFALL_COL),
    names_sort = TRUE
  )

# Calculate mean rainfall across years
year_columns <- as.character(PEAK_ANALYSIS_START_YEAR:PEAK_ANALYSIS_END_YEAR)
df_pivot <- df_pivot |>
  dplyr::rowwise() |>
  dplyr::mutate(
    Mean = mean(dplyr::c_across(dplyr::all_of(year_columns)), na.rm = TRUE)
  ) |>
  dplyr::ungroup()
```


**To adapt the code:**

- Do not change anything in the code 

### Step 9: Generate 3-month rolling windows

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"

# 3-month windows for each starting month
w3_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(3, 4, 5)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 3, window_size = 3)

w4_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(4, 5, 6)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 4, window_size = 3)

w5_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(5, 6, 7)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 5, window_size = 3)

w6_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(6, 7, 8)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 6, window_size = 3)

w7_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(7, 8, 9)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 7, window_size = 3)

w8_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(8, 9, 10)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 8, window_size = 3)

w9_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(9, 10, 11)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 9, window_size = 3)

w10_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(10, 11, 12)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 10, window_size = 3)

w11_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(11, 12, 1)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 11, window_size = 3)

w12_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(12, 1, 2)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 12, window_size = 3)
```

**To adapt the code:**

- Do not change anything in the code 


### Step 10: Generate 4-month rolling windows

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"

# 4-month windows for each starting month
w3_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(3, 4, 5, 6)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 3, window_size = 4)

w4_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(4, 5, 6, 7)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 4, window_size = 4)

w5_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(5, 6, 7, 8)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 5, window_size = 4)

w6_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(6, 7, 8, 9)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 6, window_size = 4)

w7_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(7, 8, 9, 10)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 7, window_size = 4)

w8_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(8, 9, 10, 11)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 8, window_size = 4)

w9_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(9, 10, 11, 12)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 9, window_size = 4)

w10_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(10, 11, 12, 1)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 10, window_size = 4)

w11_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(11, 12, 1, 2)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 11, window_size = 4)

w12_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(12, 1, 2, 3)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 12, window_size = 4)
```

**To adapt the code:**

- Do not change anything in the code 

### Step 11: Generate 5-month rolling windows

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"

# 5-month windows for each starting month
w3_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(3, 4, 5, 6, 7)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 3, window_size = 5)

w4_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(4, 5, 6, 7, 8)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 4, window_size = 5)

w5_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(5, 6, 7, 8, 9)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 5, window_size = 5)

w6_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(6, 7, 8, 9, 10)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 6, window_size = 5)

w7_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(7, 8, 9, 10, 11)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 7, window_size = 5)

w8_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(8, 9, 10, 11, 12)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 8, window_size = 5)

w9_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(9, 10, 11, 12, 1)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 9, window_size = 5)

w10_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(10, 11, 12, 1, 2)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 10, window_size = 5)

w11_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(11, 12, 1, 2, 3)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 11, window_size = 5)

w12_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(12, 1, 2, 3, 4)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 12, window_size = 5)
```

### Step 12: Window analysis consolidation

#### Step 12.1: Combine all windows

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"


# Combine all windows into one DataFrame
all_windows <- dplyr::bind_rows(
  w3_3, w3_4, w3_5,
  w4_3, w4_4, w4_5,
  w5_3, w5_4, w5_5,
  w6_3, w6_4, w6_5,
  w7_3, w7_4, w7_5,
  w8_3, w8_4, w8_5,
  w9_3, w9_4, w9_5,
  w10_3, w10_4, w10_5,
  w11_3, w11_4, w11_5,
  w12_3, w12_4, w12_5
)
```

**To adapt the code:**

- Do not change anything in the code 

#### Step 12.2: Reshape and calculate percentages

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
# Pivot wider so each window size is a column
final_result <- all_windows |>
  tidyr::pivot_wider(
    names_from = window_size,
    values_from = rainfall_mean,
    names_glue = "window_{window_size}_month_mean"
  )

# Calculate annual total rainfall for each location
annual_total <- df_pivot |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(annual_total = sum(Mean, na.rm = TRUE), .groups = "drop")

# Merge annual totals and calculate percentages
final_result <- final_result |>
  dplyr::left_join(annual_total, by = LOCATION_COL) |>
  dplyr::mutate(
    window_3_month_pct = ifelse(
      annual_total == 0, 
      0, 
      (window_3_month_mean / annual_total) * 100
    ),
    window_4_month_pct = ifelse(
      annual_total == 0, 
      0, 
      (window_4_month_mean / annual_total) * 100
    ),
    window_5_month_pct = ifelse(
      annual_total == 0, 
      0, 
      (window_5_month_mean / annual_total) * 100
    )
  )
```

**To adapt the code:**

- Do not change anything in the code 

### Step 13: Peak identification and SMC window selection

#### Step 13.1: Find maximum percentages

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"

# Find maximum percentages for each window size
max_3_month_details <- final_result |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::slice_max(window_3_month_pct, n = 1, with_ties = FALSE) |>
  dplyr::select(
    dplyr::all_of(LOCATION_COL), 
    max_3_month_pct = window_3_month_pct, 
    max_3_month_start = start_month
  ) |>
  dplyr::ungroup()

max_4_month_details <- final_result |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::slice_max(window_4_month_pct, n = 1, with_ties = FALSE) |>
  dplyr::select(
    dplyr::all_of(LOCATION_COL), 
    max_4_month_pct = window_4_month_pct, 
    max_4_month_start = start_month
  ) |>
  dplyr::ungroup()

max_5_month_details <- final_result |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::slice_max(window_5_month_pct, n = 1, with_ties = FALSE) |>
  dplyr::select(
    dplyr::all_of(LOCATION_COL), 
    max_5_month_pct = window_5_month_pct, 
    max_5_month_start = start_month
  ) |>
  dplyr::ungroup()
```


**To adapt the code:**

- Do not change anything in the code 


#### Step 13.2: Create consolidated peak summary

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"

# Merge all maximum details
max_summary <- max_3_month_details |>
  dplyr::left_join(max_4_month_details, by = LOCATION_COL) |>
  dplyr::left_join(max_5_month_details, by = LOCATION_COL)
```

**To adapt the code:**

- Do not change anything in the code 

#### Step 13.3: SMC window selection logic

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: true
#| code-summary: "Show the code"

# Helper data for month conversion
month_names <- c(
  "January", "February", "March", "April", "May", "June",
  "July", "August", "September", "October", "November", "December"
)

# Apply SMC window selection criteria
max_summary <- max_summary |>
  dplyr::rowwise() |>
  dplyr::mutate(
    difference_5mo_vs_4mo_percent = max_5_month_pct - max_4_month_pct,
    SMC_window_size_selected = ifelse(difference_5mo_vs_4mo_percent > 10, 5, 4),
    best_start_month = dplyr::case_when(
      SMC_window_size_selected == 4 ~ max_4_month_start,
      SMC_window_size_selected == 5 ~ max_5_month_start,
      TRUE ~ NA_real_
    ),
    end_month_num = ((best_start_month - 1 + SMC_window_size_selected - 1) %% 12) + 1,
    SMC_cycles = paste0(
      month_names[best_start_month], 
      " - ", 
      month_names[end_month_num]
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::select(-end_month_num)

# Save peak analysis results
openxlsx::write.xlsx(max_summary, PEAK_ANALYSIS_OUTPUT, rowNames = FALSE)

# Display results
knitr::kable(
  tail(max_summary, 10), 
  caption = "Peak Analysis Results (Last 10 locations)"
)
```


::: {.callout-note title="Output" icon="false"}

```{R}
#| message: false
#| echo: false
#| eval: true

# Helper data for month conversion
month_names <- c(
  "January", "February", "March", "April", "May", "June",
  "July", "August", "September", "October", "November", "December"
)

# Apply SMC window selection criteria
max_summary <- max_summary |>
  dplyr::rowwise() |>
  dplyr::mutate(
    difference_5mo_vs_4mo_percent = max_5_month_pct - max_4_month_pct,
    SMC_window_size_selected = ifelse(difference_5mo_vs_4mo_percent > 10, 5, 4),
    best_start_month = dplyr::case_when(
      SMC_window_size_selected == 4 ~ max_4_month_start,
      SMC_window_size_selected == 5 ~ max_5_month_start,
      TRUE ~ NA_real_
    ),
    end_month_num = ((best_start_month - 1 + SMC_window_size_selected - 1) %% 12) + 1,
    SMC_cycles = paste0(
      month_names[best_start_month], 
      " - ", 
      month_names[end_month_num]
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::select(-end_month_num)

# Save peak analysis results
openxlsx::write.xlsx(max_summary, PEAK_ANALYSIS_OUTPUT, rowNames = FALSE)

# Display results
knitr::kable(
  tail(max_summary, 10), 
  caption = "Peak Analysis Results (Last 10 locations)"
)
```

:::

**To adapt the code:**

- Do not change anything in the code 

### Step 14: Integrate incidence data and determine final eligibility

#### Step 14.1: Configure final analysis parameters

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
# Final analysis configuration
incidence_file <- here::here("english/data_r/modeled", "incidence.xlsx")
FINAL_SMC_OUTPUT <- "final_SMC_eligibility.xlsx"

# SMC Eligibility criteria
SEASONALITY_REQUIRED <- "Seasonal"
INCIDENCE_THRESHOLD <- 250

# Column names
SEASONALITY_COL <- "Seasonality"
INCIDENCE_COL <- "incidence"
```

**To adapt the code:**

- **Line 11 & 12**: Update the seasonality and incidence column names to match the dataset


#### Step 14.2: Load incidence or prevalence data and merge all result

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: false
#| code-summary: "Show the code"
# Load incidence data
incidence_data <- readxl::read_excel(incidence_file)

# Merge all datasets: seasonality classification + peak timing + incidence
final_smc_data <- location_summary |>
  dplyr::left_join(max_summary, by = LOCATION_COL) |>
  dplyr::left_join(incidence_data, by = LOCATION_COL)
```

**To adapt the code:**

- Do not change anything in the code 

#### Step 14.3: Apply final SMC eligibility criteria

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: true
#| code-summary: "Show the code"
# Determine final SMC eligibility and cycles
final_output <- final_smc_data |>
  dplyr::mutate(
    SMC_cycles = dplyr::case_when(
      .data[[SEASONALITY_COL]] == SEASONALITY_REQUIRED & 
      .data[[INCIDENCE_COL]] > INCIDENCE_THRESHOLD ~ SMC_cycles,
      TRUE ~ "Not Eligible"
    )
  ) |>
  dplyr::arrange(dplyr::across(dplyr::all_of(LOCATION_COL)))

# Save final results
openxlsx::write.xlsx(final_output, FINAL_SMC_OUTPUT, rowNames = FALSE)

# Display final summary
knitr::kable(head(final_output, 10), caption = "Final SMC Eligibility Results")

# Generate summary statistics
smc_summary <- final_output |>
  dplyr::count(SMC_cycles, name = "Number_of_Locations") |>
  dplyr::arrange(desc(Number_of_Locations))

knitr::kable(smc_summary, caption = "SMC Eligibility Summary by Cycle")
```


::: {.callout-note title="Output" icon="false"}

```{R}
#| message: false
#| echo: false
#| eval: true
# Determine final SMC eligibility and cycles
final_output <- final_smc_data |>
  dplyr::mutate(
    SMC_cycles = dplyr::case_when(
      .data[[SEASONALITY_COL]] == SEASONALITY_REQUIRED & 
      .data[[INCIDENCE_COL]] > INCIDENCE_THRESHOLD ~ SMC_cycles,
      TRUE ~ "Not Eligible"
    )
  ) |>
  dplyr::arrange(dplyr::across(dplyr::all_of(LOCATION_COL)))

# Save final results
openxlsx::write.xlsx(final_output, FINAL_SMC_OUTPUT, rowNames = FALSE)

# Display final summary
knitr::kable(head(final_output, 10), caption = "Final SMC Eligibility Results")

# Generate summary statistics
smc_summary <- final_output |>
  dplyr::count(SMC_cycles, name = "Number_of_Locations") |>
  dplyr::arrange(desc(Number_of_Locations))

knitr::kable(smc_summary, caption = "SMC Eligibility Summary by Cycle")
```

:::

**To adapt the code:**

- Do not change anything in the code


## Visualization

### Step : Load and merge data

```{R}
#| message: false
#| echo: true
#| eval: true
#| code-fold: true
#| code-summary: "Show the code"
# Define file paths
file_path <- here::here("english/data_r/shapefiles", "Chiefdom2021.shp")
file_path_2 <- here::here("english/library/stratification/other", "final_SMC_eligibility.xlsx")

# Load shapefile
spatial_data <- sf::st_read(file_path)

# Load Excel data
category_data <- readxl::read_excel(file_path_2)

# Merge datasets on matching columns
merged <- spatial_data |>
  dplyr::left_join(category_data, by = c("FIRST_DNAM", "FIRST_CHIE"))
```


**To adapt the code:**

- **Line 2-9**: Update the file path to correctly reference the current dataset 


### Step 2: Map for years of seasonal peak

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: true
#| code-summary: "Show the code"
# Convert SeasonalYears (numeric) to string, include 0 as a valid category
merged$category <- as.character(merged$SeasonalYears)

# Replace NA with "0" to ensure all missing values are treated as category 0
merged$category[is.na(merged$category)] <- "0"

# Define colors: gray for 0, Tableau 10 colors for 1-8
category_colors <- c(
  "0" = "gray80",   # Gray for category 0 (no data / baseline)
  "1" = "#4E79A7",  # Blue
  "2" = "#F28E2B",  # Orange
  "3" = "#E15759",  # Red
  "4" = "#76B7B2",  # Cyan
  "5" = "#59A14F",  # Green
  "6" = "#EDC948",  # Yellow
  "7" = "#4E79A7",  # Purple
  "8" = "#AF7AA1"   # Mauve
)

# Convert to factor for correct legend ordering (0 first, then 1-8)
merged$category <- factor(merged$category, levels = as.character(0:8))

# Count categories (excluding zero counts)
cat_counts <- table(merged$category)
cat_counts <- cat_counts[cat_counts > 0]  # Remove categories with 0 count

# Create labels with counts
legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
names(legend_labels) <- names(cat_counts)

# Filter colors to only include categories that exist
category_colors_filtered <- category_colors[names(category_colors) %in% names(cat_counts)]

# Create the map
p <- ggplot(merged) +
  geom_sf(aes(fill = category), color = "white", size = 0.2) +
  scale_fill_manual(
    values = category_colors_filtered,
    labels = legend_labels,
    name = "Category"
  ) +
  theme_minimal() +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    panel.grid = element_blank()
  ) +
  labs(
    title = "Map by Category (0-8)"
  )

# Display the map
print(p)

# Save as PNG
ggsave(
  filename = "category_map_0_8.png",
  plot = p,
  width = 8,
  height = 6,
  dpi = 300
)
```


::: {.callout-note title="Output" icon="false"}
```{R}
#| message: false
#| echo: false
#| eval: true
# Convert SeasonalYears (numeric) to string, include 0 as a valid category
merged$category <- as.character(merged$SeasonalYears)

# Replace NA with "0" to ensure all missing values are treated as category 0
merged$category[is.na(merged$category)] <- "0"

# Define colors: gray for 0, Tableau 10 colors for 1-8
category_colors <- c(
  "0" = "gray80",   # Gray for category 0 (no data / baseline)
  "1" = "#4E79A7",  # Blue
  "2" = "#F28E2B",  # Orange
  "3" = "#E15759",  # Red
  "4" = "#76B7B2",  # Cyan
  "5" = "#59A14F",  # Green
  "6" = "#EDC948",  # Yellow
  "7" = "#4E79A7",  # Purple
  "8" = "#AF7AA1"   # Mauve
)

# Convert to factor for correct legend ordering (0 first, then 1-8)
merged$category <- factor(merged$category, levels = as.character(0:8))

# Count categories (excluding zero counts)
cat_counts <- table(merged$category)
cat_counts <- cat_counts[cat_counts > 0]  # Remove categories with 0 count

# Create labels with counts
legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
names(legend_labels) <- names(cat_counts)

# Filter colors to only include categories that exist
category_colors_filtered <- category_colors[names(category_colors) %in% names(cat_counts)]

# Create the map
p <- ggplot(merged) +
  geom_sf(aes(fill = category), color = "white", size = 0.2) +
  scale_fill_manual(
    values = category_colors_filtered,
    labels = legend_labels,
    name = "Category"
  ) +
  theme_minimal() +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    panel.grid = element_blank()
  ) +
  labs(
    title = "Map by Category (0-8)"
  )

# Display the map
print(p)

# Save as PNG
ggsave(
  filename = "category_map_0_8.png",
  plot = p,
  width = 8,
  height = 6,
  dpi = 300
)
```
:::

**To adapt the code:**

- Do not change anything in the code 


### Step 3: Seasonality map

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: true
#| code-summary: "Show the code"
# Replace NA with "No data" if needed
merged$Seasonality[is.na(merged$Seasonality)] <- "No data"

# ===== 5. Color palette =====
colors <- c(
  "Seasonal" = "#47B5FF",      # Blue
  "Not Seasonal" = "#FFB3BA",  # Light pink
  "No data" = "white"
)

# ===== 6. Boundaries for FIRST_DNAM =====
boundaries <- merged %>%
  group_by(FIRST_DNAM) %>%
  summarise(geometry = st_union(geometry))

# ===== 7. Convert to factor =====
merged$Seasonality <- factor(merged$Seasonality, 
                             levels = c("Seasonal", "Not Seasonal", "No data"))

# ===== 8. Count categories (excluding zero counts) =====
cat_counts <- table(merged$Seasonality)
cat_counts <- cat_counts[cat_counts > 0]

# Create labels with counts
legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
names(legend_labels) <- names(cat_counts)

# Filter colors to only include categories that exist
colors_filtered <- colors[names(colors) %in% names(cat_counts)]

# ===== 9. Plot =====
p <- ggplot() +
  geom_sf(data = merged, aes(fill = Seasonality), 
          color = "gray", linewidth = 0.3) +
  geom_sf(data = boundaries, fill = NA, 
          color = "black", linewidth = 0.8) +
  scale_fill_manual(
    values = colors_filtered,
    labels = legend_labels,
    name = "Seasonality"
  ) +
  labs(title = "Malaria Seasonality Classification") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    legend.position = "right",
    legend.background = element_rect(fill = "white", color = "black"),
    legend.key = element_rect(color = "black")
  )

# Display plot
print(p)

# Save plot
ggsave(
  filename = "seasonality_map.png",
  plot = p,
  width = 7,
  height = 5,
  dpi = 300
)

```



::: {.callout-note title="Output" icon="false"}

```{R}
#| message: false
#| echo: false
#| eval: true
# Replace NA with "No data" if needed
merged$Seasonality[is.na(merged$Seasonality)] <- "No data"

# ===== 5. Color palette =====
colors <- c(
  "Seasonal" = "#47B5FF",      # Blue
  "Not Seasonal" = "#FFB3BA",  # Light pink
  "No data" = "white"
)

# ===== 6. Boundaries for FIRST_DNAM =====
boundaries <- merged %>%
  group_by(FIRST_DNAM) %>%
  summarise(geometry = st_union(geometry))

# ===== 7. Convert to factor =====
merged$Seasonality <- factor(merged$Seasonality, 
                             levels = c("Seasonal", "Not Seasonal", "No data"))

# ===== 8. Count categories (excluding zero counts) =====
cat_counts <- table(merged$Seasonality)
cat_counts <- cat_counts[cat_counts > 0]

# Create labels with counts
legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
names(legend_labels) <- names(cat_counts)

# Filter colors to only include categories that exist
colors_filtered <- colors[names(colors) %in% names(cat_counts)]

# ===== 9. Plot =====
p <- ggplot() +
  geom_sf(data = merged, aes(fill = Seasonality), 
          color = "gray", linewidth = 0.3) +
  geom_sf(data = boundaries, fill = NA, 
          color = "black", linewidth = 0.8) +
  scale_fill_manual(
    values = colors_filtered,
    labels = legend_labels,
    name = "Seasonality"
  ) +
  labs(title = "Malaria Seasonality Classification") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    legend.position = "right",
    legend.background = element_rect(fill = "white", color = "black"),
    legend.key = element_rect(color = "black")
  )

# Display plot
print(p)

# Save plot
ggsave(
  filename = "seasonality_map.png",
  plot = p,
  width = 7,
  height = 5,
  dpi = 300
)
```

:::

**To adapt the code:**
- Do not change anything in the code 

### Step 4: Maximum window percentage

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: true
#| code-summary: "Show the code"

# ===== Function: Categorize rainfall =====
categorize <- function(val) {
  if (is.na(val)) {
    return("No data")
  } else if (val < 60) {
    return("<60")
  } else if (val >= 60 && val < 70) {
    return("60-<70")
  } else if (val >= 70 && val < 80) {
    return("70-<80")
  } else if (val >= 80 && val < 90) {
    return("80-<90")
  } else if (val >= 90 && val <= 95) {
    return("90-95")
  } else {
    return("No data")
  }
}

# ===== Define colors using tab10 palette =====
colors <- c(
  "<60" = "#4E79A7",      # Blue (tab10 color 0)
  "60-<70" = "#F28E2B",   # Orange (tab10 color 1)
  "70-<80" = "#E15759",   # Red (tab10 color 2)
  "80-<90" = "#59A14F",   # Green (tab10 color 4)
  "90-95" = "#EDC948",    # Yellow (tab10 color 5)
  "No data" = "white"
)

# ===== Boundaries for chiefdoms =====
boundaries <- merged %>%
  group_by(FIRST_DNAM) %>%
  summarise(geometry = st_union(geometry))

# ===== Loop for 3, 4, and 5-month windows =====
month_windows <- list(
  list(months = 3, colname = "max_3_month_pct"),
  list(months = 4, colname = "max_4_month_pct"),
  list(months = 5, colname = "max_5_month_pct")
)

for (window in month_windows) {
  months <- window$months
  colname <- window$colname
  
  # Create category column
  merged$Category <- sapply(merged[[colname]], categorize)
  
  # Convert Category to factor with specific order
  merged$Category <- factor(merged$Category, 
                            levels = c("<60", "60-<70", "70-<80", 
                                      "80-<90", "90-95", "No data"))
  
  # Count categories for legend (excluding zero counts)
  cat_counts <- table(merged$Category)
  cat_counts <- cat_counts[cat_counts > 0]  # Remove categories with 0 count
  
  # Create labels with counts
  legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
  names(legend_labels) <- names(cat_counts)
  
  # Filter colors to only include categories that exist
  colors_filtered <- colors[names(colors) %in% names(cat_counts)]
  
  # Plot
  p <- ggplot() +
    geom_sf(data = merged, aes(fill = Category), 
            color = "black", linewidth = 0.3) +
    geom_sf(data = boundaries, fill = NA, 
            color = "black", linewidth = 0.8) +
    scale_fill_manual(
      values = colors_filtered,
      labels = legend_labels,
      name = "max %"
    ) +
    labs(title = paste0("Rainfall ", months, "-month window")) +
    theme_void() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
      legend.position = "right",
      legend.background = element_rect(fill = "white", color = "black"),
      legend.key = element_rect(color = "black")
    )
  
  # Save plot
  ggsave(
    filename = paste0("rainfall_", months, "_month_window_max_percentage.png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  # Display plot
  print(p)
}

```


::: {.callout-note title="Output" icon="false"}

```{R}
#| message: false
#| echo: false
#| eval: true
# ===== Function: Categorize rainfall =====
categorize <- function(val) {
  if (is.na(val)) {
    return("No data")
  } else if (val < 60) {
    return("<60")
  } else if (val >= 60 && val < 70) {
    return("60-<70")
  } else if (val >= 70 && val < 80) {
    return("70-<80")
  } else if (val >= 80 && val < 90) {
    return("80-<90")
  } else if (val >= 90 && val <= 95) {
    return("90-95")
  } else {
    return("No data")
  }
}

# ===== Define colors using tab10 palette =====
colors <- c(
  "<60" = "#4E79A7",      # Blue (tab10 color 0)
  "60-<70" = "#F28E2B",   # Orange (tab10 color 1)
  "70-<80" = "#E15759",   # Red (tab10 color 2)
  "80-<90" = "#59A14F",   # Green (tab10 color 4)
  "90-95" = "#EDC948",    # Yellow (tab10 color 5)
  "No data" = "white"
)

# ===== Boundaries for chiefdoms =====
boundaries <- merged %>%
  group_by(FIRST_DNAM) %>%
  summarise(geometry = st_union(geometry))

# ===== Loop for 3, 4, and 5-month windows =====
month_windows <- list(
  list(months = 3, colname = "max_3_month_pct"),
  list(months = 4, colname = "max_4_month_pct"),
  list(months = 5, colname = "max_5_month_pct")
)

for (window in month_windows) {
  months <- window$months
  colname <- window$colname
  
  # Create category column
  merged$Category <- sapply(merged[[colname]], categorize)
  
  # Convert Category to factor with specific order
  merged$Category <- factor(merged$Category, 
                            levels = c("<60", "60-<70", "70-<80", 
                                      "80-<90", "90-95", "No data"))
  
  # Count categories for legend (excluding zero counts)
  cat_counts <- table(merged$Category)
  cat_counts <- cat_counts[cat_counts > 0]  # Remove categories with 0 count
  
  # Create labels with counts
  legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
  names(legend_labels) <- names(cat_counts)
  
  # Filter colors to only include categories that exist
  colors_filtered <- colors[names(colors) %in% names(cat_counts)]
  
  # Plot
  p <- ggplot() +
    geom_sf(data = merged, aes(fill = Category), 
            color = "black", linewidth = 0.3) +
    geom_sf(data = boundaries, fill = NA, 
            color = "black", linewidth = 0.8) +
    scale_fill_manual(
      values = colors_filtered,
      labels = legend_labels,
      name = "max %"
    ) +
    labs(title = paste0("Rainfall ", months, "-month window")) +
    theme_void() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
      legend.position = "right",
      legend.background = element_rect(fill = "white", color = "black"),
      legend.key = element_rect(color = "black")
    )
  
  # Save plot
  ggsave(
    filename = paste0("rainfall_", months, "_month_window_max_percentage.png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  # Display plot
  print(p)
}
```

:::

**To adapt the code:**

- Do not change anything in the code 


### Step 5: Maximum month window

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: true
#| code-summary: "Show the code"
# ===== 4. Function: Recode months =====
recode_month <- function(val) {
  month_map <- c(
    "3" = "March", "4" = "April", "5" = "May", "6" = "June", 
    "7" = "July", "8" = "August", "9" = "September", 
    "10" = "October", "11" = "November"
  )
  if (is.na(val)) {
    return("No data")
  }
  result <- month_map[as.character(val)]
  if (is.na(result)) {
    return(as.character(val))
  }
  return(result)
}

# ===== 5. Color palette (Tableau 10) =====
colors <- c(
  "March" = "#4E79A7",      # Blue (tab10 color 0)
  "April" = "#F28E2B",      # Orange (tab10 color 1)
  "May" = "#E15759",        # Red (tab10 color 2)
  "June" = "#AF7AA1",       # Mauve (tab10 color 8 alternative)
  "July" = "#59A14F",       # Green (tab10 color 4)
  "August" = "#EDC948",     # Yellow (tab10 color 5)
  "September" = "#B07AA1",  # Purple (tab10 color 6)
  "October" = "#9C755F",    # Brown (tab10 color 9)
  "November" = "#76B7B2",   # Cyan (tab10 color 3)
  "No data" = "white"
)

# ===== 6. Boundaries for FIRST_DNAM =====
boundaries <- merged %>%
  group_by(FIRST_DNAM) %>%
  summarise(geometry = st_union(geometry))

# ===== 7. Month-window columns to loop over =====
month_windows <- list(
  list(months = 3, colname = "max_3_month_start"),
  list(months = 4, colname = "max_4_month_start"),
  list(months = 5, colname = "max_5_month_start")
)

# ===== 8. Loop for plotting =====
for (window in month_windows) {
  months <- window$months
  colname <- window$colname
  
  # Recode numeric month to names
  merged$Category <- sapply(merged[[colname]], recode_month)
  
  # Convert Category to factor with specific order
  month_order <- c("March", "April", "May", "June", "July", 
                   "August", "September", "October", "November", "No data")
  merged$Category <- factor(merged$Category, levels = month_order)
  
  # Count categories (excluding zero counts)
  cat_counts <- table(merged$Category)
  cat_counts <- cat_counts[cat_counts > 0]
  
  # Create labels with counts
  legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
  names(legend_labels) <- names(cat_counts)
  
  # Filter colors to only include categories that exist
  colors_filtered <- colors[names(colors) %in% names(cat_counts)]
  
  # Plot
  p <- ggplot() +
    geom_sf(data = merged, aes(fill = Category), 
            color = "black", linewidth = 0.3) +
    geom_sf(data = boundaries, fill = NA, 
            color = "black", linewidth = 0.8) +
    scale_fill_manual(
      values = colors_filtered,
      labels = legend_labels,
      name = paste0(months, "-month start")
    ) +
    labs(title = paste0("Rainfall ", months, "-month window start month")) +
    theme_void() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
      legend.position = "right",
      legend.background = element_rect(fill = "white", color = "black"),
      legend.key = element_rect(color = "black")
    )
  
  # Save plot
  ggsave(
    filename = paste0("rainfall_", months, "_rainfall_09_29_2025.png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  # Display plot
  print(p)
}

```



::: {.callout-note title="Output" icon="false"}

```{R}
#| message: false
#| echo: false
#| eval: true
# ===== 4. Function: Recode months =====
recode_month <- function(val) {
  month_map <- c(
    "3" = "March", "4" = "April", "5" = "May", "6" = "June", 
    "7" = "July", "8" = "August", "9" = "September", 
    "10" = "October", "11" = "November"
  )
  if (is.na(val)) {
    return("No data")
  }
  result <- month_map[as.character(val)]
  if (is.na(result)) {
    return(as.character(val))
  }
  return(result)
}

# ===== 5. Color palette (Tableau 10) =====
colors <- c(
  "March" = "#4E79A7",      # Blue (tab10 color 0)
  "April" = "#F28E2B",      # Orange (tab10 color 1)
  "May" = "#E15759",        # Red (tab10 color 2)
  "June" = "#AF7AA1",       # Mauve (tab10 color 8 alternative)
  "July" = "#59A14F",       # Green (tab10 color 4)
  "August" = "#EDC948",     # Yellow (tab10 color 5)
  "September" = "#B07AA1",  # Purple (tab10 color 6)
  "October" = "#9C755F",    # Brown (tab10 color 9)
  "November" = "#76B7B2",   # Cyan (tab10 color 3)
  "No data" = "white"
)

# ===== 6. Boundaries for FIRST_DNAM =====
boundaries <- merged %>%
  group_by(FIRST_DNAM) %>%
  summarise(geometry = st_union(geometry))

# ===== 7. Month-window columns to loop over =====
month_windows <- list(
  list(months = 3, colname = "max_3_month_start"),
  list(months = 4, colname = "max_4_month_start"),
  list(months = 5, colname = "max_5_month_start")
)

# ===== 8. Loop for plotting =====
for (window in month_windows) {
  months <- window$months
  colname <- window$colname
  
  # Recode numeric month to names
  merged$Category <- sapply(merged[[colname]], recode_month)
  
  # Convert Category to factor with specific order
  month_order <- c("March", "April", "May", "June", "July", 
                   "August", "September", "October", "November", "No data")
  merged$Category <- factor(merged$Category, levels = month_order)
  
  # Count categories (excluding zero counts)
  cat_counts <- table(merged$Category)
  cat_counts <- cat_counts[cat_counts > 0]
  
  # Create labels with counts
  legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
  names(legend_labels) <- names(cat_counts)
  
  # Filter colors to only include categories that exist
  colors_filtered <- colors[names(colors) %in% names(cat_counts)]
  
  # Plot
  p <- ggplot() +
    geom_sf(data = merged, aes(fill = Category), 
            color = "black", linewidth = 0.3) +
    geom_sf(data = boundaries, fill = NA, 
            color = "black", linewidth = 0.8) +
    scale_fill_manual(
      values = colors_filtered,
      labels = legend_labels,
      name = paste0(months, "-month start")
    ) +
    labs(title = paste0("Rainfall ", months, "-month window start month")) +
    theme_void() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
      legend.position = "right",
      legend.background = element_rect(fill = "white", color = "black"),
      legend.key = element_rect(color = "black")
    )
  
  # Save plot
  ggsave(
    filename = paste0("rainfall_", months, "_rainfall_09_29_2025.png"),
    plot = p,
    width = 7,
    height = 5,
    dpi = 300
  )
  
  # Display plot
  print(p)
}
```

:::

**To adapt the code:**

- Do not change anything in the code 


### Step 6: SMC cycles

```{R}
#| message: false
#| echo: true
#| eval: false
#| code-fold: true
#| code-summary: "Show the code"

# Replace NA with "No data" if needed
merged$SMC_cycles[is.na(merged$SMC_cycles)] <- "No data"

# ===== 5. Color palette =====
colors <- c(
  "June - October" = "#4E79A7",    # Blue (Tableau 10)
  "June - September" = "#59A14F",  # Green (Tableau 10)
  "Not Eligible" = "gray80",       # Gray
  "No data" = "white"
)

# ===== 6. Boundaries for FIRST_DNAM =====
boundaries <- merged %>%
  group_by(FIRST_DNAM) %>%
  summarise(geometry = st_union(geometry))

# ===== 7. Convert to factor =====
merged$SMC_cycles <- factor(merged$SMC_cycles, 
                            levels = c("June - October", "June - September", 
                                      "Not Eligible", "No data"))

# ===== 8. Count categories (excluding zero counts) =====
cat_counts <- table(merged$SMC_cycles)
cat_counts <- cat_counts[cat_counts > 0]

# Create labels with counts
legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
names(legend_labels) <- names(cat_counts)

# Filter colors to only include categories that exist
colors_filtered <- colors[names(colors) %in% names(cat_counts)]

# ===== 9. Plot =====
p <- ggplot() +
  geom_sf(data = merged, aes(fill = SMC_cycles), 
          color = "black", linewidth = 0.3) +
  geom_sf(data = boundaries, fill = NA, 
          color = "black", linewidth = 0.8) +
  scale_fill_manual(
    values = colors_filtered,
    labels = legend_labels,
    name = "SMC Cycles"
  ) +
  labs(title = "Seasonal Malaria Chemoprevention (SMC) Cycles") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    legend.position = "right",
    legend.background = element_rect(fill = "white", color = "black"),
    legend.key = element_rect(color = "black")
  )

# Display plot
print(p)

# Save plot
ggsave(
  filename = "smc_cycles_map.png",
  plot = p,
  width = 7,
  height = 5,
  dpi = 300
)

```

::: {.callout-note title="Output" icon="false"}

```{R}
#| message: false
#| echo: false
#| eval: true
# Replace NA with "No data" if needed
merged$SMC_cycles[is.na(merged$SMC_cycles)] <- "No data"

# ===== 5. Color palette =====
colors <- c(
  "June - October" = "#4E79A7",    # Blue (Tableau 10)
  "June - September" = "#59A14F",  # Green (Tableau 10)
  "Not Eligible" = "gray80",       # Gray
  "No data" = "white"
)

# ===== 6. Boundaries for FIRST_DNAM =====
boundaries <- merged %>%
  group_by(FIRST_DNAM) %>%
  summarise(geometry = st_union(geometry))

# ===== 7. Convert to factor =====
merged$SMC_cycles <- factor(merged$SMC_cycles, 
                            levels = c("June - October", "June - September", 
                                      "Not Eligible", "No data"))

# ===== 8. Count categories (excluding zero counts) =====
cat_counts <- table(merged$SMC_cycles)
cat_counts <- cat_counts[cat_counts > 0]

# Create labels with counts
legend_labels <- paste0(names(cat_counts), " (", cat_counts, ")")
names(legend_labels) <- names(cat_counts)

# Filter colors to only include categories that exist
colors_filtered <- colors[names(colors) %in% names(cat_counts)]

# ===== 9. Plot =====
p <- ggplot() +
  geom_sf(data = merged, aes(fill = SMC_cycles), 
          color = "black", linewidth = 0.3) +
  geom_sf(data = boundaries, fill = NA, 
          color = "black", linewidth = 0.8) +
  scale_fill_manual(
    values = colors_filtered,
    labels = legend_labels,
    name = "SMC Cycles"
  ) +
  labs(title = "Seasonal Malaria Chemoprevention (SMC) Cycles") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    legend.position = "right",
    legend.background = element_rect(fill = "white", color = "black"),
    legend.key = element_rect(color = "black")
  )

# Display plot
print(p)

# Save plot
ggsave(
  filename = "smc_cycles_map.png",
  plot = p,
  width = 7,
  height = 5,
  dpi = 300
)
```
:::

**To adapt the code:**

- Do not change anything in the code 


## Summary

This analysis provides a comprehensive framework for determining SMC eligibility based on:

1. **Seasonality assessment**: Using time-block analysis to identify consistent seasonal patterns
2. **Peak period identification**: Determining optimal intervention timing through rolling window analysis
3. **Incidence integration**: Incorporating malaria burden data to refine targeting
4. **Final eligibility**: Combining all criteria to determine SMC-eligible areas and optimal implementation periods

## Full code

```r
# ============================================================================
# SEASONALITY ANALYSIS FOR MALARIA SMC TARGETING
# ============================================================================

# ----------------------------------------------------------------------------
# STEP 1: IMPORT PACKAGES AND DATA
# ----------------------------------------------------------------------------

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

pacman::p_load(
  readxl, dplyr, openxlsx, lubridate, ggplot2, readr, stringr, 
  here, tidyr, gridExtra, knitr, writexl
)

# File path
file_path <- here::here("english/data_r/modeled", "chirps_data_2015_2023_lastest.xls")

# Load your data
data <- readxl::read_excel(file_path)

# ----------------------------------------------------------------------------
# STEP 2: CONFIGURE ANALYSIS PARAMETERS
# ----------------------------------------------------------------------------

# Column names required in the dataset
year_column <- "Year"
month_column <- "Month"
value_column <- "mean_rain"
admin_columns <- c("FIRST_DNAM", "FIRST_CHIE")

# Analysis parameters
analysis_start_year <- 2015
analysis_start_month <- 1
seasonality_threshold <- 60

# Output file names
detailed_output <- "detailed_seasonality_results_09_22_2025.xlsx"
yearly_output <- "yearly_analysis_summary.xlsx"
location_output <- "location_seasonality_summary.xlsx"

# ----------------------------------------------------------------------------
# STEP 3: PREPARE DATA FOR ANALYSIS
# ----------------------------------------------------------------------------

# Check if required columns exist
required_cols <- c(year_column, month_column, value_column, admin_columns)
missing_cols <- required_cols[!required_cols %in% colnames(data)]
if (length(missing_cols) > 0) {
  stop(paste("Missing columns:", paste(missing_cols, collapse = ", ")))
}

# Filter data and ensure month is numeric
filtered_data <- data |>
  dplyr::filter(
    !is.na(!!sym(year_column)) & 
    !is.na(!!sym(month_column)) & 
    !!sym(year_column) >= analysis_start_year
  ) |>
  dplyr::mutate(Month = as.numeric(!!sym(month_column)))

# Create combined grouping variable from multiple admin unit columns
if (length(admin_columns) == 1) {
  filtered_data$admin_group <- filtered_data[[admin_columns[1]]]
} else {
  filtered_data <- filtered_data |>
    dplyr::mutate(
      admin_group = paste(!!!syms(admin_columns), sep = " | ")
    )
}

# Calculate data span and validate minimum requirements
available_years <- sort(unique(filtered_data[[year_column]]))
data_span_years <- length(available_years)

if (data_span_years < 6) {
  stop(paste(
    "Insufficient data: Analysis requires at least 6 years of data, but only", 
    data_span_years, "years found."
  ))
}

num_complete_years <- data_span_years - 1
total_num_blocks <- num_complete_years * 12

# Display data summary
cat("Analysis period:", min(available_years), "-", max(available_years), "\n")
cat("Total blocks to analyze:", total_num_blocks, "\n")

# ----------------------------------------------------------------------------
# STEP 4: GENERATE ROLLING TIME BLOCKS
# ----------------------------------------------------------------------------

# Create month names for labels
month_names <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                 "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

# Generate all time blocks
blocks <- data.frame()
current_year <- analysis_start_year
current_month <- analysis_start_month

for (i in 1:total_num_blocks) {
  # 4-month period
  start_4m_year <- current_year
  start_4m_month <- current_month
  end_4m_year <- current_year
  end_4m_month <- current_month + 3
  
  if (end_4m_month > 12) {
    end_4m_year <- end_4m_year + 1
    end_4m_month <- end_4m_month - 12
  }
  
  # 12-month period  
  start_12m_year <- current_year
  start_12m_month <- current_month
  end_12m_year <- current_year
  end_12m_month <- current_month + 11
  
  if (end_12m_month > 12) {
    end_12m_year <- end_12m_year + 1
    end_12m_month <- end_12m_month - 12
  }
  
  # Create date range label
  date_range <- paste0(
    month_names[start_4m_month], " ", start_4m_year, "-",
    month_names[end_4m_month], " ", end_4m_year
  )
  
  # Store block information
  blocks <- rbind(blocks, data.frame(
    block_number = i,
    start_4m_year = start_4m_year,
    start_4m_month = start_4m_month,
    end_4m_year = end_4m_year,
    end_4m_month = end_4m_month,
    start_12m_year = start_12m_year,
    start_12m_month = start_12m_month,
    end_12m_year = end_12m_year,
    end_12m_month = end_12m_month,
    date_range = date_range
  ))
  
  # Move to next month
  current_month <- current_month + 1
  if (current_month > 12) {
    current_month <- 1
    current_year <- current_year + 1
  }
}

cat("Generated", nrow(blocks), "rolling time blocks\n")

# ----------------------------------------------------------------------------
# STEP 5: CALCULATE SEASONALITY FOR EACH BLOCK
# ----------------------------------------------------------------------------

# Initialize results dataframe
detailed_results <- data.frame()

# Get unique administrative groups
admin_groups <- unique(filtered_data$admin_group)

# Loop through each administrative unit
for (admin_unit in admin_groups) {
  # Filter data for this administrative unit
  unit_data <- filtered_data |>
    dplyr::filter(admin_group == admin_unit)
  
  # Loop through each time block
  for (i in 1:nrow(blocks)) {
    block <- blocks[i, ]
    
    # Create year-month values for comparison
    unit_data_ym <- unit_data[[year_column]] * 12 + unit_data$Month
    
    # Calculate 4-month window
    start_4m_ym <- block$start_4m_year * 12 + block$start_4m_month
    end_4m_ym <- block$end_4m_year * 12 + block$end_4m_month
    
    data_4m <- unit_data |>
      dplyr::filter(
        unit_data_ym >= start_4m_ym & unit_data_ym <= end_4m_ym
      )
    total_4m <- sum(data_4m[[value_column]], na.rm = TRUE)
    
    # Calculate 12-month window
    start_12m_ym <- block$start_12m_year * 12 + block$start_12m_month
    end_12m_ym <- block$end_12m_year * 12 + block$end_12m_month
    
    data_12m <- unit_data |>
      dplyr::filter(
        unit_data_ym >= start_12m_ym & unit_data_ym <= end_12m_ym
      )
    total_12m <- sum(data_12m[[value_column]], na.rm = TRUE)
    
    # Calculate seasonality percentage
    percent_seasonality <- ifelse(
      total_12m > 0, 
      (total_4m / total_12m) * 100, 
      0
    )
    is_seasonal <- as.numeric(percent_seasonality >= seasonality_threshold)
    
    # Create result row
    result_row <- data.frame(
      Block = i,
      DateRange = block$date_range,
      Total_4M = total_4m,
      Total_12M = total_12m,
      Percent_Seasonality = round(percent_seasonality, 2),
      Seasonal = is_seasonal,
      stringsAsFactors = FALSE
    )
    
    # Add administrative columns
    if (length(admin_columns) > 1) {
      admin_parts <- strsplit(admin_unit, " \\| ")[[1]]
      for (j in seq_along(admin_columns)) {
        if (j <= length(admin_parts)) {
          result_row[[admin_columns[j]]] <- admin_parts[j]
        } else {
          result_row[[admin_columns[j]]] <- NA
        }
      }
    } else {
      result_row[[admin_columns[1]]] <- admin_unit
    }
    
    detailed_results <- rbind(detailed_results, result_row)
  }
}

# Save results
writexl::write_xlsx(detailed_results, detailed_output)

# Display preview
knitr::kable(head(detailed_results), caption = "Preview of Detailed Block Results")

# ----------------------------------------------------------------------------
# STEP 6: GENERATE YEARLY SUMMARY
# ----------------------------------------------------------------------------

# Extract start year from DateRange
detailed_results$StartYear <- sapply(detailed_results$DateRange, function(x) {
  parts <- strsplit(x, "-")[[1]]
  first_part <- trimws(parts[1])
  as.numeric(substr(first_part, nchar(first_part) - 3, nchar(first_part)))
})

# Group by administrative columns and year
yearly_summary <- detailed_results |>
  dplyr::group_by(dplyr::across(dplyr::all_of(admin_columns)), StartYear) |>
  dplyr::summarise(
    Year = dplyr::first(StartYear),
    SeasonalCount = sum(Seasonal, na.rm = TRUE),
    total_blocks_in_year = 12,
    at_least_one_seasonal_block = as.numeric(SeasonalCount > 0),
    .groups = 'drop'
  ) |>
  dplyr::mutate(
    year_period = paste0(
      "(Jan ", Year, "-Apr ", Year, ", Dec ", Year, "-Mar ", Year + 1, ")"
    )
  ) |>
  dplyr::select(
    Year, 
    dplyr::all_of(admin_columns), 
    year_period, 
    total_blocks_in_year, 
    at_least_one_seasonal_block
  ) |>
  dplyr::arrange(Year, dplyr::across(dplyr::all_of(admin_columns)))

# Save results
writexl::write_xlsx(yearly_summary, yearly_output)

# Display results
knitr::kable(
  tail(yearly_summary, 10), 
  caption = "Yearly Seasonality Summary (Last 10 rows)"
)

# ----------------------------------------------------------------------------
# STEP 7: LOCATION-LEVEL SEASONALITY CLASSIFICATION
# ----------------------------------------------------------------------------

# Group by all administrative columns and calculate seasonality classification
location_summary <- yearly_summary |>
  dplyr::group_by(dplyr::across(dplyr::all_of(admin_columns))) |>
  dplyr::summarise(
    SeasonalYears = sum(at_least_one_seasonal_block, na.rm = TRUE),
    TotalYears = dplyr::n(),
    .groups = 'drop'
  ) |>
  dplyr::mutate(
    Seasonality = ifelse(
      SeasonalYears == TotalYears, 
      "Seasonal", 
      "Not Seasonal"
    )
  ) |>
  dplyr::arrange(dplyr::across(dplyr::all_of(admin_columns)))

# Save results
writexl::write_xlsx(location_summary, location_output)

# Display results
knitr::kable(
  head(location_summary, 10), 
  caption = "Location Seasonality Classification"
)

# ============================================================================
# ANALYSIS PHASE 3: PEAK PERIOD ANALYSIS
# ============================================================================

# ----------------------------------------------------------------------------
# STEP 8: RAINFALL PEAK ANALYSIS SETUP
# ----------------------------------------------------------------------------

# Peak analysis configuration
INPUT_FILE <- here::here("english/data_r/modeled", "chirps_data_2015_2023_lastest.xls")
PEAK_ANALYSIS_OUTPUT <- "rainfall_max_percentages_by_location.xlsx"

# Analysis time range
PEAK_ANALYSIS_START_YEAR <- 2018
PEAK_ANALYSIS_END_YEAR <- 2023

# Column mappings
LOCATION_COL <- c("FIRST_DNAM", "FIRST_CHIE")
RAINFALL_COL <- "mean_rain"
YEAR_COL <- "Year"
MONTH_COL <- "Month"

# ----------------------------------------------------------------------------
# STEP 9: LOAD AND PROCESS PEAK ANALYSIS DATA
# ----------------------------------------------------------------------------

# Load data for peak analysis
df <- readxl::read_excel(INPUT_FILE)

# Filter to analysis period
df <- df |> 
  dplyr::filter(
    !!sym(YEAR_COL) >= PEAK_ANALYSIS_START_YEAR & 
    !!sym(YEAR_COL) <= PEAK_ANALYSIS_END_YEAR
  )

# Pivot data - each month + location is a row, columns are years
df_pivot <- df |>
  dplyr::select(
    dplyr::all_of(LOCATION_COL), 
    !!sym(MONTH_COL), 
    !!sym(YEAR_COL), 
    !!sym(RAINFALL_COL)
  ) |>
  tidyr::pivot_wider(
    names_from = !!sym(YEAR_COL),
    values_from = !!sym(RAINFALL_COL),
    names_sort = TRUE
  )

# Calculate mean rainfall across years
year_columns <- as.character(PEAK_ANALYSIS_START_YEAR:PEAK_ANALYSIS_END_YEAR)
df_pivot <- df_pivot |>
  dplyr::rowwise() |>
  dplyr::mutate(
    Mean = mean(dplyr::c_across(dplyr::all_of(year_columns)), na.rm = TRUE)
  ) |>
  dplyr::ungroup()

# ----------------------------------------------------------------------------
# STEP 10: GENERATE 3-MONTH ROLLING WINDOWS
# ----------------------------------------------------------------------------

# 3-month windows for each starting month
w3_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(3, 4, 5)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 3, window_size = 3)

w4_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(4, 5, 6)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 4, window_size = 3)

w5_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(5, 6, 7)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 5, window_size = 3)

w6_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(6, 7, 8)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 6, window_size = 3)

w7_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(7, 8, 9)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 7, window_size = 3)

w8_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(8, 9, 10)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 8, window_size = 3)

w9_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(9, 10, 11)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 9, window_size = 3)

w10_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(10, 11, 12)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 10, window_size = 3)

w11_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(11, 12, 1)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 11, window_size = 3)

w12_3 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(12, 1, 2)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 12, window_size = 3)

# ----------------------------------------------------------------------------
# STEP 11: GENERATE 4-MONTH ROLLING WINDOWS
# ----------------------------------------------------------------------------

# 4-month windows for each starting month
w3_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(3, 4, 5, 6)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 3, window_size = 4)

w4_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(4, 5, 6, 7)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 4, window_size = 4)

w5_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(5, 6, 7, 8)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 5, window_size = 4)

w6_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(6, 7, 8, 9)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 6, window_size = 4)

w7_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(7, 8, 9, 10)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 7, window_size = 4)

w8_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(8, 9, 10, 11)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 8, window_size = 4)

w9_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(9, 10, 11, 12)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 9, window_size = 4)

w10_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(10, 11, 12, 1)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 10, window_size = 4)

w11_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(11, 12, 1, 2)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 11, window_size = 4)

w12_4 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(12, 1, 2, 3)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 12, window_size = 4)

# ----------------------------------------------------------------------------
# STEP 12: GENERATE 5-MONTH ROLLING WINDOWS
# ----------------------------------------------------------------------------

# 5-month windows for each starting month
w3_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(3, 4, 5, 6, 7)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 3, window_size = 5)

w4_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(4, 5, 6, 7, 8)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 4, window_size = 5)

w5_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(5, 6, 7, 8, 9)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 5, window_size = 5)

w6_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(6, 7, 8, 9, 10)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 6, window_size = 5)

w7_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(7, 8, 9, 10, 11)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 7, window_size = 5)

w8_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(8, 9, 10, 11, 12)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 8, window_size = 5)

w9_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(9, 10, 11, 12, 1)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 9, window_size = 5)

w10_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(10, 11, 12, 1, 2)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 10, window_size = 5)

w11_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(11, 12, 1, 2, 3)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 11, window_size = 5)

w12_5 <- df_pivot |>
  dplyr::filter(!!sym(MONTH_COL) %in% c(12, 1, 2, 3, 4)) |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(rainfall_mean = sum(Mean, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(start_month = 12, window_size = 5)

# ----------------------------------------------------------------------------
# STEP 13: COMBINE ALL WINDOWS
# ----------------------------------------------------------------------------

# Combine all windows into one DataFrame
all_windows <- dplyr::bind_rows(
  w3_3, w3_4, w3_5,
  w4_3, w4_4, w4_5,
  w5_3, w5_4, w5_5,
  w6_3, w6_4, w6_5,
  w7_3, w7_4, w7_5,
  w8_3, w8_4, w8_5,
  w9_3, w9_4, w9_5,
  w10_3, w10_4, w10_5,
  w11_3, w11_4, w11_5,
  w12_3, w12_4, w12_5
)

# ----------------------------------------------------------------------------
# STEP 14: RESHAPE AND CALCULATE PERCENTAGES
# ----------------------------------------------------------------------------

# Pivot wider so each window size is a column
final_result <- all_windows |>
  tidyr::pivot_wider(
    names_from = window_size,
    values_from = rainfall_mean,
    names_glue = "window_{window_size}_month_mean"
  )

# Calculate annual total rainfall for each location
annual_total <- df_pivot |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::summarise(annual_total = sum(Mean, na.rm = TRUE), .groups = "drop")

# Merge annual totals and calculate percentages
final_result <- final_result |>
  dplyr::left_join(annual_total, by = LOCATION_COL) |>
  dplyr::mutate(
    window_3_month_pct = ifelse(
      annual_total == 0, 
      0, 
      (window_3_month_mean / annual_total) * 100
    ),
    window_4_month_pct = ifelse(
      annual_total == 0, 
      0, 
      (window_4_month_mean / annual_total) * 100
    ),
    window_5_month_pct = ifelse(
      annual_total == 0, 
      0, 
      (window_5_month_mean / annual_total) * 100
    )
  )

# ----------------------------------------------------------------------------
# STEP 15: FIND MAXIMUM PERCENTAGES
# ----------------------------------------------------------------------------

# Find maximum percentages for each window size
max_3_month_details <- final_result |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::slice_max(window_3_month_pct, n = 1, with_ties = FALSE) |>
  dplyr::select(
    dplyr::all_of(LOCATION_COL), 
    max_3_month_pct = window_3_month_pct, 
    max_3_month_start = start_month
  ) |>
  dplyr::ungroup()

max_4_month_details <- final_result |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::slice_max(window_4_month_pct, n = 1, with_ties = FALSE) |>
  dplyr::select(
    dplyr::all_of(LOCATION_COL), 
    max_4_month_pct = window_4_month_pct, 
    max_4_month_start = start_month
  ) |>
  dplyr::ungroup()

max_5_month_details <- final_result |>
  dplyr::group_by(dplyr::across(dplyr::all_of(LOCATION_COL))) |>
  dplyr::slice_max(window_5_month_pct, n = 1, with_ties = FALSE) |>
  dplyr::select(
    dplyr::all_of(LOCATION_COL), 
    max_5_month_pct = window_5_month_pct, 
    max_5_month_start = start_month
  ) |>
  dplyr::ungroup()

# ----------------------------------------------------------------------------
# STEP 16: CREATE CONSOLIDATED PEAK SUMMARY
# ----------------------------------------------------------------------------

# Merge all maximum details
max_summary <- max_3_month_details |>
  dplyr::left_join(max_4_month_details, by = LOCATION_COL) |>
  dplyr::left_join(max_5_month_details, by = LOCATION_COL)

# ----------------------------------------------------------------------------
# STEP 17: SMC WINDOW SELECTION LOGIC
# ----------------------------------------------------------------------------

# Helper data for month conversion
month_names_full <- c(
  "January", "February", "March", "April", "May", "June",
  "July", "August", "September", "October", "November", "December"
)

# Apply SMC window selection criteria
max_summary <- max_summary |>
  dplyr::rowwise() |>
  dplyr::mutate(
    difference_5mo_vs_4mo_percent = max_5_month_pct - max_4_month_pct,
    SMC_window_size_selected = ifelse(difference_5mo_vs_4mo_percent > 10, 5, 4),
    best_start_month = dplyr::case_when(
      SMC_window_size_selected == 4 ~ max_4_month_start,
      SMC_window_size_selected == 5 ~ max_5_month_start,
      TRUE ~ NA_real_
    ),
    end_month_num = ((best_start_month - 1 + SMC_window_size_selected - 1) %% 12) + 1,
    SMC_cycles = paste0(
      month_names_full[best_start_month], 
      " - ", 
      month_names_full[end_month_num]
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::select(-end_month_num)

# Save peak analysis results
openxlsx::write.xlsx(max_summary, PEAK_ANALYSIS_OUTPUT, rowNames = FALSE)

# Display results
knitr::kable(
  tail(max_summary, 10), 
  caption = "Peak Analysis Results (Last 10 locations)"
)

# ============================================================================
# ANALYSIS PHASE 4: FINAL SMC ELIGIBILITY DETERMINATION
# ============================================================================

# ----------------------------------------------------------------------------
# STEP 18: CONFIGURE FINAL ANALYSIS PARAMETERS
# ----------------------------------------------------------------------------

# Final analysis configuration
incidence_file <- here::here("english/data_r/modeled", "incidence.xlsx")
FINAL_SMC_OUTPUT <- "final_SMC_eligibility.xlsx"

# SMC Eligibility criteria
SEASONALITY_REQUIRED <- "Seasonal"
INCIDENCE_THRESHOLD <- 250

# Column names
SEASONALITY_COL <- "Seasonality"
INCIDENCE_COL <- "incidence"

# ----------------------------------------------------------------------------
# STEP 19: LOAD INCIDENCE DATA AND MERGE ALL RESULTS
# ----------------------------------------------------------------------------

# Load incidence data
incidence_data <- readxl::read_excel(incidence_file)

# Merge all datasets: seasonality classification + peak timing + incidence
final_smc_data <- location_summary |>
  dplyr::left_join(max_summary, by = LOCATION_COL) |>
  dplyr::left_join(incidence_data, by = LOCATION_COL)

# ----------------------------------------------------------------------------
# STEP 20: APPLY FINAL SMC ELIGIBILITY CRITERIA
# ----------------------------------------------------------------------------

# Determine final SMC eligibility and cycles
final_output <- final_smc_data |>
  dplyr::mutate(
    SMC_cycles = dplyr::case_when(
      .data[[SEASONALITY_COL]] == SEASONALITY_REQUIRED & 
      .data[[INCIDENCE_COL]] > INCIDENCE_THRESHOLD ~ SMC_cycles,
      TRUE ~ "Not Eligible"
    )
  ) |>
  dplyr::arrange(dplyr::across(dplyr::all_of(LOCATION_COL)))

# Save final results
openxlsx::write.xlsx(final_output, FINAL_SMC_OUTPUT, rowNames = FALSE)

# Display final summary
knitr::kable(head(final_output, 10), caption = "Final SMC Eligibility Results")

# Generate summary statistics
smc_summary <- final_output |>
  dplyr::count(SMC_cycles, name = "Number_of_Locations") |>
  dplyr::arrange(desc(Number_of_Locations))

knitr::kable(smc_summary, caption = "SMC Eligibility Summary by Cycle")

# ============================================================================
# END OF ANALYSIS
# ============================================================================

cat("\n=== Analysis Complete ===\n")
cat("Output files created:\n")
cat("1.", detailed_output, "\n")
cat("2.", yearly_output, "\n")
cat("3.", location_output, "\n")
cat("4.", PEAK_ANALYSIS_OUTPUT, "\n")
cat("5.", FINAL_SMC_OUTPUT, "\n")
```
