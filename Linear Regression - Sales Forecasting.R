# //
# PROJECT: E-COMMERCE SALES FORECASTING (DAILY SALES)
# METHOD: LINEAR REGRESSION WITH TIME-SERIES CROSS-VALIDATION
# //



# STEP 1: LOADING REQUIRED LIBRARIES --------------------------------------

if(!require(tidyverse)) install.packages("tidyverse")
if(!require(lubridate)) install.packages("lubridate")
if(!require(zoo))       install.packages("zoo")

library(tidyverse)
library(lubridate)
library(zoo)

# Used 'tidyverse' for data manipulation, 'lubridate' for date handling, 
# and 'zoo' for rolling calculations (if needed).


# STEP 2: LOADING AND CLEANING THE RAW DATA -------------------------------

df <- read.csv("dataset csv.csv", stringsAsFactors = FALSE) #

# Fixing Date Format
# Used 'trimws' to remove any accidental spaces in the text.
# Used 'as.POSIXct' with the specific format "%m/%d/%Y %H:%M" to match the file.
df$order_purchase_timestamp <- as.POSIXct(trimws(df$order_purchase_timestamp), 
                                          format = "%m/%d/%Y %H:%M")

# Filtering for Valid Orders
# Only want orders that were actually delivered.

df_clean <- df %>%
  filter(order_status == "delivered" & !is.na(order_purchase_timestamp)) %>%
  select(order_id, order_purchase_timestamp, product_category_name, payment_value)


# STEP 3: IDENTIFYING TOP 5 PRODUCT CATEGORIES ----------------------------

top_5_categories <- df_clean %>%
  group_by(product_category_name) %>%
  summarise(Total_Revenue = sum(payment_value)) %>%
  arrange(desc(Total_Revenue)) %>%
  slice(1:5) %>%             # Take the top 5 rows
  pull(product_category_name) # Extract just the names as a list

print(top_5_categories)

#[1] "cama_mesa_banho"       
#[2] "beleza_saude"          
#[3] "informatica_acessorios"
#[4] "moveis_decoracao"      
#[5] "relogios_presentes"  


# STEP 4: PREPARING DATA & PERFORMING CROSS-VALIDATION --------------------

# Using "Time-Series Cross-Validation".
# Why?
# Unlike standard CV (shuffling data randomly), we cannot shuffle time.
# We use "Rolling Origin" validation:
#   1. Train on the first 70% of days -> Predict the next 5%
#   2. Train on the first 75% of days -> Predict the next 5%
#   3. Train on the first 80% of days -> Predict the next 5%
#   ... and so on.
# This gives us 5 different "test scores" which we average. This proves the model
# works over different time periods, not just one lucky split.

# Will store the results of our testing here
cv_summary_results <- data.frame()


for(cat_name in top_5_categories) {
  
  # 4.1: AGGREGATING TO DAILY LEVEL
  # Filtering data for just this category
  cat_data <- df_clean %>%
    filter(product_category_name == cat_name) %>%
    mutate(Date = as.Date(order_purchase_timestamp)) %>% # Remove time, keep date
    group_by(Date) %>%
    summarise(Daily_Sales = sum(payment_value), .groups = "drop")
  
  # 4.2: HANDLING MISSING DATES (ZERO SALES) ---
  # Problem is that the data only has rows when a sale occurred.
  # We must create rows for days with $0 sales, or the "Trend" will be wrong.
  full_date_range <- seq(min(cat_data$Date), max(cat_data$Date), by = "day")
  
  cat_data <- cat_data %>%
    complete(Date = full_date_range, fill = list(Daily_Sales = 0))
  
  # 4.3: FEATURE ENGINEERING
  # Created more variables to help the model predict Sales (Y).
  model_data <- cat_data %>%
    mutate(
      # Trend: A simple counter (1, 2, 3...) to capture long-term growth
      Trend = row_number(),
      
      # Day_Name: (Mon, Tue, Wed...) to capture "Weekend vs Weekday" patterns
      Day_Name = wday(Date, label = TRUE),
      
      # Lag_1: Yesterday Sales (Captures short-term momentum)
      Lag_1 = lag(Daily_Sales, 1),
      
      # Lag_7: Sales on this day LAST WEEK (Captures weekly seasonality)
      Lag_7 = lag(Daily_Sales, 7)
    ) %>%
    na.omit() # Dropped the first 7 days because they don't have a "Lag_7"
  
  # 4.4: EXECUTING CROSS-VALIDATION LOOP
  total_days <- nrow(model_data)
  n_folds <- 5
  fold_mapes <- c() # Vector to store the error of each fold
  
  # Looping 5 times to test 5 different splits
  for(i in 0:(n_folds-1)) {
    
    # CALCULATING SPLIT POINTS
    # Starting training size at 70%, increased by 5% each loop
    train_pct <- 0.70 + (i * 0.05) 
    
    cutoff_index <- floor(total_days * train_pct)
    test_end_index <- floor(total_days * (train_pct + 0.05))
    
    # Train and Test slices based on time
    train_data <- model_data[1:cutoff_index, ]
    test_data  <- model_data[(cutoff_index + 1):test_end_index, ]
    
    # Safety check: If we run out of data, skip
    if(nrow(test_data) == 0) next 
    
    # BUILDING MODEL (Validation Only)
    # Using a Linear Model (lm)
    cv_model <- lm(Daily_Sales ~ Trend + Day_Name + Lag_1 + Lag_7, data = train_data)
    
    # PREDICTING ON TEST DATA
    preds <- predict(cv_model, newdata = test_data)
    
    # CALCULATING ACCURACY (Weighted MAPE)
    # Weighted MAPE is better for daily data because it handles days with $0 sales gracefully.
    actuals <- test_data$Daily_Sales
    abs_error <- abs(actuals - preds)
    w_mape <- sum(abs_error) / sum(actuals) * 100
    
    # Storing this fold's score
    fold_mapes <- c(fold_mapes, w_mape)
  }
  
  # Averaging the 5 scores to get the "True" accuracy
  avg_mape <- mean(fold_mapes)
  print(paste("Category:", cat_name, "| Validated Accuracy (MAPE):", round(avg_mape, 2), "%"))
  
  # Saving results
  cv_summary_results <- bind_rows(cv_summary_results, 
                                  data.frame(Category = cat_name, MAPE = avg_mape))
}


# STEP 5: BUILDING FINAL MODELS & PRINTING STATS --------------------------

# We know the model works from above but we need to build final version.
# The cross validation models were for testing, to evaluate if our models work.
# We got the MAPEs which showed our models work.
# For the final report, we retrained the model on 100% of the data to capture the most recent trends. 
# so we can see the Final Coefficients and P-values.


for(cat_name in top_5_categories) {
  
  # Re-creating the dataset for this category (Same steps as above)
  cat_data <- df_clean %>%
    filter(product_category_name == cat_name) %>%
    mutate(Date = as.Date(order_purchase_timestamp)) %>%
    group_by(Date) %>%
    summarise(Daily_Sales = sum(payment_value), .groups = "drop")
  
  full_date_range <- seq(min(cat_data$Date), max(cat_data$Date), by = "day")
  
  cat_data <- cat_data %>%
    complete(Date = full_date_range, fill = list(Daily_Sales = 0))
  
  # Feature Engineering (Same as above)
  final_dataset <- cat_data %>%
    mutate(
      Trend = row_number(),
      Day_Name = wday(Date, label = TRUE),
      Lag_1 = lag(Daily_Sales, 1),
      Lag_7 = lag(Daily_Sales, 7)
    ) %>%
    na.omit()
  
  # BUILDING FINAL MODEL on 100% of data
  final_model <- lm(Daily_Sales ~ Trend + Day_Name + Lag_1 + Lag_7, data = final_dataset)
  
  # PRINTING THE REPORT
  
  print(paste("FINAL MODEL FOR CATEGORY:", cat_name))
  
  
  print(summary(final_model)) 
  
  # Printing the specific Coefficients and P-Values table
  print(summary(final_model)$coefficients)
  print(" ") # Empty line for readability
}
