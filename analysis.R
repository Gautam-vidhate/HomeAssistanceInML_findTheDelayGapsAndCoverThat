# =========================
# R Data Analysis Script
# =========================

# Install required packages (run once)
# install.packages(c("tidyverse", "caret", "ggplot2", "data.table", "randomForest", "e1071"))

# Load libraries
library(readr)
library(dplyr)
library(lubridate)
library(ggplot2)
library(purrr)
library(tidyverse)
library(caret)
library(data.table)
library(randomForest)
library(e1071)

# =========================
# Data Loading and Preprocessing
# =========================

# Set folder path (update this to your data folder)
folder_path <- "C:/Users/Documents/blynk_app"

# List all CSV files in the folder
files <- list.files(folder_path, pattern = "*.csv", full.names = TRUE)

# Read and combine all CSVs into one dataset
df_all <- files %>%
  map_dfr(~ read_csv(.x, show_col_types = FALSE) %>%
            mutate(source_file = basename(.x)))

# Standardize column names
colnames(df_all) <- tolower(colnames(df_all))

# Create timestamp and additional features
df_all <- df_all %>%
  mutate(
    timestamp = as.POSIXct(paste(date, time), format = "%Y-%m-%d %H:%M:%S"),
    message_num = ifelse(message == "ON", 1, 0),
    hour = hour(timestamp),
    day_of_week = wday(timestamp, label = TRUE),
    time_index = as.numeric(difftime(timestamp, min(timestamp), units = "secs")),
    event_type = ifelse(grepl("^M", sensor), "sensor", "app")
  ) %>%
  arrange(timestamp)

# =========================
# Delay Analysis
# =========================

df_delays <- df_all %>%
  arrange(timestamp) %>%
  group_by(source_file) %>%
  mutate(next_app_time = lead(timestamp[event_type == "sensor"])) %>%
  filter(event_type == "sensor") %>%
  mutate(delay_secs = as.numeric(difftime(next_app_time, timestamp, units = "secs")))

# =========================
# Modeling
# =========================

# Select specific sensor for modeling
sensor_id <- "M08"
sensor_data <- df_all %>% filter(sensor == sensor_id)

# Linear model
lm_model <- lm(message_num ~ time_index, data = sensor_data)

# Quadratic model
quad_model <- lm(message_num ~ poly(time_index, 2), data = sensor_data)

# Spline model
spline_model <- smooth.spline(sensor_data$time_index, sensor_data$message_num, spar = 0.7)

# =========================
# Machine Learning Setup
# =========================

# Handle missing values and scale data
all_data <- na.omit(df_all)
all_data <- all_data %>%
  mutate(value_scaled = scale(message_num))

# Train-test split (uncomment when delay column is available)
# set.seed(123)
# trainIndex <- createDataPartition(all_data$delay, p = 0.8, list = FALSE)

print("Analysis complete!")