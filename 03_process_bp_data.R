# Script Name: 03_process_bp_data.R
# Description: This script processes blood pressure data by applying specific cleaning,
#              normalization, and summarization steps.
# Inputs: Raw BP data from '01_load_data.R'
# Outputs: Cleaned and summarized BP data for further analysis
# Dependencies: Requires that '01_load_data.R' has been run successfully to provide input data.

# Load environment and utility functions
source("scripts/00_initialize_environment.R")
source("scripts/utils.R")

# Load initial processed data from .rds file
bp_data_initial <- readRDS("data/processed/bp_data_initial.rds")

# Function to assign readings to time intervals
assign_to_interval <- function(timestamp) {
  hour <- hour(timestamp)
  if (hour >= 6 & hour < 12) {
    "Morning"
  } else if (hour >= 12 & hour < 18) {
    "Afternoon"
  } else if (hour >= 18 & hour < 24) {
    "Evening"
  } else {
    "Night"
  }
}

# Define the function to further process the BP data
process_bp_data <- function(df) {
  df %>%
    mutate(
      observationtime = as.POSIXct(observationtime, format = "%m/%d/%Y %H:%M"),
      date = as.Date(observationtime),
      time = format(observationtime, "%H:%M:%S"),
      interval = sapply(observationtime, assign_to_interval)
    ) %>%
    group_by(external_id, date, interval) %>%
    summarise(
      reading_count = n(),
      mean_systolic = mean(systolic, na.rm = TRUE),
      mean_diastolic = mean(diastolic, na.rm = TRUE),
      median_systolic = median(systolic, na.rm = TRUE),
      median_diastolic = median(diastolic, na.rm = TRUE),
      latest_systolic = first(systolic),  # First value after sorting by descending time
      latest_diastolic = first(diastolic),  # First value after sorting by descending time
      earliest_time = min(time),
      latest_time = max(time),
      .groups = 'drop'
    ) %>%
    group_by(external_id) %>%
    mutate(reading_sequence = dense_rank(date)) %>%
    ungroup()
}

bp_data_processed <- process_bp_data(bp_data_initial)
print(bp_data_processed)

# Define the path for saving processed files
processed_data_path <- "data/processed"

# Save processed data to the processed folder
saveRDS(bp_data_processed, file.path(processed_data_path, "bp_data_processed.rds"))

write.csv(bp_data_processed, "data/processed/bp_data_processed.csv", row.names = FALSE)


