# Source the environment and utility functions script to ensure all necessary libraries
# and previously defined utility functions are available.
source("scripts/00_initialize_environment.R")
source("scripts/utils.R")

# Load initial processed data from .rds file to ensure all data processing is performed on up-to-date and clean data.
referral_data_initial <- readRDS("data/processed/referral_data_initial.rds")

# Function to calculate referral duration for each referral and overall involvement period for each patient.
# This enhanced dataset includes calculated metrics that can be used for further analysis.
# @param data Data frame containing referral data.
# @return Data frame with added columns for individual referral duration and overall involvement period.
calculate_referral_and_involvement_metrics <- function(data) {
  data %>%
    # Group data by external_id, which likely represents individual patients.
    group_by(external_id) %>%
    # Add new columns:
    mutate(
      # Calculate the duration of each referral. If the referral is closed (date_referral_closed is not NA),
      # calculate the duration from the creation date to the closing date. If it is NA, set duration as NA.
      referral_duration = ifelse(!is.na(date_referral_closed), 
                                 calculate_duration(date_referral_created, date_referral_closed), 
                                 NA),
      # Determine the earliest referral date for the patient, ignoring NA values.
      first_referral_date = min(date_referral_created, na.rm = TRUE),
      # Determine the latest referral date for the patient. Use the closing date if available; otherwise, use the creation date.
      last_referral_date = max(coalesce(date_referral_closed, date_referral_created), na.rm = TRUE),
      # Calculate the overall involvement duration from the first to the last referral date.
      overall_duration = calculate_duration(first_referral_date, last_referral_date)
    )
  # As there's no summarization step, each record retains its specific calculations.
}

# Function to calculate statistics for referrals. It calculates counts and percentages for both overall and completed services.
# @param data Data frame containing referral data.
# @return A list containing two data frames: overall_counts and completed_counts, each with service type, count, and percentage.
calculate_statistics <- function(data) {
  overall_counts <- data %>%
    group_by(service_type) %>%
    summarise(Count = n(), .groups = 'drop') %>%
    mutate(Percentage = (Count / sum(Count)) * 100)
  
  completed_counts <- data %>%
    filter(referral_status == "complete") %>%
    group_by(service_type) %>%
    summarise(Count = n(), .groups = 'drop') %>%
    mutate(Percentage = (Count / sum(Count)) * 100)
  
  list(overall = overall_counts, completed = completed_counts)
}

# Function to subset data after a specific date.
# @param data Data frame containing referral data.
# @param date String representing the cut-off date.
# @return Data frame filtered to include records after the specified date.
subset_data_after_date <- function(data, date) {
  data[data$date_referral_created > as.Date(date), ]
}

# Function to calculate the number of unique patients within the dataset.
# @param data Data frame containing referral data.
# @return Integer count of unique patient IDs.
calculate_unique_patients <- function(data) {
  num_unique_ids <- data %>%
    summarise(unique_patients = n_distinct(external_id)) %>%
    pull(unique_patients)
  return(num_unique_ids)
}

# Process the data for referrals after a specific date to focus analysis on a particular period.
referrals_after_sep20 <- subset_data_after_date(referral_data_initial, "2021-09-20")

# Calculate referral-related statistics and print the results to provide a summary of the data.
stats <- calculate_statistics(referrals_after_sep20)
print("Overall Counts and Percentages:")
print(stats$overall)
print("Completed Counts and Percentages:")
print(stats$completed)

# Calculate and print the number of unique patients to understand the breadth of data coverage.
num_unique_ids <- calculate_unique_patients(referrals_after_sep20)
print(paste("Number of Unique IDs:", num_unique_ids))

# Calculate referral durations and patient involvement metrics.
# This will help in understanding the extent of engagement and the efficiency of referral closures.
metrics <- calculate_referral_and_involvement_metrics(referrals_after_sep20)
print("Referral Duration and Patient Involvement Metrics:")
print(metrics)

# Define the path for saving processed files
processed_data_path <- "data/processed"

# Save processed data to the processed folder
saveRDS(metrics, file.path(processed_data_path, "referral_data_processed.rds"))

write.csv(metrics, "data/processed/referral_data_processed.csv", row.names = FALSE)
