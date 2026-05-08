# Source the environment and utility functions script to ensure all necessary libraries
# and previously defined utility functions are available.
source("scripts/00_initialize_environment.R")
source("scripts/utils.R")

# Load initial processed data from .rds file to ensure all data processing is performed on up-to-date and clean data.
bp_data <- readRDS("data/processed/bp_data_processed.rds")

referral_data <- readRDS("data/processed/referral_data_processed.rds")

demographics <- read_csv("data/processed/filtered_demographic_data.csv")

# Preparing a key for joining that takes the last referral before the BP measurement
bp_data <- bp_data %>%
  arrange(external_id, date)

referral_data <- referral_data %>%
  arrange(external_id, date_referral_created)

# Extracting the earliest referral date for each patient
first_referral_dates <- referral_data %>%
  group_by(external_id) %>%
  summarise(first_referral_date = min(date_referral_created, na.rm = TRUE)) %>%
  ungroup()

# Merging with BP data to find the baseline BP measurement
baseline_bp_data <- bp_data %>%
  left_join(first_referral_dates, by = "external_id") %>%
  # Filter to get BP measurements before the first referral date
  filter(date <= first_referral_date) %>%
  group_by(external_id) %>%
  # Finding the maximum date which is closest to the referral date
  mutate(closest_date = max(date)) %>%
  # Keeping all measurements from the closest date
  filter(date == closest_date) %>%
  # Calculate the difference in days between the closest BP date and the first referral date
  mutate(days_diff = first_referral_date - closest_date) %>%
  ungroup()

descriptive_stats <- baseline_bp_data %>%
  summarise(
    Count = n(),
    Mean = mean(days_diff, na.rm = TRUE),
    Median = median(days_diff, na.rm = TRUE),
    Min = min(days_diff, na.rm = TRUE),
    Max = max(days_diff, na.rm = TRUE),
    SD = sd(days_diff, na.rm = TRUE),
    IQR = IQR(days_diff, na.rm = TRUE)
  )

# Print the statistics
print(descriptive_stats)

# 797 patients
patients_within_3_months <- baseline_bp_data %>%
  filter(days_diff <= 90) %>%
#  summarise(total_patients = n_distinct(external_id))

multiple_BP_readings <- patients_within_3_months %>%
group_by(external_id, date) %>%
filter(n() > 1) %>%
ungroup()








