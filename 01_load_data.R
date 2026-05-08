# Source the environment and utilities script
source("scripts/00_initialize_environment.R")
source("scripts/utils.R")

# Function to load and process BP data
load_and_process_bp_data <- function() {
  post_bp <- load_general_data("BPReadings", "PostImplementation")
  pre_bp <- load_general_data("BPReadings", "PreImplementation")
  combined_bp <- rbind(post_bp, pre_bp)
  combined_bp <- remove_duplicates(combined_bp)
  return(combined_bp)
}

# Function to load and process A1C data
load_and_process_a1c_data <- function() {
  post_a1c <- load_general_data("A1CReadings", "PostImplementation")
  pre_a1c <- load_general_data("A1CReadings", "PreImplementation")
  combined_a1c <- rbind(post_a1c, pre_a1c)
  combined_a1c <- remove_duplicates(combined_a1c)
  return(combined_a1c)
}

# Function to load referral data
load_and_process_referral_data <- function() {
  referral_data <- load_general_data("XXXXXXXXX", "", is_excel = TRUE)
  referral_data$date_referral_created <- as.Date(referral_data$date_referral_created, format = "%m/%d/%Y")
  referral_data$date_referral_closed <- as.Date(as.numeric(as.character(referral_data$date_referral_closed)), origin = "1899-12-30")
  referral_data <- remove_duplicates(referral_data)
  return(referral_data)
}

# Execute processing functions and store results
bp_data_processed <- load_and_process_bp_data()
a1c_data_processed <- load_and_process_a1c_data()
referral_data_processed <- load_and_process_referral_data()

# Define the path for saving processed files
processed_data_path <- "data/processed"

# Save processed data to the processed folder
saveRDS(bp_data_processed, file.path(processed_data_path, "bp_data_initial.rds"))
saveRDS(a1c_data_processed, file.path(processed_data_path, "a1c_data_initial.rds"))
saveRDS(referral_data_processed, file.path(processed_data_path, "referral_data_initial.rds"))


