# File: 00_initialize_environment.R

# Global variable for the root path initialized to the default directory structure
root_path <- "./data/raw/Received 02-2024"

# Load required packages and set global options
initialize_environment <- function(root_directory = root_path) {
  required_packages <- c("tidyverse", "readxl", "lubridate", "here", "broom")
  
  # Install missing packages
  new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
  if (length(new_packages)) {
    install.packages(new_packages)
  }
  
  # Load libraries and set options
  lapply(required_packages, library, character.only = TRUE)
  options(scipen = 999)  # Prevent scientific notation for more readable numbers
  
  # Assign the root directory globally
  assign("root_path", root_directory, envir = .GlobalEnv)
}

# Initialize environment settings upon script sourcing
initialize_environment()