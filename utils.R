# File: utils.R

# Load data dynamically based on file type and implementation phase
load_general_data <- function(file_prefix, implementation_phase, is_excel = FALSE) {
  # Construct the file path dynamically
  if (tolower(implementation_phase) %in% c("postimplementation", "preimplementation")) {
    file_path <- file.path(root_path, implementation_phase, sprintf("%s%sExternal.csv", implementation_phase, file_prefix))
  } else {
    file_path <- file.path(root_path, sprintf("%s.xlsx", file_prefix))
  }
  
  # Ensure file existence
  if (!file.exists(file_path)) {
    stop("File does not exist: Please check the path and file name - ", file_path)
  }
  
  # Load data based on file extension
  if (is_excel) {
    return(readxl::read_excel(file_path))
  } else {
    return(read.csv(file_path))
  }
}

# Remove duplicate rows from a dataframe
remove_duplicates <- function(data_frame) {
  data_frame[!duplicated(data_frame), ]
}

# Calculate duration between two dates
calculate_duration <- function(earliest_date, latest_date) {
  tryCatch({
    duration <- as.numeric(difftime(as.Date(latest_date), as.Date(earliest_date), units = "days"))
    return(duration)
  }, error = function(e) {
    return(NA)  # Return NA in case of error, handle errors gracefully
  })
}