# Utility Functions (utils.R)

# Calculate duration between two dates
calculate_duration <- function(earliest_date, latest_date) {
  tryCatch({
    duration <- as.numeric(difftime(as.Date(latest_date), as.Date(earliest_date), units = "days"))
    return(duration)
  }, error = function(e) {
    return(NA)
  })
}

# Clean invalid POSIX timestamps
clean_invalid_timestamps <- function(df, timestamp_cols, invalid_cutoff = "1900-01-01") {
  cutoff <- as.POSIXct(invalid_cutoff)
  for (col in timestamp_cols) {
    df[[col]] <- replace(df[[col]], df[[col]] < cutoff, as.POSIXct(NA))
  }
  return(df)
}

# Extract and clean reason fields into long format
create_long_reason_df <- function(df) {
  df %>%
    select(
      external_id,
      service_type,
      date_referral_created,
      held_in_review_reason,
      recalled_reason,
      declined_reason,
      outcome_description
    ) %>%
    pivot_longer(
      cols = c(held_in_review_reason, recalled_reason, declined_reason, outcome_description),
      names_to = "field",
      values_to = "text"
    ) %>%
    filter(!is.na(text)) %>%
    mutate(
      text_clean = text %>%
        str_to_lower() %>%
        str_replace_all("[^a-z\\s]", "") %>%
        str_squish()
    )
}

# Add flags for non-missing reasons
add_reason_flags <- function(df) {
  df %>%
    mutate(
      held_in_review_flag = as.integer(!is.na(held_in_review_reason)),
      recalled_flag       = as.integer(!is.na(recalled_reason)),
      declined_flag       = as.integer(!is.na(declined_reason))
    )
}