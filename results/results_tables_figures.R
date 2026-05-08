
script_source_path <- "C:/Users/ya383/OneDrive - Drexel University/BSC/Sockolow/Program/scripts"
source(file.path(script_source_path, "utils.R"))

quiet_library <- function(pkgs) {
  new <- pkgs[!(pkgs %in% rownames(installed.packages()))]
  if (length(new)) install.packages(new, quiet = TRUE)
  suppressPackageStartupMessages(invisible(lapply(pkgs, require, character.only = TRUE)))
}

quiet_library(c("tidyverse", "readr", "lubridate", "forcats", "ggplot2", "scales"))

options(scipen = 999)  # prevent scientific notation

paths <- list(
  data_root  = "S:/Epi&Bio/BSC-Front Office 9-2017/restricted/Sockolow/CyncHealth SDOH/data",
  processed  = "S:/Epi&Bio/BSC-Front Office 9-2017/restricted/Sockolow/CyncHealth SDOH/data/processed"
)

processed_rds <- file.path(paths$processed, "referral_data_initial_03272025.rds")
demog_csv     <- file.path(paths$processed, "filtered_demographic_data.csv")
output_dir    <- paths$processed
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# ---- Load data ----
referrals    <- readRDS(processed_rds)
demographics <- readr::read_csv(demog_csv, show_col_types = FALSE)

# Filter data after Jan 1, 2022
referrals_2022 <- referrals %>%
  mutate(date_referral_created = as.Date(date_referral_created)) %>%
  filter(date_referral_created >= as.Date("2022-01-01"))

# Clean invalid timestamps
referrals_2022 <- clean_invalid_timestamps(
  referrals_2022,
  timestamp_cols = c("recalled_at", "declined_at")
)

# Add binary flags for reason presence
ref_flags <- add_reason_flags(referrals_2022)

# Cross-tab of referral outcome flags
ref_crosstab <- ref_flags %>%
  count(
    referral_status,
    outcome_resolution_type,
    held_in_review_flag,
    recalled_flag,
    declined_flag,
    name = "n"
  ) %>%
  arrange(desc(n))

#------------------------------------------------------------------------------
# Define resolved referrals
resolved_keys <- referrals_2022 %>%
  filter(
    referral_status == "complete",
    outcome_resolution_type == "resolved",
    is.na(declined_at),
    is.na(recalled_at)
  ) %>%
  distinct(
    external_id, service_type,
    date_referral_created, date_referral_closed
  ) %>%
  mutate(referral_outcome_label = "resolved")

# Label each referral
ref_2022_labeled <- referrals_2022 %>%
  left_join(
    resolved_keys,
    by = c("external_id", "service_type", "date_referral_created", "date_referral_closed")
  ) %>%
  mutate(
    referral_outcome_label = case_when(
      outcome_resolution_type == "open" ~ "open",
      is.na(referral_outcome_label)    ~ "not resolved",
      TRUE                              ~ "resolved"
    ),
    referral_outcome_binary = case_when(
      referral_outcome_label == "resolved" ~ "resolved",
      TRUE                                 ~ "not resolved"
    )
  ) %>%
  select(
    external_id, service_type,
    date_referral_created, date_referral_closed,
    referral_outcome_label, referral_outcome_binary
  )

# Combine referrals with demographics based on patient ID
referral_demog <- ref_2022_labeled %>%
  left_join(demographics, by = c("external_id" = "patient_id"))

referral_demog <- referral_demog %>%
  mutate(
    created_date = as.Date(date_referral_created),
    closed_date  = as.Date(date_referral_closed)
  ) %>%
  rename(
    patient_id    = external_id,
    service       = service_type,
    outcome       = referral_outcome_label,
    outcome_binary = referral_outcome_binary,
    age           = post_implementation_age,
    race          = post_implementation_race,
    gender        = post_implementation_gender,
    insurance     = post_implementation_insurance,
    insurance_ind = post_implementation_insurance_indicator
  ) %>%
  select(patient_id, service, created_date, closed_date, outcome,
         outcome_binary, age, race, gender, insurance, insurance_ind)

# Get unique patient IDs from referral data
unique_ref_ids <- referral_demog %>%
  distinct(patient_id)

# ---- Define mappings ----
domain_map <- c(
  "Food Assistance"           = "Basic Needs",
  "Housing & Shelter"         = "Basic Needs",
  "Utilities"                 = "Basic Needs",
  "Transportation"            = "Basic Needs",
  "Clothing & Household Goods"= "Basic Needs",
  "Employment"                = "Economic Stability",
  "Income Support"            = "Economic Stability",
  "Money Management"          = "Economic Stability",
  "Benefits Navigation"       = "Economic Stability",
  "Education"                 = "Economic Stability",
  "Physical Health"           = "Health & Well-being",
  "Individual & Family Support" = "Health & Well-being",
  "Social Enrichment"         = "Health & Well-being",
  "Spiritual Enrichment"      = "Health & Well-being",
  "Wellness"                  = "Health & Well-being"
)

timeframe_map <- c(
  "Food Assistance"           = "Short term",
  "Housing & Shelter"         = "Long term",
  "Utilities"                 = "Short term",
  "Transportation"            = "Short term",
  "Clothing & Household Goods"= "Short term",
  "Employment"                = "Long term",
  "Income Support"            = "Long term",
  "Money Management"          = "Short term",
  "Benefits Navigation"       = "Short term",
  "Education"                 = "Long term",
  "Physical Health"           = "Long term",
  "Individual & Family Support" = "Short term",
  "Social Enrichment"         = "Short term",
  "Spiritual Enrichment"      = "Short term",
  "Wellness"                  = "Short term"
)

# ---- Apply mappings to cleaned dataset ----
ref_2022_mapped <- referral_demog %>%
  mutate(
    domain_category    = domain_map[service],
    timeframe_category = timeframe_map[service]
  ) %>%
  relocate(domain_category, timeframe_category, .after = service)

# ---- QA: check for unmapped services ----
ref_2022_mapped %>%
  filter(is.na(domain_category) | is.na(timeframe_category)) %>%
  distinct(service)

ref_2022_mapped <- ref_2022_mapped %>%
  mutate(
    Age_Group = case_when(
      is.na(age)                      ~ NA_character_,
      age < 18                        ~ "Below 18",
      age >= 18 & age < 30            ~ "18-29",
      age >= 30 & age < 45            ~ "30-44",
      age >= 45 & age < 60            ~ "45-59",
      age >= 60 & age < 75            ~ "60-74",
      age >= 75                       ~ "75 and above"
    ),
    Age_Group = factor(
      Age_Group,
      levels = c("Below 18","18-29","30-44","45-59","60-74","75 and above"),
      ordered = TRUE
    )
  )

age_group_summary <- ref_2022_mapped %>%
  group_by(Age_Group) %>%
  summarise(
    Total_Individuals      = n_distinct(patient_id),
    Total_Referrals        = n(),
    Resolved_Referrals     = sum(outcome == "resolved", na.rm = TRUE),
    Mean_Referrals_Initiated_Per_Person = round(Total_Referrals / Total_Individuals, 1),
    Mean_Referrals_Resolved_Per_Person  = round(Resolved_Referrals / Total_Individuals, 1),
    SD_Referrals_Initiated_Per_Person = {
      per_person <- table(patient_id)
      round(sd(as.numeric(per_person)), 1)
    },
    SD_Referrals_Resolved_Per_Person = {
      per_person_resolved <- table(patient_id[outcome == "resolved"])
      round(sd(as.numeric(per_person_resolved)), 1)
    },
    .groups = "drop"
  ) %>%
  mutate(
    Age_Group_Percentage        = round((Total_Individuals / sum(Total_Individuals)) * 100, 1),
    Total_Referrals_Percentage  = round((Total_Referrals / sum(Total_Referrals)) * 100, 1),
    Resolved_Referrals_Percentage = round((Resolved_Referrals / sum(Resolved_Referrals)) * 100, 1)
  )

race_levels <- c(
  "White",
  "American Indian or Alaska Native",
  "Black or African American",
  "Asian",
  "Multiple or Other",
  "Unknown or Declined"
)

race_group_summary <- ref_2022_mapped %>%
  mutate(race = factor(race, levels = race_levels)) %>%
  group_by(race) %>%
  summarise(
    Total_Individuals      = n_distinct(patient_id),
    Total_Referrals        = n(),
    Resolved_Referrals     = sum(outcome == "resolved", na.rm = TRUE),
    
    Mean_Referrals_Initiated_Per_Person = round(Total_Referrals / Total_Individuals, 1),
    Mean_Referrals_Resolved_Per_Person  = round(Resolved_Referrals / Total_Individuals, 1),
    
    SD_Referrals_Initiated_Per_Person = {
      per_person <- table(patient_id)
      round(sd(as.numeric(per_person)), 1)
    },
    SD_Referrals_Resolved_Per_Person = {
      per_person_resolved <- table(patient_id[outcome == "resolved"])
      round(sd(as.numeric(per_person_resolved)), 1)
    },
    .groups = "drop"
  ) %>%
  mutate(
    Race_Percentage              = round((Total_Individuals / sum(Total_Individuals)) * 100, 1),
    Total_Referrals_Percentage   = round((Total_Referrals / sum(Total_Referrals)) * 100, 1),
    Resolved_Referrals_Percentage = round((Resolved_Referrals / sum(Resolved_Referrals)) * 100, 1)
  ) %>%
  arrange(race)

gender_group_summary <- ref_2022_mapped %>%
  group_by(gender) %>%
  summarise(
    Total_Individuals      = n_distinct(patient_id),
    Total_Referrals        = n(),
    Resolved_Referrals     = sum(outcome == "resolved", na.rm = TRUE),
    Mean_Referrals_Initiated_Per_Person = round(Total_Referrals / Total_Individuals, 1),
    Mean_Referrals_Resolved_Per_Person  = round(Resolved_Referrals / Total_Individuals, 1),
    SD_Referrals_Initiated_Per_Person = {
      per_person <- table(patient_id)
      round(sd(as.numeric(per_person)), 1)
    },
    SD_Referrals_Resolved_Per_Person = {
      per_person_resolved <- table(patient_id[outcome == "resolved"])
      round(sd(as.numeric(per_person_resolved)), 1)
    },
    .groups = "drop"
  ) %>%
  mutate(
    Gender_Group_Percentage        = round((Total_Individuals / sum(Total_Individuals)) * 100, 1),
    Total_Referrals_Percentage  = round((Total_Referrals / sum(Total_Referrals)) * 100, 1),
    Resolved_Referrals_Percentage = round((Resolved_Referrals / sum(Resolved_Referrals)) * 100, 1)
  )

# Referral-Level Analysis
# Overall count and percentage by referral outcome
overall_outcome_summary <- ref_2022_mapped %>%
  group_by(outcome_binary) %>%
  summarise(
    count = n()
  ) %>%
  mutate(
    percent = (count / sum(count)) * 100
  )

print(overall_outcome_summary)

overall_service_summary <- ref_2022_mapped %>%
  group_by(service) %>%
  summarise(
    count = n()
  ) %>%
  mutate(
    percent = round((count / sum(count)) * 100, 1)
  )

print(overall_service_summary)

resolved_service_summary <- ref_2022_mapped %>%
  filter(outcome == "resolved") %>%
  group_by(service) %>%
  summarise(
    count = n()
  ) %>%
  mutate(
    percent = round((count / sum(count)) * 100, 1)
  )

print(resolved_service_summary)

# Overall counts and percentages by domain_category
domain_overall_summary <- ref_2022_mapped %>%
  filter(outcome == "resolved") %>%
  group_by(domain_category) %>%
  summarise(count = n(), .groups = "drop") %>%
  mutate(percent = round((count / sum(count)) * 100, 1))

print(domain_overall_summary)

# Referral outcome by domain category
domain_outcome_summary <- ref_2022_mapped %>%
  group_by(domain_category, outcome_binary) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(domain_category) %>%
  mutate(
    percent = round((count / sum(count)) * 100, 1)
  )

print(domain_outcome_summary)

# Referral outcome by domain category
timeframe_outcome_summary <- ref_2022_mapped %>%
  filter(outcome == "resolved") %>%
  group_by(timeframe_category) %>%
  summarise(count = n(), .groups = "drop") %>%
  mutate(
    percent = round((count / sum(count)) * 100, 1)
  )

print(timeframe_outcome_summary)

# Service Type Composition by Referral Outcome
ref_plot <- ref_2022_mapped %>%
  mutate(
    outcome_binary = if_else(outcome_binary == "resolved", "Fulfilled", "Not fulfilled"),
    outcome_binary = factor(outcome_binary, levels = c("Fulfilled", "Not fulfilled"))
  )

# Get overall service frequency order (most frequent → least)
service_order <- ref_2022_mapped %>%
  count(service, name = "total") %>%
  arrange(desc(total)) %>%
  pull(service)

# Prepare data: percent within each outcome
outcome_by_service <- ref_plot %>%
  group_by(outcome_binary, service) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(outcome_binary) %>%
  mutate(percent = 100 * count / sum(count)) %>%
  ungroup() %>%
  # Apply order and then reverse to stack bottom-up (most frequent at bottom)
  mutate(service = factor(service, levels = rev(service_order)))

# Plot
ggplot(outcome_by_service, aes(x = outcome_binary, y = percent, fill = service)) +
  geom_col(position = "stack") +
  labs(
    title = "Service Type Composition by Referral Outcome",
    x = "Referral Outcome",
    y = "Percent",
    fill = "Service Type"
  ) +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  scale_fill_grey(start = 0.9, end = 0.2) +   # lighter → darker greys
  theme_minimal()

ggplot(outcome_by_service, aes(x = outcome_binary, y = percent, fill = service)) +
  geom_col(position = "stack", color = "white", linewidth = 0.2) +
  labs(
    title = "Service Type Composition by Referral Outcome",
    x = "Referral Outcome",
    y = "Percent",
    fill = "Service Type"
  ) +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  scale_fill_viridis_d(option = "C", begin = 0.05, end = 0.95) +
  theme_minimal() +
  theme(
    legend.position = "right",              
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 10)
  )

names(ref_2022_mapped)

# Calculate time to completion (in days) for resolved referrals
resolved_with_time <- ref_2022_mapped %>%
  filter(outcome == "resolved") %>%
  mutate(
    created_date = as.Date(created_date),
    closed_date  = as.Date(closed_date),
    time_to_completion = as.numeric(difftime(closed_date, created_date, units = "days"))
  ) %>%
  filter(!is.na(time_to_completion) & time_to_completion >= 0)

# Summary statistics
ttc_summary <- resolved_with_time %>%
  #group_by(service) %>%
  summarise(
    n = n(),
    median_days = median(time_to_completion, na.rm = TRUE),
    mean_days   = mean(time_to_completion, na.rm = TRUE),
    sd_days     = sd(time_to_completion, na.rm = TRUE),
    iqr_days    = IQR(time_to_completion, na.rm = TRUE),
    min_days    = min(time_to_completion, na.rm = TRUE),
    max_days    = max(time_to_completion, na.rm = TRUE)
  ) %>%
  arrange(desc(median_days))

print(ttc_summary)

ggplot(resolved_with_time, aes(x = service, y = time_to_completion)) +
  geom_boxplot(outlier.shape = NA, fill = "gray70") +
  coord_flip() +
  labs(
    title = "Time to Completion (in Days) by Service Type",
    x = "Resource Type",
    y = "Time to Completion (days)"
  ) +
  theme_minimal()

# Filter to referrals completed within 100 days
resolved_lt_100 <- resolved_with_time %>%
  filter(time_to_completion <= 100)

# Define the desired order in reverse
order_levels <- c(
  "Money Management",
  "Physical Health",
  "Employment",
  "Benefits Navigation",
  "Transportation",
  "Clothing & Household Goods",
  "Utilities",
  "Food Assistance",
  "Housing & Shelter"
)

# Apply the factor order in ggplot
ggplot(resolved_lt_100, aes(x = factor(service, levels = order_levels), y = time_to_completion)) +
  geom_boxplot(outlier.shape = NA, fill = "gray70") +
  coord_flip() +
  labs(
    title = "Time to Completion (≤100 Days) by Service Type",
    x = "Resource Type",
    y = "Time to Completion (days)"
  ) +
  theme_minimal()

# Patient-Level Analysis
# Patient-Level Completion Percentages
patient_completion_summary <- ref_2022_mapped %>%
  group_by(patient_id) %>%
  summarise(
    total_referrals = n(),
    fulfilled_referrals = sum(outcome_binary == "resolved", na.rm = TRUE),
    fulfillment_percentage = (fulfilled_referrals / total_referrals) * 100
  )
print(patient_completion_summary)

# Summary Statistics Across All Patients
patient_summary_stats <- patient_completion_summary %>%
  summarise(
    mean_referrals_initiated = mean(total_referrals, na.rm = TRUE),
    sd_referrals_initiated = sd(total_referrals, na.rm = TRUE),
    mean_completion_percentage = mean(fulfillment_percentage, na.rm = TRUE),
    sd_completion_percentage = sd(fulfillment_percentage, na.rm = TRUE),
    num_patients_one_referral = sum(total_referrals == 1, na.rm = TRUE),
    num_patients_two_three_referrals = sum(total_referrals >= 2 & total_referrals <= 3, na.rm = TRUE),
    num_patients_four_plus_referrals = sum(total_referrals >= 4, na.rm = TRUE)
  )
print(patient_summary_stats)

R.version.string
