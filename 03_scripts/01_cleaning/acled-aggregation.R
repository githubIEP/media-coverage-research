# ACLED Aggregation Script
# Fetches ACLED data via API and aggregates to country/year/month level

library(tidyverse)
library(lubridate)
library(countrycode)

# --- Data Loading ---
# Option 1: Load from existing RDS file (faster, no API call needed)
USE_CACHED_RDS <- TRUE

if (USE_CACHED_RDS && file.exists("02_data/raw/GPI2026/ACLED_API_2015_2024.rds")) {
  cat("Loading ACLED data from cached RDS file...\n")
  acled_raw <- readRDS("02_data/raw/GPI2026/ACLED_API_2015_2024.rds")
  cat("Loaded", nrow(acled_raw), "rows from RDS\n")
} else {
  # Option 2: Fetch from API
  library(acledR)
  ACLED_API_EMAIL <- "tmorgan@economicsandpeace.org"
  ACLED_API_PASSWORD <- "myACLEDpassword!"

  cat("Fetching ACLED data from API (2015-2024)...\n")
  cat("Note: ACLED coverage is only global from 2022 onwards\n\n")

  acled_raw <- acled_api(
    email = ACLED_API_EMAIL,
    password = ACLED_API_PASSWORD,
    start_date = "2015-01-01",
    end_date = "2024-12-31"
  )

  # Save raw API data to RDS for future use
  saveRDS(acled_raw, "02_data/raw/GPI2026/ACLED_API_2015_2024.rds")
  cat("Raw API data saved to 02_data/raw/GPI2026/ACLED_API_2015_2024.rds\n")
}

# --- Schema Exploration ---
cat("\n=== ACLED Schema Exploration ===\n")
cat("\nColumn names:\n")
print(names(acled_raw))
cat("\nDimensions:", nrow(acled_raw), "rows,", ncol(acled_raw), "cols\n")

cat("\n=== All Event Types (for filtering reference) ===\n")
cat("Available event_type values:\n")
print(unique(acled_raw$event_type))
# Full list:
# 1. "Battles"
# 2. "Violence against civilians"
# 3. "Explosions/Remote violence"
# 4. "Riots"
# 5. "Protests"
# 6. "Strategic developments"

cat("\nSample event_date format:", head(acled_raw$event_date, 3), "\n")
cat("Class of event_date:", class(acled_raw$event_date), "\n")

# --- Data Processing ---

# Data is already filtered to 2015-2024 from API call
acled_filtered <- acled_raw

cat("\nTotal rows from API:", nrow(acled_filtered), "\n")

# Define event types to include (edit this list as needed)
event_types_to_include <- c(
  "Battles",
  "Violence against civilians",
  "Explosions/Remote violence"
)

# Filter for selected event types
acled_filtered <- acled_filtered %>%
  filter(event_type %in% event_types_to_include)

cat("Rows after event type filter:", nrow(acled_filtered), "\n")

# --- International Actor Detection ---
# Methodology:
# 1. ACLED actor names include nationality in parentheses, e.g., "Protesters (Lebanon)"
# 2. Extract country from parentheses in actor1 and actor2 using regex
# 3. Compare extracted actor country to event country
# 4. If actor country != event country, flag as international involvement
# 5. At monthly aggregation: if ANY event had international actor, flag = 1

# Function to extract country from actor string (text in last parentheses)
extract_actor_country <- function(actor_string) {
  # Extract text in parentheses, handling cases like "Police Forces of Cuba (1959-)"
  # We want the country name, which is typically in the parentheses
  match <- str_extract(actor_string, "\\(([^)]+)\\)$")
  # Remove parentheses and clean
  country <- str_remove_all(match, "[\\(\\)]")
  # Remove year patterns like "1959-" or "2019-"
  country <- str_remove(country, "^\\d{4}-?$")
  return(country)
}

# Detect international actors at event level
acled_filtered <- acled_filtered %>%
  mutate(
    actor1_country = extract_actor_country(actor1),
    actor2_country = extract_actor_country(actor2),
    # Flag if either actor is from different country than event location
    is_international = case_when(
      !is.na(actor1_country) & actor1_country != "" & actor1_country != country ~ 1L,
      !is.na(actor2_country) & actor2_country != "" & actor2_country != country ~ 1L,
      TRUE ~ 0L
    )
  )

cat("\nEvents with international actors:", sum(acled_filtered$is_international), "\n")

# Extract month and aggregate
# Note: ACLED API returns 'iso' field with numeric ISO codes - we convert to iso3c for GDELT matching
acled_aggregated <- acled_filtered %>%
  mutate(month = month(ymd(event_date))) %>%
  group_by(year, month, country, iso) %>%
  summarise(
    deaths = sum(fatalities, na.rm = TRUE),
    battles_count = sum(event_type == "Battles"),
    violence_civilians_count = sum(event_type == "Violence against civilians"),
    explosions_count = sum(event_type == "Explosions/Remote violence"),
    event_count = n(),
    actors_international = as.integer(any(is_international == 1)),
    .groups = "drop"
  ) %>%
  # Convert numeric ISO to 3-letter ISO code (iso3c) for GDELT matching
  # Kosovo (iso=0) doesn't have official ISO code, use XKX (unofficial but widely used)
  mutate(iso3c = case_when(
    country == "Kosovo" ~ "XKX",
    TRUE ~ countrycode(iso, origin = "iso3n", destination = "iso3c")
  )) %>%
  select(year, month, iso3c, country, deaths, battles_count, violence_civilians_count,
         explosions_count, event_count, actors_international) %>%
  arrange(year, month, country)  # Ordered oldest to most recent

# Check for any failed conversions
failed_iso <- acled_aggregated %>% filter(is.na(iso3c)) %>% distinct(country)
if (nrow(failed_iso) > 0) {
  cat("\nWarning: Failed to convert ISO codes for these countries:\n")
  print(failed_iso)
}

# Output to CSV
write_csv(acled_aggregated, "02_data/processed/GPI2026/acled_monthly_deaths.csv")

cat("\nAggregation complete. Output saved to 02_data/processed/GPI2026/acled_monthly_deaths.csv\n")
cat("Output rows:", nrow(acled_aggregated), "\n")
cat("\nOutput columns:", paste(names(acled_aggregated), collapse = ", "), "\n")

head(acled_aggregated)