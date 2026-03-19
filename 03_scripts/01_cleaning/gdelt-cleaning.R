# GDELT Cleaning Script
# Processes pre-aggregated GDELT data and converts to iso3c for ACLED matching

library(tidyverse)
library(countrycode)

# --- Load pre-aggregated GDELT data (2015-2024) ---
cat("Loading GDELT pre-aggregated data...\n")
gdelt_raw <- read_csv("02_data/processed/GPI2026/GDELTEventsLevel1Full.csv")

cat("Loaded", nrow(gdelt_raw), "rows\n")
cat("\nColumn names:\n")
print(names(gdelt_raw))

cat("\nEventRootCode values:\n")
print(unique(gdelt_raw$EventRootCode))
# CAMEO EventRootCodes:
# 14 = PROTEST
# 18 = ASSAULT (maps to ACLED: Violence against civilians)
# 19 = FIGHT (maps to ACLED: Battles)
# 20 = USE UNCONVENTIONAL MASS VIOLENCE (maps to ACLED: Explosions/Remote violence)

# --- Manual FIPS to ISO3C fixes for edge cases ---
# These FIPS codes aren't in the standard countrycode lookup
manual_fips_fixes <- tribble(
  ~country_code, ~iso3c_fix,
  "GZ",          "PSE",       # Gaza Strip -> Palestine
  "KV",          "XKX",       # Kosovo (unofficial but widely used)
  "OD",          "SSD",       # South Sudan
  "RB",          "SRB",       # Serbia
  "RN",          "MAF",       # Saint Martin
  "YI",          "YEM",       # Yemen
  "OS",          "AUS",       # Coral Sea Islands -> Australia
  "CR",          "AUS",       # Coral Sea -> Australia
  "WQ",          "UMI",       # Wake Island -> US Minor Outlying Islands
  "DQ",          "UMI",       # Jarvis Island -> US Minor Outlying Islands
  "JQ",          "UMI",       # Johnston Atoll -> US Minor Outlying Islands
  "HQ",          "UMI",       # Howland Island -> US Minor Outlying Islands
  "LQ",          "UMI",       # Palmyra Atoll -> US Minor Outlying Islands
  "MQ",          "UMI",       # Midway Islands -> US Minor Outlying Islands
  "BQ",          "UMI",       # Navassa Island -> US Minor Outlying Islands
  "JN",          "SJM",       # Jan Mayen -> Svalbard and Jan Mayen (Norway)
  "TE",          "ATF",       # Tromelin Island -> French Southern Territories
  "NT",          NA_character_, # Neutral Zone (Saudi-Iraq) - no longer exists
  "OC",          NA_character_, # Open Sea - no sovereign territory
  "PF",          NA_character_, # Paracel Islands - disputed
  "PG",          NA_character_  # Spratly Islands - disputed
)

# --- Process GDELT data ---
gdelt_processed <- gdelt_raw %>%
  # Parse year_month into separate year and month
  mutate(
    year = as.integer(substr(year_month, 1, 4)),
    month = as.integer(substr(year_month, 5, 6))
  ) %>%
  # Convert FIPS country_code to ISO3C (warn=FALSE since we handle edge cases manually)
  mutate(iso3c = countrycode(country_code, origin = "fips", destination = "iso3c", warn = FALSE)) %>%
  # Apply manual fixes for edge cases
  left_join(manual_fips_fixes, by = "country_code") %>%
  mutate(iso3c = coalesce(iso3c, iso3c_fix)) %>%
  select(-iso3c_fix)

# --- Separate unmapped FIPS codes ---
# Keep unmapped codes in separate dataframe, use "XX" as placeholder in main data
gdelt_unmapped <- gdelt_processed %>%
  filter(is.na(iso3c)) %>%
  group_by(country_code, year, month) %>%
  summarise(
    distinct_events = sum(distinct_event_count, na.rm = TRUE),
    total_articles = sum(total_articles, na.rm = TRUE),
    unique_sources = sum(unique_source_count, na.rm = TRUE),
    avg_goldstein = weighted.mean(avg_goldstein, distinct_event_count, na.rm = TRUE),
    avg_tone = weighted.mean(avg_tone, distinct_event_count, na.rm = TRUE),
    .groups = "drop"
  )

if (nrow(gdelt_unmapped) > 0) {
  cat("\nUnmapped FIPS codes (saved to separate file):\n")
  print(distinct(gdelt_unmapped, country_code))
  write_csv(gdelt_unmapped, "02_data/processed/GPI2026/gdelt_unmapped_fips.csv")
  cat("Unmapped data saved to 02_data/processed/GPI2026/gdelt_unmapped_fips.csv\n")
}

# --- Aggregate to country/year/month level ---
# Option 1: All events (including protests) - only mapped codes
gdelt_all_events <- gdelt_processed %>%
  filter(!is.na(iso3c)) %>%
  group_by(iso3c, year, month) %>%
  summarise(
    distinct_events = sum(distinct_event_count, na.rm = TRUE),
    total_articles = sum(total_articles, na.rm = TRUE),
    unique_sources = sum(unique_source_count, na.rm = TRUE),
    avg_goldstein = weighted.mean(avg_goldstein, distinct_event_count, na.rm = TRUE),
    avg_tone = weighted.mean(avg_tone, distinct_event_count, na.rm = TRUE),
    .groups = "drop"
  )

# Option 2: Conflict events only (18=ASSAULT, 19=FIGHT, 20=MASS VIOLENCE)
# These map to ACLED categories: Violence against civilians, Battles, Explosions
conflict_codes <- c(18, 19, 20)

gdelt_conflict <- gdelt_processed %>%
  filter(!is.na(iso3c), EventRootCode %in% conflict_codes) %>%
  group_by(iso3c, year, month) %>%
  summarise(
    conflict_events = sum(distinct_event_count, na.rm = TRUE),
    conflict_articles = sum(total_articles, na.rm = TRUE),
    conflict_sources = sum(unique_source_count, na.rm = TRUE),
    avg_goldstein = weighted.mean(avg_goldstein, distinct_event_count, na.rm = TRUE),
    avg_tone = weighted.mean(avg_tone, distinct_event_count, na.rm = TRUE),
    .groups = "drop"
  )

# --- Create combined output for ACLED matching ---
gdelt_for_acled <- gdelt_all_events %>%
  left_join(
    gdelt_conflict %>% select(iso3c, year, month, conflict_events, conflict_articles),
    by = c("iso3c", "year", "month")
  ) %>%
  mutate(
    conflict_events = replace_na(conflict_events, 0),
    conflict_articles = replace_na(conflict_articles, 0),
    conflict_share = conflict_articles / total_articles
  ) %>%
  arrange(iso3c, year, month)

# --- Output ---
write_csv(gdelt_for_acled, "02_data/processed/GPI2026/gdelt_country_month.csv")

cat("\nProcessing complete!\n")
cat("Output saved to 02_data/processed/GPI2026/gdelt_country_month.csv\n")
cat("Output rows:", nrow(gdelt_for_acled), "\n")
cat("\nOutput columns:\n")
print(names(gdelt_for_acled))

cat("\nSample output:\n")
print(head(gdelt_for_acled, 10))

# --- Summary stats ---
cat("\n=== Summary Statistics ===\n")
cat("Countries:", n_distinct(gdelt_for_acled$iso3c), "\n")
cat("Year range:", min(gdelt_for_acled$year), "-", max(gdelt_for_acled$year), "\n")
cat("Total conflict events:", sum(gdelt_for_acled$conflict_events), "\n")
cat("Total articles:", sum(gdelt_for_acled$total_articles), "\n")
