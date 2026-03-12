# UCDP GED Aggregation Script
# Aggregates conflict events to country/year/month level with death counts

library(tidyverse)
library(lubridate)

# Read the UCDP GED data
ged_raw <- read_csv("C:/Users/EmmaShum/Downloads/ged251-csv/GEDEvent_v25_1.csv")

# Filter to 2015-2024 first for performance
ged_filtered <- ged_raw %>%
  filter(year >= 2015 & year <= 2024)

# Extract month from date_start and aggregate
ged_aggregated <- ged_filtered %>%
  mutate(month = month(date_start)) %>%
  group_by(year, month, country) %>%
  summarise(
    deaths = sum(best, na.rm = TRUE),
    event_count = n(),
    .groups = "drop"
  ) %>%
  select(year, month, country, deaths, event_count) %>%
  arrange(country, year, month)

# Output to CSV
write_csv(ged_aggregated, "02_data/processed/GPI2026/ucdp_ged_monthly_deaths.csv")

cat("Aggregation complete. Output saved to 02_data/processed/ucdp_ged_monthly_deaths.csv\n")
cat("Rows:", nrow(ged_aggregated), "\n")
