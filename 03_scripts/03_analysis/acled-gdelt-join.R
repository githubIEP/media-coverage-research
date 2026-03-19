# ACLED-GDELT Join Analysis
# Joins ACLED monthly deaths with GDELT country-month data by iso3c, year, month
# Compares ACLED conflict events with GDELT conflict coverage

library(tidyverse)

# --- Load data ---
acled <- read_csv("02_data/processed/GPI2026/acled_monthly_deaths.csv")
gdelt <- read_csv("02_data/processed/GPI2026/gdelt_country_month.csv")

cat("ACLED rows:", nrow(acled), "\n")
cat("GDELT rows:", nrow(gdelt), "\n")

# --- Full outer join to keep all rows from both sides ---
joined <- acled %>%
  full_join(gdelt, by = c("iso3c", "year", "month"), suffix = c("_acled", "_gdelt"))

# --- Add ratio metrics to compare GDELT conflict coverage vs ACLED conflict events ---
# Focus on conflict events: GDELT conflict_events/articles vs ACLED event_count
joined <- joined %>%
  mutate(
    # GDELT conflict articles per ACLED conflict event
    gdelt_articles_per_acled_event = conflict_articles / event_count,

    # GDELT conflict events per ACLED conflict event
    gdelt_events_per_acled_event = conflict_events / event_count,

    # GDELT conflict articles per ACLED death (coverage intensity per casualty)
    gdelt_articles_per_death = case_when(
      deaths > 0 ~ conflict_articles / deaths,
      TRUE ~ NA_real_
    ),

    # GDELT conflict events per ACLED death
    gdelt_events_per_death = case_when(
      deaths > 0 ~ conflict_events / deaths,
      TRUE ~ NA_real_
    ),

    # Flag for data quality: Jan 2015 has incomplete GDELT data
    incomplete_gdelt = (year == 2015 & month == 1)
  )

cat("\nJoined rows:", nrow(joined), "\n")

# --- Identify unmatched rows ---

# Rows in ACLED but not in GDELT
acled_only <- joined %>%
  filter(is.na(distinct_events)) %>%
  select(iso3c, year, month, country, deaths, event_count)

cat("\n=== ACLED rows with no GDELT match ===\n")
cat("Count:", nrow(acled_only), "\n")
if (nrow(acled_only) > 0) {
  cat("\nUnique countries in ACLED without GDELT match:\n")
  print(acled_only %>% distinct(iso3c, country) %>% arrange(iso3c))
}

# Rows in GDELT but not in ACLED
gdelt_only <- joined %>%
  filter(is.na(deaths)) %>%
  select(iso3c, year, month, distinct_events, total_articles, conflict_events)

cat("\n=== GDELT rows with no ACLED match ===\n")
cat("Count:", nrow(gdelt_only), "\n")
if (nrow(gdelt_only) > 0) {
  cat("\nUnique countries in GDELT without ACLED match:\n")
  print(gdelt_only %>% distinct(iso3c) %>% arrange(iso3c))
}

# Successfully matched rows
matched <- joined %>%
  filter(!is.na(deaths) & !is.na(distinct_events))

cat("\n=== Successfully matched rows ===\n")
cat("Count:", nrow(matched), "\n")
cat("Unique countries:", n_distinct(matched$iso3c), "\n")

# --- Output ---
write_csv(joined, "02_data/processed/GPI2026/acled_gdelt_joined.csv")
write_csv(acled_only, "02_data/processed/GPI2026/acled_unmatched.csv")
write_csv(gdelt_only, "02_data/processed/GPI2026/gdelt_unmatched.csv")

cat("\n=== Output files ===\n")
cat("Full join: 02_data/processed/GPI2026/acled_gdelt_joined.csv\n")
cat("ACLED unmatched: 02_data/processed/GPI2026/acled_unmatched.csv\n")
cat("GDELT unmatched: 02_data/processed/GPI2026/gdelt_unmatched.csv\n")

cat("\n=== Joined data columns ===\n")
print(names(joined))

# --- Ratio analysis: Do GDELT conflict events align with ACLED conflict events? ---
cat("\n=== RATIO ANALYSIS: GDELT Conflict Coverage vs ACLED Conflict Events ===\n")

# Overall ratios (excluding Jan 2015 incomplete data for comparison)
cat("\n--- Overall ratios (all data) ---\n")
overall <- matched %>%
  summarise(
    total_acled_events = sum(event_count, na.rm = TRUE),
    total_acled_deaths = sum(deaths, na.rm = TRUE),
    total_gdelt_conflict_events = sum(conflict_events, na.rm = TRUE),
    total_gdelt_conflict_articles = sum(conflict_articles, na.rm = TRUE),
    ratio_gdelt_events_per_acled_event = total_gdelt_conflict_events / total_acled_events,
    ratio_gdelt_articles_per_acled_event = total_gdelt_conflict_articles / total_acled_events,
    ratio_gdelt_articles_per_death = total_gdelt_conflict_articles / total_acled_deaths
  )
print(overall)

cat("\n--- Ratios excluding Jan 2015 (incomplete GDELT data) ---\n")
overall_excl_jan2015 <- matched %>%
  filter(!incomplete_gdelt) %>%
  summarise(
    total_acled_events = sum(event_count, na.rm = TRUE),
    total_acled_deaths = sum(deaths, na.rm = TRUE),
    total_gdelt_conflict_events = sum(conflict_events, na.rm = TRUE),
    total_gdelt_conflict_articles = sum(conflict_articles, na.rm = TRUE),
    ratio_gdelt_events_per_acled_event = total_gdelt_conflict_events / total_acled_events,
    ratio_gdelt_articles_per_acled_event = total_gdelt_conflict_articles / total_acled_events,
    ratio_gdelt_articles_per_death = total_gdelt_conflict_articles / total_acled_deaths
  )
print(overall_excl_jan2015)

# Distribution of ratios by country
cat("\n--- Ratio distribution by country (median values, excl. Jan 2015) ---\n")
country_ratios <- matched %>%
  filter(!incomplete_gdelt) %>%
  group_by(iso3c, country) %>%
  summarise(
    n_months = n(),
    total_acled_events = sum(event_count, na.rm = TRUE),
    total_gdelt_conflict_events = sum(conflict_events, na.rm = TRUE),
    median_gdelt_articles_per_acled_event = median(gdelt_articles_per_acled_event, na.rm = TRUE),
    median_gdelt_events_per_acled_event = median(gdelt_events_per_acled_event, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_acled_events))

cat("\nTop 20 countries by ACLED event count:\n")
print(head(country_ratios, 20))

# Yearly trends
cat("\n--- Yearly ratio trends ---\n")
yearly_ratios <- matched %>%
  group_by(year) %>%
  summarise(
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_conflict_events = sum(conflict_events, na.rm = TRUE),
    gdelt_conflict_articles = sum(conflict_articles, na.rm = TRUE),
    ratio_events = gdelt_conflict_events / acled_events,
    ratio_articles = gdelt_conflict_articles / acled_events,
    .groups = "drop"
  )
print(yearly_ratios)

cat("\nSample of matched data with ratios:\n")
print(head(matched %>% select(iso3c, year, month, event_count, deaths,
                               conflict_events, conflict_articles,
                               gdelt_articles_per_acled_event,
                               gdelt_events_per_acled_event), 15))
