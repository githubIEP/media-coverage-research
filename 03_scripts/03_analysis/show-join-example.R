library(tidyverse)
library(rio)

# Load the data
events <- read_csv('02_data/processed/gdelt_sample_clean.csv', show_col_types = FALSE)
mentions <- read_csv('02_data/processed/GDELT_Sample_Mentions_Clean.csv', show_col_types = FALSE)

# Load ACLED (just HRP sheets for simplicity)
tmp2 <- rio::import('02_data/raw/aclded-hdx-civilian-casualty.xlsx', sheet = 'HRP_1')
tmp3 <- rio::import('02_data/raw/aclded-hdx-civilian-casualty.xlsx', sheet = 'HRP_2')

fatalities <- bind_rows(
  tmp2 %>% group_by(ISO3, Year) %>% summarize(casualty = sum(Fatalities), .groups='drop'),
  tmp3 %>% group_by(ISO3, Year) %>% summarize(casualty = sum(Fatalities), .groups='drop')
) %>%
  rename(geocode=ISO3, year=Year) %>%
  mutate(year = as.integer(year))

# ============================================================
cat("=== ACLED DATA STRUCTURE (sample for 2022) ===\n")
cat("This is COUNTRY-YEAR level data, NOT individual incidents:\n\n")
print(fatalities %>% filter(year == 2022) %>% arrange(desc(casualty)) %>% head(10))

# ============================================================
cat("\n\n=== WHAT THE JOIN ACTUALLY DOES ===\n")
cat("We aggregate GDELT events to country-year, then join:\n\n")

gdelt_agg <- events %>%
  filter(!is.na(ActionGeo_CountryCode), Year == 2022) %>%
  mutate(geocode = countrycode::countrycode(ActionGeo_CountryCode, 'iso2c', 'iso3c', warn=FALSE)) %>%
  filter(!is.na(geocode)) %>%
  group_by(geocode, Year) %>%
  summarize(
    n_gdelt_events = n(),
    total_mentions = sum(NumMentions),
    .groups = 'drop'
  )

joined <- gdelt_agg %>%
  rename(year = Year) %>%
  left_join(fatalities, by = c('geocode', 'year'))

print(joined %>% filter(!is.na(casualty)) %>% arrange(desc(casualty)) %>% head(10))

# ============================================================
cat("\n\n=== INDIVIDUAL GDELT EVENTS FOR RUSSIA (RS) in 2022 ===\n")
cat("These are individual events - but we DON'T know which specific\n")
cat("ACLED casualties they correspond to:\n\n")

russia_events <- events %>%
  filter(ActionGeo_CountryCode == 'RS', Year == 2022) %>%
  select(GLOBALEVENTID, SQLDATE, EventCode, QuadClass, GoldsteinScale,
         NumMentions, AvgTone, ActionGeo_FullName) %>%
  head(5)

print(russia_events)

# ============================================================
cat("\n\n=== SOURCES THAT COVERED ONE RUSSIA EVENT ===\n")
sample_event_id <- russia_events$GLOBALEVENTID[1]
cat("Event ID:", sample_event_id, "\n")
cat("Event location:", russia_events$ActionGeo_FullName[1], "\n\n")

event_mentions <- mentions %>%
  filter(GLOBALEVENTID == sample_event_id) %>%
  select(MentionSourceName, MentionDocTone, Confidence, MentionDocLen)

print(event_mentions)

# ============================================================
cat("\n\n========================================\n")
cat("KEY POINT: THE MATCHING LIMITATION\n")
cat("========================================\n")
cat("\nCurrent approach:\n")
cat("- ACLED: 'Russia in 2022 had X total casualties'\n")
cat("- GDELT: 'Russia in 2022 had Y events with Z mentions'\n")
cat("- Join: Country + Year\n")
cat("\nWhat we CANNOT do:\n")
cat("- Match specific GDELT event to specific ACLED incident\n")
cat("- Say 'this event caused N casualties'\n")
cat("\nTo do event-level matching, you would need:\n")
cat("- ACLED event-level data (with dates and locations)\n")
cat("- Fuzzy matching on date + location + event type\n")
