# ==============================================================================
# GDELT Media Coverage Analysis - Granular Event-Level Analysis
# ==============================================================================
#
# OBJECTIVE:
# This script extends the approach in media-coverage.R to conduct more granular
# analysis using GDELT event and mention-level data. Rather than just correlating
# country-level casualty counts with article counts, we can now examine:
#
#   1. EVENT TYPE ANALYSIS
#      - Which CAMEO event types (protests, violence, cooperation) draw more coverage?
#      - How does coverage vary by QuadClass (verbal/material conflict/cooperation)?
#      - Do high GoldsteinScale (severe) events get proportionally more coverage?
#
#   2. SOURCE QUALITY ANALYSIS
#      - Which sources cover which event types? (reputable vs non-reputable)
#      - Do "major" sources cover different events than smaller outlets?
#      - Can we classify sources by their coverage patterns?
#
#   3. COVERAGE DEPTH & TONE
#      - How does article tone (MentionDocTone) vary by event type?
#      - Do longer articles (MentionDocLen) correlate with event severity?
#      - Is there a relationship between source confidence and coverage depth?
#
#   4. TEMPORAL PATTERNS
#      - How quickly do different source types pick up events?
#      - How does coverage decay over time for different event types?
#
# DATA SOURCES:
#   - Events: 02_data/processed/gdelt_sample_clean.csv (GDELT 2.0 Events)
#   - Mentions: 02_data/processed/GDELT_Sample_Mentions_Clean.csv (GDELT Mentions)
#
# KEY LINKAGE: GLOBALEVENTID connects events to their mentions
#
# ==============================================================================

# Load packages
library(tidyverse)
library(scales)
options(scipen = 999)

# ==============================================================================
# SECTION 1: LOAD AND PREPARE DATA
# ==============================================================================

# Load events data
events <- read_csv("02_data/processed/gdelt_sample_clean.csv")

# Load mentions data
mentions <- read_csv("02_data/processed/GDELT_Sample_Mentions_Clean.csv")

# Quick data overview
cat("Events sample size:", nrow(events), "\n")
cat("Mentions sample size:", nrow(mentions), "\n")
cat("Unique events in mentions:", n_distinct(mentions$GLOBALEVENTID), "\n")

# ==============================================================================
# SECTION 1B: PURE MENTION COUNTS (SIMILAR TO ORIGINAL APPROACH)
# ==============================================================================

# This mirrors the original media-coverage.R methodology:
# Simple aggregation of mention counts by country and time period

# --- By Country (using ActionGeo_CountryCode) ---
mentions_by_country <- events %>%
  filter(!is.na(ActionGeo_CountryCode), ActionGeo_CountryCode != "") %>%
  group_by(ActionGeo_CountryCode) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    total_sources = sum(NumSources, na.rm = TRUE),
    total_articles = sum(NumArticles, na.rm = TRUE),
    avg_tone = mean(AvgTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_mentions))

cat("\n=== MENTION COUNTS BY COUNTRY ===\n")
print(head(mentions_by_country, 20))

# --- By Year ---
mentions_by_year <- events %>%
  filter(!is.na(Year)) %>%
  group_by(Year) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    total_sources = sum(NumSources, na.rm = TRUE),
    total_articles = sum(NumArticles, na.rm = TRUE),
    avg_tone = mean(AvgTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Year)

cat("\n=== MENTION COUNTS BY YEAR ===\n")
print(mentions_by_year)

# --- By Month-Year ---
mentions_by_monthyear <- events %>%
  filter(!is.na(MonthYear)) %>%
  group_by(MonthYear) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    total_sources = sum(NumSources, na.rm = TRUE),
    total_articles = sum(NumArticles, na.rm = TRUE),
    avg_tone = mean(AvgTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(MonthYear)

cat("\n=== MENTION COUNTS BY MONTH-YEAR ===\n")
print(mentions_by_monthyear)

# --- By Country AND Year (most similar to original media-coverage.R) ---
mentions_by_country_year <- events %>%
  filter(!is.na(ActionGeo_CountryCode), ActionGeo_CountryCode != "", !is.na(Year)) %>%
  group_by(ActionGeo_CountryCode, Year) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    total_sources = sum(NumSources, na.rm = TRUE),
    total_articles = sum(NumArticles, na.rm = TRUE),
    avg_tone = mean(AvgTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_mentions))

cat("\n=== MENTION COUNTS BY COUNTRY-YEAR ===\n")
print(head(mentions_by_country_year, 20))

# ==============================================================================
# SECTION 1C: SEVERITY DATA (ACLED FATALITIES) - LIKE ORIGINAL APPROACH
# ==============================================================================

# The original media-coverage.R used ACLED civilian casualty data to measure
# conflict severity. This allows us to ask: "Does coverage match severity?"
#
# Data source: 02_data/raw/aclded-hdx-civilian-casualty.xlsx
# Sheets: Non_HRP, HRP_1, HRP_2

# Load and process ACLED fatalities (same logic as original media-coverage.R)
if (file.exists("02_data/raw/aclded-hdx-civilian-casualty.xlsx")) {

  library(rio)  # for importing Excel files

  tmp1 <- rio::import("02_data/raw/aclded-hdx-civilian-casualty.xlsx", sheet = "Non_HRP")
  tmp2 <- rio::import("02_data/raw/aclded-hdx-civilian-casualty.xlsx", sheet = "HRP_1")
  tmp3 <- rio::import("02_data/raw/aclded-hdx-civilian-casualty.xlsx", sheet = "HRP_2")

  # Process Non_HRP (needs country name to ISO3 conversion)
  tmp1 <- tmp1 %>%
    group_by(Country, Year) %>%
    summarize(casualty = sum(Fatalities), .groups = "drop") %>%
    mutate(geocode = countrycode::countrycode(Country, "country.name", "iso3c")) %>%
    mutate(geocode = case_when(Country == "Kosovo" ~ "KSV", TRUE ~ geocode)) %>%
    filter(!is.na(geocode)) %>%
    rename(year = Year) %>%
    select(geocode, year, casualty)

  # Process HRP sheets (already have ISO3)
  tmp2 <- tmp2 %>%
    group_by(ISO3, Year) %>%
    summarize(casualty = sum(Fatalities), .groups = "drop") %>%
    rename(geocode = ISO3, year = Year)

  tmp3 <- tmp3 %>%
    group_by(ISO3, Year) %>%
    summarize(casualty = sum(Fatalities), .groups = "drop") %>%
    rename(geocode = ISO3, year = Year)

  # Combine all fatalities data
  fatalities <- bind_rows(tmp2, tmp3, tmp1) %>%
    mutate(year = as.integer(year))

  cat("\n=== FATALITIES DATA LOADED ===\n")
  cat("Countries:", n_distinct(fatalities$geocode), "\n")
  cat("Years:", paste(range(fatalities$year), collapse = "-"), "\n")
  cat("Total records:", nrow(fatalities), "\n")

  # --- JOIN: Coverage + Severity ---
  # Convert GDELT country codes to match ACLED (GDELT uses 2-letter, ACLED uses ISO3)
  mentions_by_country_year <- mentions_by_country_year %>%
    mutate(
      geocode = countrycode::countrycode(
        ActionGeo_CountryCode, "iso2c", "iso3c", warn = FALSE
      )
    )

  # Join coverage with fatalities
  coverage_with_severity <- mentions_by_country_year %>%
    filter(!is.na(geocode)) %>%
    rename(year = Year) %>%
    left_join(fatalities, by = c("geocode", "year"))

  cat("\n=== COVERAGE + SEVERITY JOINED ===\n")
  cat("Matched records:", sum(!is.na(coverage_with_severity$casualty)),
      "of", nrow(coverage_with_severity), "\n")

  # Calculate coverage-per-casualty ratio (like original)
  coverage_severity_analysis <- coverage_with_severity %>%
    filter(!is.na(casualty), casualty > 0) %>%
    mutate(
      mentions_per_casualty = total_mentions / casualty,
      articles_per_casualty = total_articles / casualty,
      # Log-scaled coverage score (like original)
      coverage_score = scales::rescale(log(mentions_per_casualty + 1), to = c(0, 100))
    ) %>%
    arrange(desc(mentions_per_casualty))

  cat("\n=== COVERAGE VS SEVERITY (TOP COUNTRIES) ===\n")
  print(head(coverage_severity_analysis %>%
               select(geocode, year, casualty, total_mentions,
                      mentions_per_casualty, coverage_score), 15))

  # Correlation: Do more casualties = more mentions?
  if (nrow(coverage_severity_analysis) > 5) {
    cor_casualties_mentions <- cor.test(
      coverage_severity_analysis$casualty,
      coverage_severity_analysis$total_mentions,
      method = "spearman"
    )
    cat("\n=== CORRELATION: Casualties vs Mentions ===\n")
    cat("Spearman rho:", round(cor_casualties_mentions$estimate, 3), "\n")
    cat("p-value:", format(cor_casualties_mentions$p.value, digits = 3), "\n")
  }

  rm(tmp1, tmp2, tmp3)  # cleanup

} else {
  cat("\n=== FATALITIES DATA NOT FOUND ===\n")
  cat("To enable severity analysis, ensure this file exists:\n")
  cat("02_data/raw/aclded-hdx-civilian-casualty.xlsx\n")
  coverage_with_severity <- NULL
  coverage_severity_analysis <- NULL
}

# ==============================================================================
# SECTION 1D: CONFLICT-ONLY ANALYSIS (FOR ACLED COMPARISON)
# ==============================================================================
#
# METHODOLOGICAL NOTE:
# ACLED data covers ONLY conflict events (violence, protests, battles).
# Therefore, when comparing GDELT coverage to ACLED fatalities, we must
# filter GDELT to conflict events only (QuadClass 3, 4 or GoldsteinScale < 0).
# This ensures an apples-to-apples comparison.
#
# ==============================================================================

# Filter to conflict events only (QuadClass 3 = Verbal Conflict, 4 = Material Conflict)
events_conflict <- events %>%
  filter(QuadClass %in% c(3, 4))

cat("\n=== FILTERING TO CONFLICT EVENTS ONLY ===\n")
cat("Total events:", nrow(events), "\n")
cat("Conflict events (QuadClass 3,4):", nrow(events_conflict),
    "(", round(nrow(events_conflict)/nrow(events)*100, 1), "% of total)\n")

# Show breakdown by event category
conflict_breakdown <- events %>%
  mutate(
    event_category = case_when(
      QuadClass == 1 ~ "Verbal Cooperation",
      QuadClass == 2 ~ "Material Cooperation",
      QuadClass == 3 ~ "Verbal Conflict",
      QuadClass == 4 ~ "Material Conflict"
    )
  ) %>%
  group_by(event_category) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(pct = round(n_events / sum(n_events) * 100, 1))

cat("\nEvent breakdown:\n")
print(conflict_breakdown)

# --- CONFLICT-ONLY MENTION COUNTS BY COUNTRY-YEAR ---
conflict_mentions_by_country_year <- events_conflict %>%
  filter(!is.na(ActionGeo_CountryCode), ActionGeo_CountryCode != "", !is.na(Year)) %>%
  group_by(ActionGeo_CountryCode, Year) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    total_sources = sum(NumSources, na.rm = TRUE),
    total_articles = sum(NumArticles, na.rm = TRUE),
    avg_tone = mean(AvgTone, na.rm = TRUE),
    avg_goldstein = mean(GoldsteinScale, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_mentions))

cat("\n=== CONFLICT MENTION COUNTS BY COUNTRY-YEAR ===\n")
print(head(conflict_mentions_by_country_year, 15))

# --- CONFLICT-ONLY COMPARISON WITH ACLED FATALITIES ---
if (exists("fatalities") && !is.null(fatalities)) {

  # Convert country codes
  conflict_mentions_by_country_year <- conflict_mentions_by_country_year %>%
    mutate(
      geocode = countrycode::countrycode(
        ActionGeo_CountryCode, "iso2c", "iso3c", warn = FALSE
      )
    )

  # Join CONFLICT coverage with fatalities
  conflict_coverage_severity <- conflict_mentions_by_country_year %>%
    filter(!is.na(geocode)) %>%
    rename(year = Year) %>%
    left_join(fatalities, by = c("geocode", "year"))

  cat("\n=== CONFLICT COVERAGE + ACLED SEVERITY ===\n")
  cat("Matched records:", sum(!is.na(conflict_coverage_severity$casualty)),
      "of", nrow(conflict_coverage_severity), "\n")

  # --- CALCULATE GDELT COVERAGE PERIOD ---
  # Important: GDELT sample may not cover full year, so we need to prorate
  #
  # NOTE: Even if multiple MonthYear values exist, the data may be concentrated

  # in one month. Check the distribution and use the effective coverage period.
  month_distribution <- events_conflict %>%
    filter(!is.na(MonthYear)) %>%
    count(MonthYear) %>%
    arrange(desc(n))

  # If >90% of events are in one month, treat as 1 month of data
  primary_month_pct <- month_distribution$n[1] / sum(month_distribution$n) * 100
  if (primary_month_pct > 90) {
    gdelt_months <- 1
    cat("\n=== GDELT COVERAGE PERIOD ===\n")
    cat("Primary month contains", round(primary_month_pct, 1), "% of conflict events\n")
    cat("Treating as 1 month of data for proration\n")
  } else {
    gdelt_months <- nrow(month_distribution)
    cat("\n=== GDELT COVERAGE PERIOD ===\n")
    cat("Months covered:", gdelt_months, "\n")
  }

  cat("Proration factor:", 12 / gdelt_months, "\n")
  cat("Note: ACLED casualties are full-year; GDELT sample is partial.\n")
  cat("      Prorated metrics annualize GDELT coverage for comparison.\n")

  # Calculate coverage-per-casualty ratio for CONFLICT events only
  conflict_severity_analysis <- conflict_coverage_severity %>%
    filter(!is.na(casualty), casualty > 0) %>%
    mutate(
      # Raw metrics (comparing partial GDELT to full-year ACLED)
      mentions_per_casualty = total_mentions / casualty,
      articles_per_casualty = total_articles / casualty,

      # Prorated metrics (annualized GDELT vs full-year ACLED)
      # If GDELT covers N months, multiply by 12/N to annualize
      prorated_mentions = total_mentions * (12 / gdelt_months),
      prorated_mentions_per_casualty = prorated_mentions / casualty,

      # Coverage score (using prorated)
      coverage_score = scales::rescale(log(prorated_mentions_per_casualty + 1), to = c(0, 100))
    ) %>%
    arrange(desc(prorated_mentions_per_casualty))

  cat("\n=== CONFLICT COVERAGE VS SEVERITY (TOP COUNTRIES) ===\n")
  cat("(Using prorated mentions to account for partial-year GDELT coverage)\n\n")
  print(head(conflict_severity_analysis %>%
               select(geocode, year, casualty, total_mentions, prorated_mentions,
                      prorated_mentions_per_casualty, coverage_score), 15))

  # Correlation: Do more casualties = more CONFLICT mentions?
  if (nrow(conflict_severity_analysis) > 5) {
    cor_conflict_casualties <- cor.test(
      conflict_severity_analysis$casualty,
      conflict_severity_analysis$total_mentions,
      method = "spearman"
    )
    cat("\n=== CORRELATION: Casualties vs CONFLICT Mentions ===\n")
    cat("Spearman rho:", round(cor_conflict_casualties$estimate, 3), "\n")
    cat("p-value:", format(cor_conflict_casualties$p.value, digits = 3), "\n")
    cat("\nNote: This is the appropriate comparison since ACLED only covers conflicts.\n")
  }

} else {
  cat("\n=== CONFLICT-ACLED comparison skipped (fatalities data not loaded) ===\n")
  conflict_coverage_severity <- NULL
  conflict_severity_analysis <- NULL
}

# ==============================================================================
# SECTION 2: UNDERSTAND EVENT TYPES (CAMEO CODES)
# ==============================================================================

# CAMEO EventRootCode reference (first 2 digits of EventCode):
# 01-05: Verbal Cooperation
# 06-09: Material Cooperation
# 10-14: Verbal Conflict
# 15-20: Material Conflict
#
# QuadClass simplifies this:
# 1 = Verbal Cooperation
# 2 = Material Cooperation
# 3 = Verbal Conflict
# 4 = Material Conflict

# TODO: Create lookup table for EventRootCode descriptions
# Reference: https://www.gdeltproject.org/data/lookups/CAMEO.eventcodes.txt

# Examine distribution of event types
event_type_summary <- events %>%
  group_by(QuadClass, EventRootCode) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    avg_mentions_per_event = mean(NumMentions, na.rm = TRUE),
    avg_tone = mean(AvgTone, na.rm = TRUE),
    avg_goldstein = mean(GoldsteinScale, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_mentions))

print(event_type_summary)

# ==============================================================================
# SECTION 3: SOURCE CLASSIFICATION
# ==============================================================================

# Extract unique sources and their coverage patterns
source_summary <- mentions %>%
  group_by(MentionSourceName) %>%
  summarize(
    n_mentions = n(),
    n_unique_events = n_distinct(GLOBALEVENTID),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    avg_doc_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(n_mentions))

print(head(source_summary, 20))

# SOURCE CLASSIFICATION - Three-tier credibility system
#
# Tier 1: Major International - Wire services, major broadcasters, elite papers
# Tier 2: National/Government/Academic - National outlets, .gov, .edu
# Tier 3: Regional/Other - Local outlets, blogs, other sources
# Tier 4: Blog/Opinion - Explicitly opinion-focused sources

tier1_major <- c(
  "reuters.com", "apnews.com", "afp.com", "bbc.com", "bbc.co.uk",
  "cnn.com", "nytimes.com", "washingtonpost.com", "theguardian.com",
  "ft.com", "economist.com", "wsj.com", "bloomberg.com",
  "aljazeera.com", "dw.com", "france24.com"
)

tier2_national <- c(
  "usatoday.com", "latimes.com", "chicagotribune.com",
  "telegraph.co.uk", "independent.co.uk", "thehindu.com",
  "timesofindia.indiatimes.com", "smh.com.au", "abc.net.au",
  "globalnews.ca", "cbc.ca", "straitstimes.com", "scmp.com",
  "newsweek.com", "cbsnews.com", "nbcnews.com", "foxnews.com"
)

# Classification function for credibility tier
classify_credibility <- function(source) {
  case_when(
    source %in% tier1_major ~ "Tier 1: Major Intl",
    source %in% tier2_national ~ "Tier 2: National",
    str_detect(source, "\\.gov($|\\.)") ~ "Tier 2: Government",
    str_detect(source, "\\.edu($|\\.)") ~ "Tier 2: Academic",
    str_detect(source, "reuters|apnews|afp") ~ "Tier 1: Wire",
    str_detect(source, "blog|wordpress|substack") ~ "Tier 4: Blog",
    TRUE ~ "Tier 3: Regional/Other"
  )
}

# Classification function for source geography
classify_geography <- function(source) {
  case_when(
    str_detect(source, "\\.uk($|\\.)") ~ "UK",
    str_detect(source, "\\.au($|\\.)") ~ "Australia",
    str_detect(source, "\\.ca($|\\.)") ~ "Canada",
    str_detect(source, "\\.in($|\\.)") ~ "India",
    str_detect(source, "\\.ng($|\\.)") ~ "Nigeria",
    str_detect(source, "\\.pk($|\\.)") ~ "Pakistan",
    str_detect(source, "nytimes|washingtonpost|cnn\\.com|foxnews|nbcnews|cbsnews") ~ "USA",
    str_detect(source, "\\.com($|\\.)") ~ "USA/Intl",
    TRUE ~ "Other"
  )
}

# For backwards compatibility
major_sources <- tier1_major

# Classify sources with full tier system
source_classified <- source_summary %>%
  mutate(
    credibility_tier = classify_credibility(MentionSourceName),
    source_geography = classify_geography(MentionSourceName),
    # Simplified binary for some analyses
    is_major_source = credibility_tier %in% c("Tier 1: Major Intl", "Tier 1: Wire")
  )

cat("\n=== SOURCE CLASSIFICATION SUMMARY ===\n")
tier_summary <- source_classified %>%
  group_by(credibility_tier) %>%
  summarize(
    n_sources = n(),
    total_mentions = sum(n_mentions),
    .groups = "drop"
  ) %>%
  arrange(credibility_tier)
print(tier_summary)

# ==============================================================================
# SECTION 3B: WEB VS PRINT SOURCE TYPE
# ==============================================================================

# MentionType codes:
# 1 = WEB (online news)
# 2 = CITATIONONLY
# 3 = CORE (print/scholarly sources)
# 4 = DTIC (defense technical)
# 5 = JSTOR (academic)
# 6 = NONTEXTUALSOURCE (broadcast, etc.)

mentions <- mentions %>%
  mutate(
    source_medium = case_when(
      MentionType == 1 ~ "Web",
      MentionType == 2 ~ "Citation Only",
      MentionType == 3 ~ "Print/Scholarly",
      MentionType == 4 ~ "Defense Technical",
      MentionType == 5 ~ "Academic (JSTOR)",
      MentionType == 6 ~ "Non-textual (Broadcast)",
      TRUE ~ "Unknown"
    ),
    is_web = MentionType == 1
  )

# Summary by source medium
mentions_by_medium <- mentions %>%
  group_by(source_medium) %>%
  summarize(
    n_mentions = n(),
    n_unique_events = n_distinct(GLOBALEVENTID),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(n_mentions))

cat("\n=== MENTIONS BY SOURCE MEDIUM (WEB VS PRINT ETC) ===\n")
print(mentions_by_medium)

# ==============================================================================
# SECTION 3C: CLASSIFY MENTIONS BY CREDIBILITY TIER
# ==============================================================================

# Apply credibility classification to mentions
mentions <- mentions %>%
  mutate(
    credibility_tier = classify_credibility(MentionSourceName),
    source_geography = classify_geography(MentionSourceName)
  )

cat("\n=== MENTIONS BY CREDIBILITY TIER ===\n")
mentions_by_tier <- mentions %>%
  group_by(credibility_tier) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(credibility_tier)
print(mentions_by_tier)

# ==============================================================================
# SECTION 4: JOIN EVENTS WITH MENTIONS
# ==============================================================================

# Link events to their mentions for combined analysis
events_with_mentions <- mentions %>%
  left_join(
    events %>% select(
      GLOBALEVENTID, EventCode, EventRootCode, QuadClass,
      GoldsteinScale, NumMentions, NumSources, NumArticles, AvgTone,
      ActionGeo_CountryCode, Actor1CountryCode, Actor2CountryCode,
      Year, MonthYear
    ),
    by = "GLOBALEVENTID"
  )

# How many mentions successfully linked to events?
cat("\nMentions with event data:",
    sum(!is.na(events_with_mentions$QuadClass)),
    "of", nrow(events_with_mentions), "\n")

# ==============================================================================
# SECTION 4B: BREAKDOWNS BY COUNTRY, TIME, AND MEDIUM
# ==============================================================================

# These can serve as filter templates or standalone summaries

# --- By Country AND Source Medium ---
mentions_by_country_medium <- events_with_mentions %>%
  filter(!is.na(ActionGeo_CountryCode), ActionGeo_CountryCode != "") %>%
  group_by(ActionGeo_CountryCode, source_medium) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(ActionGeo_CountryCode, desc(n_mentions))

cat("\n=== MENTIONS BY COUNTRY AND SOURCE MEDIUM ===\n")
print(head(mentions_by_country_medium, 30))

# --- By Year AND Source Medium ---
mentions_by_year_medium <- events_with_mentions %>%
  filter(!is.na(Year)) %>%
  group_by(Year, source_medium) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(Year, desc(n_mentions))

cat("\n=== MENTIONS BY YEAR AND SOURCE MEDIUM ===\n")
print(mentions_by_year_medium)

# --- By QuadClass AND Source Medium (event type vs source type) ---
mentions_by_quadclass_medium <- events_with_mentions %>%
  filter(!is.na(QuadClass)) %>%
  mutate(
    QuadClass_label = case_when(
      QuadClass == 1 ~ "Verbal Cooperation",
      QuadClass == 2 ~ "Material Cooperation",
      QuadClass == 3 ~ "Verbal Conflict",
      QuadClass == 4 ~ "Material Conflict"
    )
  ) %>%
  group_by(QuadClass_label, source_medium) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(QuadClass_label, desc(n_mentions))

cat("\n=== MENTIONS BY EVENT TYPE AND SOURCE MEDIUM ===\n")
print(mentions_by_quadclass_medium)

# ==============================================================================
# SECTION 5: RESEARCH QUESTION 1 - EVENT TYPE VS COVERAGE
# ==============================================================================

# Question: Do material conflicts (QuadClass=4) receive more coverage than
# verbal conflicts (QuadClass=3)?

coverage_by_quadclass <- events %>%
  filter(!is.na(QuadClass)) %>%
  group_by(QuadClass) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    avg_mentions = mean(NumMentions, na.rm = TRUE),
    median_mentions = median(NumMentions, na.rm = TRUE),
    avg_sources = mean(NumSources, na.rm = TRUE),
    avg_tone = mean(AvgTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    QuadClass_label = case_when(
      QuadClass == 1 ~ "Verbal Cooperation",
      QuadClass == 2 ~ "Material Cooperation",
      QuadClass == 3 ~ "Verbal Conflict",
      QuadClass == 4 ~ "Material Conflict"
    )
  )

print(coverage_by_quadclass)

# TODO: Visualize this
# ggplot(coverage_by_quadclass, aes(x = QuadClass_label, y = avg_mentions)) + ...

# ==============================================================================
# SECTION 6: RESEARCH QUESTION 2 - SOURCE TYPE VS EVENT TYPE
# ==============================================================================

# Question: Do "reputable" sources cover different event types than others?

# First, classify mentions by source tier
events_with_source_class <- events_with_mentions %>%
  mutate(
    is_major_source = MentionSourceName %in% major_sources
  )

# Compare coverage patterns
source_type_by_quadclass <- events_with_source_class %>%
  filter(!is.na(QuadClass)) %>%
  group_by(is_major_source, QuadClass) %>%
  summarize(
    n_mentions = n(),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    avg_doc_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(is_major_source) %>%
  mutate(pct_of_source_type = n_mentions / sum(n_mentions) * 100) %>%
  ungroup()

print(source_type_by_quadclass)

# ==============================================================================
# SECTION 7: RESEARCH QUESTION 3 - SEVERITY VS COVERAGE DEPTH
# ==============================================================================

# Question: Do more severe events (lower GoldsteinScale) get longer articles?

severity_vs_depth <- events_with_mentions %>%
  filter(!is.na(GoldsteinScale), !is.na(MentionDocLen)) %>%
  mutate(
    severity_bin = cut(
      GoldsteinScale,
      breaks = c(-Inf, -5, 0, 5, Inf),
      labels = c("Severe Conflict", "Mild Conflict", "Mild Cooperation", "Strong Cooperation")
    )
  )

depth_by_severity <- severity_vs_depth %>%
  group_by(severity_bin) %>%
  summarize(
    n_mentions = n(),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  )

print(depth_by_severity)

# Correlation test
cor_test <- cor.test(
  events_with_mentions$GoldsteinScale,
  events_with_mentions$MentionDocLen,
  use = "complete.obs"
)
cat("\nCorrelation between event severity and article length:\n")
print(cor_test)

# ==============================================================================
# SECTION 7B: SEVERITY VS COVERAGE TYPE (WEB/PRINT BY SEVERITY)
# ==============================================================================

# Key question: Do severe events get different types of coverage?
# - Do major outlets cover severe events more?
# - Is web coverage faster but shallower for severe events?

severity_by_source_medium <- events_with_mentions %>%
  filter(!is.na(GoldsteinScale), !is.na(source_medium)) %>%
  mutate(
    severity_bin = cut(
      GoldsteinScale,
      breaks = c(-Inf, -5, 0, 5, Inf),
      labels = c("Severe Conflict", "Mild Conflict", "Mild Cooperation", "Strong Cooperation")
    )
  ) %>%
  group_by(severity_bin, source_medium) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(severity_bin) %>%
  mutate(pct_of_severity = n_mentions / sum(n_mentions) * 100) %>%
  ungroup()

cat("\n=== SEVERITY VS SOURCE MEDIUM ===\n")
print(severity_by_source_medium)

# Major vs minor source coverage by severity
severity_by_source_tier <- events_with_source_class %>%
  filter(!is.na(GoldsteinScale)) %>%
  mutate(
    severity_bin = cut(
      GoldsteinScale,
      breaks = c(-Inf, -5, 0, 5, Inf),
      labels = c("Severe Conflict", "Mild Conflict", "Mild Cooperation", "Strong Cooperation")
    ),
    source_tier = if_else(is_major_source, "Major Source", "Other Source")
  ) %>%
  group_by(severity_bin, source_tier) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(severity_bin) %>%
  mutate(pct_of_severity = n_mentions / sum(n_mentions) * 100) %>%
  ungroup()

cat("\n=== SEVERITY VS SOURCE TIER (MAJOR/OTHER) ===\n")
print(severity_by_source_tier)

# ==============================================================================
# SECTION 7C: COMPREHENSIVE SEVERITY SUMMARY
# ==============================================================================

# Two approaches to severity:
#
# APPROACH 1: GDELT-internal (GoldsteinScale)
#   - Available at EVENT level (granular)
#   - Scale: -10 (most conflictual) to +10 (most cooperative)
#   - Pros: No external data needed, event-level analysis
#   - Cons: Measures event type, not actual casualties/impact
#
# APPROACH 2: External severity (ACLED Fatalities)
#   - Available at COUNTRY-YEAR level (aggregate)
#   - Actual casualty counts
#   - Pros: Real-world impact measure
#   - Cons: Coarser granularity, requires join

cat("\n=== SEVERITY ANALYSIS SUMMARY ===\n")
cat("\n--- Using GoldsteinScale (event-level) ---\n")

# Event-level severity vs coverage volume
event_severity_coverage <- events %>%
  filter(!is.na(GoldsteinScale), !is.na(NumMentions)) %>%
  mutate(
    severity_bin = cut(
      GoldsteinScale,
      breaks = c(-Inf, -5, 0, 5, Inf),
      labels = c("Severe Conflict", "Mild Conflict", "Mild Cooperation", "Strong Cooperation")
    )
  ) %>%
  group_by(severity_bin) %>%
  summarize(
    n_events = n(),
    total_mentions = sum(NumMentions, na.rm = TRUE),
    avg_mentions_per_event = mean(NumMentions, na.rm = TRUE),
    median_mentions = median(NumMentions, na.rm = TRUE),
    avg_sources = mean(NumSources, na.rm = TRUE),
    avg_tone = mean(AvgTone, na.rm = TRUE),
    .groups = "drop"
  )

print(event_severity_coverage)

# Correlation: GoldsteinScale vs NumMentions
cor_severity_mentions <- cor.test(
  events$GoldsteinScale,
  events$NumMentions,
  use = "complete.obs",
  method = "spearman"
)
cat("\nCorrelation (Severity vs Mentions):\n")
cat("Spearman rho:", round(cor_severity_mentions$estimate, 3), "\n")
cat("p-value:", format(cor_severity_mentions$p.value, digits = 3), "\n")
cat("Interpretation: Negative rho = more severe events get MORE mentions\n")

# ==============================================================================
# SECTION 7D: CONFLICT SEVERITY × SOURCE CREDIBILITY ANALYSIS
# ==============================================================================
#
# This section analyzes conflict events only, examining how different
# credibility tiers of sources cover conflicts of varying severity.
#
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("CONFLICT SEVERITY × SOURCE CREDIBILITY ANALYSIS\n")
cat("================================================================\n")

# Join CONFLICT events with classified mentions
conflict_mentions <- mentions %>%
  inner_join(
    events_conflict %>% select(
      GLOBALEVENTID, SQLDATE, Year, MonthYear,
      EventCode, EventRootCode, QuadClass, GoldsteinScale,
      NumMentions, AvgTone, ActionGeo_CountryCode
    ),
    by = "GLOBALEVENTID"
  )

cat("\nConflict mentions (events with QuadClass 3,4):", nrow(conflict_mentions), "\n")

# Add severity classification
conflict_mentions <- conflict_mentions %>%
  mutate(
    conflict_severity = case_when(
      GoldsteinScale <= -5 ~ "Severe (Violence/Military)",
      GoldsteinScale <= 0 ~ "Moderate (Threats/Protests)",
      TRUE ~ "Mild Conflict"
    ),
    conflict_type = case_when(
      QuadClass == 3 ~ "Verbal Conflict",
      QuadClass == 4 ~ "Material Conflict"
    )
  )

# --- Analysis: Severity × Credibility Tier ---
severity_by_credibility <- conflict_mentions %>%
  group_by(conflict_severity, credibility_tier) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(conflict_severity) %>%
  mutate(pct_of_severity = round(n_mentions / sum(n_mentions) * 100, 1)) %>%
  ungroup()

cat("\nConflict Coverage by Severity × Source Tier:\n")
print(severity_by_credibility, n = 20)

# Pivot for easier reading
cat("\nPercentage by credibility tier (within each severity level):\n")
tier_pct <- severity_by_credibility %>%
  select(conflict_severity, credibility_tier, pct_of_severity) %>%
  pivot_wider(names_from = credibility_tier, values_from = pct_of_severity, values_fill = 0)
print(tier_pct)

# --- Analysis: Material vs Verbal Conflict by Source ---
conflict_type_source <- conflict_mentions %>%
  group_by(conflict_type, credibility_tier) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    .groups = "drop"
  ) %>%
  group_by(conflict_type) %>%
  mutate(pct = round(n_mentions / sum(n_mentions) * 100, 1)) %>%
  ungroup()

cat("\n=== MATERIAL VS VERBAL CONFLICT COVERAGE ===\n")
cat("Material Conflict = actual violence, military action\n")
cat("Verbal Conflict = threats, accusations, demands\n\n")
print(conflict_type_source)

# --- Analysis: Correlation - Conflict Severity vs Source Quality ---
conflict_event_level <- conflict_mentions %>%
  group_by(GLOBALEVENTID, GoldsteinScale, QuadClass, ActionGeo_CountryCode) %>%
  summarize(
    n_mentions = n(),
    n_tier1 = sum(credibility_tier == "Tier 1: Major Intl"),
    n_tier2 = sum(str_detect(credibility_tier, "Tier 2")),
    n_tier12 = n_tier1 + n_tier2,
    pct_tier12 = n_tier12 / n_mentions * 100,
    .groups = "drop"
  )

# Correlation: Severity vs % major source coverage
if (nrow(conflict_event_level) > 10) {
  cor_severity_quality <- cor.test(
    conflict_event_level$GoldsteinScale,
    conflict_event_level$pct_tier12,
    method = "spearman",
    use = "complete.obs"
  )

  cat("\n=== CORRELATION: Conflict Severity vs Major Source Coverage ===\n")
  cat("For CONFLICT events only:\n")
  cat("GoldsteinScale vs % Tier 1+2 Coverage\n")
  cat("  Spearman rho:", round(cor_severity_quality$estimate, 3), "\n")
  cat("  p-value:", format(cor_severity_quality$p.value, digits = 3), "\n")
  cat("\n  Interpretation:\n")
  cat("  - Negative rho = more severe conflicts get MORE major coverage\n")
  cat("  - Positive rho = more severe conflicts get LESS major coverage\n")
  cat("  - Near zero = no relationship\n")
}

# --- Top countries for conflict coverage ---
cat("\n=== TOP COUNTRIES - CONFLICT COVERAGE BY SOURCE TIER ===\n")
top_conflict_countries <- conflict_mentions %>%
  count(ActionGeo_CountryCode) %>%
  arrange(desc(n)) %>%
  head(10) %>%
  pull(ActionGeo_CountryCode)

country_conflict_source <- conflict_mentions %>%
  filter(ActionGeo_CountryCode %in% top_conflict_countries) %>%
  group_by(ActionGeo_CountryCode, credibility_tier) %>%
  summarize(
    n_mentions = n(),
    .groups = "drop"
  ) %>%
  group_by(ActionGeo_CountryCode) %>%
  mutate(pct = round(n_mentions / sum(n_mentions) * 100, 1)) %>%
  ungroup()

print(country_conflict_source %>%
        arrange(ActionGeo_CountryCode, desc(n_mentions)), n = 40)

# ==============================================================================
# SECTION 8: FILTER HELPER FUNCTIONS
# ==============================================================================

# These functions let you quickly subset data for specific analyses

# Filter by country
filter_by_country <- function(df, country_codes) {
  df %>% filter(ActionGeo_CountryCode %in% country_codes)
}

# Filter by time period
filter_by_year <- function(df, years) {
  df %>% filter(Year %in% years)
}

# Filter by source medium
filter_by_medium <- function(df, medium_types) {
  df %>% filter(source_medium %in% medium_types)
}

# Filter by event type (QuadClass)
filter_by_event_type <- function(df, quad_classes) {
  df %>% filter(QuadClass %in% quad_classes)
}

# Example usage:
# events_with_mentions %>%
#   filter_by_country(c("US", "UK", "RS")) %>%
#   filter_by_medium(c("Web")) %>%
#   filter_by_event_type(c(3, 4))  # verbal and material conflict only

# ==============================================================================
# SECTION 9: SUMMARY TABLE (ALL DIMENSIONS)
# ==============================================================================

# Master summary combining all key dimensions
master_summary <- events_with_mentions %>%
  filter(!is.na(ActionGeo_CountryCode), !is.na(QuadClass)) %>%
  mutate(
    QuadClass_label = case_when(
      QuadClass == 1 ~ "Verbal Coop",
      QuadClass == 2 ~ "Material Coop",
      QuadClass == 3 ~ "Verbal Conflict",
      QuadClass == 4 ~ "Material Conflict"
    )
  ) %>%
  group_by(ActionGeo_CountryCode, Year, QuadClass_label, source_medium) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n=== MASTER SUMMARY (SAMPLE) ===\n")
print(head(master_summary, 30))

# ==============================================================================
# SECTION 10: NEXT STEPS AND EXTENSIONS
# ==============================================================================

# WITH LARGER DATA:
#
# 1. Build source credibility index
#    - Create a database of source domains with credibility scores
#    - Could use external lists (Media Bias/Fact Check, NewsGuard) or
#    - Derive from GDELT patterns (confidence, doc length, coverage consistency)
#
# 2. Link to severity data (like the old ACLED approach)
#    - Join events by country/date to casualty or impact data
#    - Calculate coverage-per-severity ratios at event level
#
# 3. Temporal analysis
#    - Compare EventTimeDate to MentionTimeDate for response speed
#    - Track coverage lifecycle (initial pickup, peak, decay)
#
# 4. Geographic patterns
#    - Which countries receive more/less coverage per event?
#    - How does source geography affect coverage of different regions?
#
# 5. Actor analysis
#    - Do events involving certain actors (GOV, MIL, COP) get more coverage?
#    - How does coverage differ for state vs non-state actors?
#
# AVAILABLE FILTERS (apply to events_with_mentions):
#   - Country: ActionGeo_CountryCode
#   - Time: Year, MonthYear
#   - Source medium: source_medium (Web, Print/Scholarly, etc.)
#   - Event type: QuadClass (1-4), EventRootCode (CAMEO)
#   - Source tier: Classify MentionSourceName into tiers

# ==============================================================================
# SAVE INTERMEDIATE OUTPUTS
# ==============================================================================

# Uncomment to save key summaries for further analysis

# Pure counts (similar to original approach)
# write_csv(mentions_by_country, "02_data/processed/gdelt_mentions_by_country.csv")
# write_csv(mentions_by_country_year, "02_data/processed/gdelt_mentions_by_country_year.csv")

# Source analysis
# write_csv(source_classified, "02_data/processed/gdelt_source_classification.csv")
# write_csv(mentions_by_medium, "02_data/processed/gdelt_mentions_by_medium.csv")

# Event type analysis
# write_csv(event_type_summary, "02_data/processed/gdelt_event_type_summary.csv")
# write_csv(coverage_by_quadclass, "02_data/processed/gdelt_coverage_by_quadclass.csv")

# Cross-tabulations
# write_csv(mentions_by_country_medium, "02_data/processed/gdelt_mentions_country_medium.csv")
# write_csv(mentions_by_quadclass_medium, "02_data/processed/gdelt_mentions_quadclass_medium.csv")

# Master summary (all dimensions)
# write_csv(master_summary, "02_data/processed/gdelt_master_summary.csv")

# Conflict-only analysis (for ACLED comparison)
write_csv(severity_by_credibility, "02_data/processed/conflict_severity_by_credibility.csv")
write_csv(conflict_event_level, "02_data/processed/conflict_event_level_source_quality.csv")

# Fatality comparison (conflict mentions vs ACLED casualties by country-year)
if (exists("conflict_severity_analysis") && !is.null(conflict_severity_analysis)) {
  write_csv(conflict_severity_analysis, "02_data/processed/conflict_coverage_vs_fatalities.csv")
}

# ==============================================================================
# SUMMARY
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS COMPLETE - SUMMARY\n")
cat("================================================================\n")

cat("\nData Overview:\n")
cat("- Total events:", nrow(events), "\n")
cat("- Total mentions:", nrow(mentions), "\n")
cat("- Conflict events (QuadClass 3,4):", nrow(events_conflict),
    "(", round(nrow(events_conflict)/nrow(events)*100, 1), "%)\n")
cat("- Conflict mentions:", nrow(conflict_mentions), "\n")

cat("\nKey Methodological Notes:\n")
cat("- ACLED only covers conflicts (violence, protests, battles)\n")
cat("- When comparing to ACLED fatalities, use CONFLICT events only\n")
cat("- QuadClass 3 = Verbal Conflict, 4 = Material Conflict\n")
cat("- GoldsteinScale: -10 (most conflictual) to +10 (most cooperative)\n")

cat("\nOutputs saved to 02_data/processed/:\n")
cat("- conflict_severity_by_credibility.csv (severity × source tier breakdown)\n")
cat("- conflict_event_level_source_quality.csv (event-level source quality metrics)\n")
cat("- conflict_coverage_vs_fatalities.csv (ACLED fatalities vs conflict mentions)\n")

cat("\n================================================================\n")
