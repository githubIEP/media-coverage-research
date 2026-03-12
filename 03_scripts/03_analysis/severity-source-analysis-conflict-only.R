# ==============================================================================
# SEVERITY × SOURCE TYPE ANALYSIS - CONFLICT EVENTS ONLY
# ==============================================================================
#
# METHODOLOGICAL NOTE:
# ACLED data covers ONLY conflict events (violence, protests, battles).
# Therefore, when comparing GDELT coverage to ACLED fatalities, we must
# filter GDELT to conflict events only (QuadClass 3, 4 or GoldsteinScale < 0).
#
# This ensures an apples-to-apples comparison.
#
# ==============================================================================

library(tidyverse)
library(scales)
library(rio)
options(scipen = 999)

# ==============================================================================
# LOAD DATA
# ==============================================================================

events <- read_csv("02_data/processed/gdelt_sample_clean.csv", show_col_types = FALSE)
mentions <- read_csv("02_data/processed/GDELT_Sample_Mentions_Clean.csv", show_col_types = FALSE)

cat("Total Events:", nrow(events), "\n")
cat("Total Mentions:", nrow(mentions), "\n")

# ==============================================================================
# FILTER TO CONFLICT EVENTS ONLY
# ==============================================================================

# Two ways to define "conflict":
# 1. QuadClass: 3 = Verbal Conflict, 4 = Material Conflict
# 2. GoldsteinScale < 0 (negative = conflictual)

# Using QuadClass (more precise)
events_conflict <- events %>%
  filter(QuadClass %in% c(3, 4))

# Alternative: Using GoldsteinScale
# events_conflict <- events %>%
#   filter(GoldsteinScale < 0)

cat("\n=== FILTERING TO CONFLICT EVENTS ONLY ===\n")
cat("Conflict events (QuadClass 3,4):", nrow(events_conflict),
    "(", round(nrow(events_conflict)/nrow(events)*100, 1), "% of total)\n")

# Show breakdown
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

# ==============================================================================
# SOURCE CLASSIFICATION
# ==============================================================================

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

# Classify mentions
mentions_classified <- mentions %>%
  mutate(
    credibility_tier = classify_credibility(MentionSourceName),
    source_geography = classify_geography(MentionSourceName)
  )

# ==============================================================================
# JOIN MENTIONS WITH CONFLICT EVENTS ONLY
# ==============================================================================

# Join mentions with CONFLICT events only
conflict_mentions <- mentions_classified %>%
  inner_join(
    events_conflict %>% select(
      GLOBALEVENTID, SQLDATE, Year, MonthYear,
      EventCode, EventRootCode, QuadClass, GoldsteinScale,
      NumMentions, AvgTone,
      ActionGeo_CountryCode
    ),
    by = "GLOBALEVENTID"
  )

cat("\nConflict mentions:", nrow(conflict_mentions), "\n")

# Add severity bins (for conflict events, more negative = more severe)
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

# ==============================================================================
# ANALYSIS 1: CONFLICT SEVERITY × SOURCE CREDIBILITY
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 1: DO SEVERE CONFLICTS GET MORE MAJOR SOURCE COVERAGE?\n")
cat("================================================================\n")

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

# ==============================================================================
# ANALYSIS 2: MATERIAL VS VERBAL CONFLICT × SOURCE TYPE
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 2: MATERIAL VS VERBAL CONFLICT COVERAGE\n")
cat("================================================================\n")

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

cat("\nMaterial Conflict = actual violence, military action\n")
cat("Verbal Conflict = threats, accusations, demands\n\n")
print(conflict_type_source)

# ==============================================================================
# ANALYSIS 3: ACLED FATALITIES × CONFLICT COVERAGE BY SOURCE TYPE
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 3: ACLED FATALITIES VS CONFLICT COVERAGE BY SOURCE TYPE\n")
cat("================================================================\n")

if (file.exists("02_data/raw/aclded-hdx-civilian-casualty.xlsx")) {

  # Load ACLED
  tmp2 <- rio::import("02_data/raw/aclded-hdx-civilian-casualty.xlsx", sheet = "HRP_1")
  tmp3 <- rio::import("02_data/raw/aclded-hdx-civilian-casualty.xlsx", sheet = "HRP_2")

  fatalities <- bind_rows(
    tmp2 %>% group_by(ISO3, Year) %>% summarize(casualty = sum(Fatalities), .groups = "drop"),
    tmp3 %>% group_by(ISO3, Year) %>% summarize(casualty = sum(Fatalities), .groups = "drop")
  ) %>%
    rename(geocode = ISO3, year = Year) %>%
    mutate(year = as.integer(year))

  # Aggregate CONFLICT mentions by country-year-source tier
  conflict_by_country_year <- conflict_mentions %>%
    mutate(
      geocode = countrycode::countrycode(ActionGeo_CountryCode, "iso2c", "iso3c", warn = FALSE)
    ) %>%
    filter(!is.na(geocode)) %>%
    group_by(geocode, Year, credibility_tier) %>%
    summarize(
      n_mentions = n(),
      n_events = n_distinct(GLOBALEVENTID),
      .groups = "drop"
    )

  # Pivot to get columns for each tier
  conflict_wide <- conflict_by_country_year %>%
    pivot_wider(
      names_from = credibility_tier,
      values_from = c(n_mentions, n_events),
      values_fill = 0
    )

  # Calculate totals
  mention_cols <- names(conflict_wide)[str_detect(names(conflict_wide), "^n_mentions_")]
  conflict_wide <- conflict_wide %>%
    mutate(
      total_conflict_mentions = rowSums(select(., all_of(mention_cols)), na.rm = TRUE)
    )

  # Join with fatalities
  conflict_fatalities <- conflict_wide %>%
    rename(year = Year) %>%
    left_join(fatalities, by = c("geocode", "year")) %>%
    filter(!is.na(casualty), casualty > 0)

  cat("\nCountries with CONFLICT coverage + ACLED fatalities:\n")
  print(conflict_fatalities %>%
          select(geocode, year, casualty, total_conflict_mentions, starts_with("n_mentions_Tier")) %>%
          arrange(desc(casualty)) %>%
          head(15), width = 200)

  # Correlations
  if (nrow(conflict_fatalities) > 5) {

    cat("\n=== CORRELATIONS (Conflict Events Only) ===\n")

    # Fatalities vs total conflict mentions
    cor_total <- cor.test(
      conflict_fatalities$casualty,
      conflict_fatalities$total_conflict_mentions,
      method = "spearman"
    )
    cat("\nFatalities vs Total Conflict Mentions:\n")
    cat("  Spearman rho:", round(cor_total$estimate, 3), "\n")
    cat("  p-value:", format(cor_total$p.value, digits = 3), "\n")

    # Fatalities vs Tier 3 mentions
    tier3_col <- "n_mentions_Tier 3: Regional/Other"
    if (tier3_col %in% names(conflict_fatalities)) {
      cor_tier3 <- cor.test(
        conflict_fatalities$casualty,
        conflict_fatalities[[tier3_col]],
        method = "spearman"
      )
      cat("\nFatalities vs Tier 3 (Regional) Conflict Mentions:\n")
      cat("  Spearman rho:", round(cor_tier3$estimate, 3), "\n")
      cat("  p-value:", format(cor_tier3$p.value, digits = 3), "\n")
    }

    # Calculate ratio metrics
    conflict_fatalities <- conflict_fatalities %>%
      mutate(
        mentions_per_casualty = total_conflict_mentions / casualty,
        coverage_score = scales::rescale(log(mentions_per_casualty + 1), to = c(0, 100))
      )

    cat("\n=== COVERAGE PER CASUALTY (Conflict Events Only) ===\n")
    print(conflict_fatalities %>%
            select(geocode, year, casualty, total_conflict_mentions,
                   mentions_per_casualty, coverage_score) %>%
            arrange(desc(mentions_per_casualty)) %>%
            head(15))
  }

} else {
  cat("\nACLED file not found.\n")
}

# ==============================================================================
# ANALYSIS 4: BY COUNTRY - CONFLICT COVERAGE PATTERNS
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 4: CONFLICT COVERAGE BY COUNTRY × SOURCE TYPE\n")
cat("================================================================\n")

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

cat("\nConflict Coverage by Country × Source Tier:\n")
print(country_conflict_source %>%
        arrange(ActionGeo_CountryCode, desc(n_mentions)), n = 40)

# ==============================================================================
# ANALYSIS 5: STATISTICAL SUMMARY - CONFLICT SEVERITY VS SOURCE QUALITY
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 5: CORRELATION - CONFLICT SEVERITY VS SOURCE QUALITY\n")
cat("================================================================\n")

# Aggregate to event level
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
cor_severity_quality <- cor.test(
  conflict_event_level$GoldsteinScale,
  conflict_event_level$pct_tier12,
  method = "spearman",
  use = "complete.obs"
)

cat("\nFor CONFLICT events only:\n")
cat("Correlation: GoldsteinScale vs % Tier 1+2 Coverage\n")
cat("  Spearman rho:", round(cor_severity_quality$estimate, 3), "\n")
cat("  p-value:", format(cor_severity_quality$p.value, digits = 3), "\n")
cat("\n  Interpretation:\n")
cat("  - Negative rho = more severe conflicts get MORE major coverage\n")
cat("  - Positive rho = more severe conflicts get LESS major coverage\n")
cat("  - Near zero = no relationship\n")

# ==============================================================================
# SUMMARY
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("SUMMARY - CONFLICT EVENTS ONLY ANALYSIS\n")
cat("================================================================\n")

cat("\nMethodology:\n")
cat("- Filtered GDELT to QuadClass 3 (Verbal Conflict) and 4 (Material Conflict)\n")
cat("- This matches ACLED's scope: armed conflict, violence, protests\n")
cat("- Excluded: diplomatic meetings, aid, agreements, cooperation\n")

cat("\nKey metrics:\n")
cat("- Total events:", nrow(events), "\n")
cat("- Conflict events:", nrow(events_conflict),
    "(", round(nrow(events_conflict)/nrow(events)*100, 1), "%)\n")
cat("- Conflict mentions:", nrow(conflict_mentions), "\n")

cat("\n================================================================\n")

# Save outputs
write_csv(severity_by_credibility, "02_data/processed/conflict_severity_by_credibility.csv")
write_csv(conflict_event_level, "02_data/processed/conflict_event_level_source_quality.csv")
cat("\nOutputs saved to 02_data/processed/\n")
