# ==============================================================================
# SEVERITY × SOURCE TYPE ANALYSIS
# ==============================================================================
#
# RESEARCH QUESTIONS:
# 1. Do severe events get more coverage from major/credible sources?
# 2. Does source geography affect coverage of events in different countries?
# 3. How does coverage by source type vary over time for severe vs mild events?
# 4. Is there a correlation between fatalities (ACLED) and coverage by source type?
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

cat("Events:", nrow(events), "| Mentions:", nrow(mentions), "\n")

# ==============================================================================
# SOURCE CLASSIFICATION FUNCTIONS
# ==============================================================================

# Credibility tiers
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

classify_source_type <- function(source) {
  case_when(
    str_detect(source, "\\.gov($|\\.)") ~ "Government",
    str_detect(source, "\\.edu($|\\.)") ~ "Academic",
    str_detect(source, "\\.org($|\\.)") ~ "NGO/Org",
    str_detect(source, "yahoo|msn\\.com|aol") ~ "Aggregator",
    str_detect(source, "blog|wordpress|medium|substack") ~ "Blog",
    str_detect(source, "reuters|apnews|afp") ~ "Wire Service",
    TRUE ~ "News/Media"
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
    str_detect(source, "\\.cn($|\\.)") ~ "China",
    str_detect(source, "\\.de($|\\.)") ~ "Germany",
    str_detect(source, "\\.fr($|\\.)") ~ "France",
    str_detect(source, "nytimes|washingtonpost|usatoday|cnn\\.com|foxnews|nbcnews|cbsnews") ~ "USA",
    str_detect(source, "\\.com($|\\.)") ~ "USA/Intl",
    TRUE ~ "Other"
  )
}

# ==============================================================================
# CLASSIFY MENTIONS
# ==============================================================================

mentions_classified <- mentions %>%
  mutate(
    credibility_tier = classify_credibility(MentionSourceName),
    source_type = classify_source_type(MentionSourceName),
    source_geography = classify_geography(MentionSourceName)
  )

# ==============================================================================
# JOIN WITH EVENTS
# ==============================================================================

events_mentions <- mentions_classified %>%
  left_join(
    events %>% select(
      GLOBALEVENTID, SQLDATE, Year, MonthYear,
      EventCode, EventRootCode, QuadClass, GoldsteinScale,
      NumMentions, AvgTone,
      ActionGeo_CountryCode, Actor1CountryCode, Actor2CountryCode
    ),
    by = "GLOBALEVENTID"
  ) %>%
  filter(!is.na(QuadClass))  # Keep only matched records

# Add severity bins
events_mentions <- events_mentions %>%
  mutate(
    severity_bin = cut(
      GoldsteinScale,
      breaks = c(-Inf, -5, 0, 5, Inf),
      labels = c("Severe Conflict", "Mild Conflict", "Mild Cooperation", "Strong Cooperation")
    ),
    is_conflict = QuadClass %in% c(3, 4)
  )

cat("\nMatched mentions:", nrow(events_mentions), "\n")

# ==============================================================================
# ANALYSIS 1: CREDIBILITY TIER × SEVERITY (GOLDSTEIN)
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 1: DO SEVERE EVENTS GET MORE CREDIBLE SOURCE COVERAGE?\n")
cat("================================================================\n")

severity_by_credibility <- events_mentions %>%
  group_by(severity_bin, credibility_tier) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(severity_bin) %>%
  mutate(
    pct_of_severity = round(n_mentions / sum(n_mentions) * 100, 1)
  ) %>%
  ungroup() %>%
  arrange(severity_bin, credibility_tier)

cat("\nMentions by Severity × Credibility Tier:\n")
print(severity_by_credibility, n = 30)

# Pivot to compare tiers across severity
cat("\nPercentage of coverage by credibility tier (within each severity level):\n")
tier_comparison <- severity_by_credibility %>%
  select(severity_bin, credibility_tier, pct_of_severity) %>%
  pivot_wider(names_from = credibility_tier, values_from = pct_of_severity)
print(tier_comparison)

# ==============================================================================
# ANALYSIS 2: SOURCE TYPE × SEVERITY
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 2: WHICH SOURCE TYPES COVER SEVERE EVENTS?\n")
cat("================================================================\n")

severity_by_source_type <- events_mentions %>%
  group_by(severity_bin, source_type) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    .groups = "drop"
  ) %>%
  group_by(severity_bin) %>%
  mutate(pct_of_severity = round(n_mentions / sum(n_mentions) * 100, 1)) %>%
  ungroup()

cat("\nMentions by Severity × Source Type:\n")
print(severity_by_source_type %>% arrange(severity_bin, desc(n_mentions)), n = 30)

# ==============================================================================
# ANALYSIS 3: SOURCE GEOGRAPHY × EVENT COUNTRY
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 3: DO LOCAL SOURCES COVER LOCAL EVENTS MORE?\n")
cat("================================================================\n")

# Focus on top event countries
top_event_countries <- events_mentions %>%
  count(ActionGeo_CountryCode) %>%
  arrange(desc(n)) %>%
  head(10) %>%
  pull(ActionGeo_CountryCode)

geo_coverage <- events_mentions %>%
  filter(ActionGeo_CountryCode %in% top_event_countries) %>%
  group_by(ActionGeo_CountryCode, source_geography) %>%
  summarize(
    n_mentions = n(),
    .groups = "drop"
  ) %>%
  group_by(ActionGeo_CountryCode) %>%
  mutate(pct = round(n_mentions / sum(n_mentions) * 100, 1)) %>%
  ungroup() %>%
  filter(n_mentions >= 5)

cat("\nSource Geography × Event Country (where event occurred vs where source is from):\n")
print(geo_coverage %>% arrange(ActionGeo_CountryCode, desc(n_mentions)), n = 50)

# ==============================================================================
# ANALYSIS 4: TIME TRENDS - SEVERITY × SOURCE TYPE
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 4: HOW DOES COVERAGE BY SOURCE TYPE CHANGE OVER TIME?\n")
cat("================================================================\n")

time_severity_source <- events_mentions %>%
  filter(!is.na(MonthYear)) %>%
  group_by(MonthYear, severity_bin, credibility_tier) %>%
  summarize(
    n_mentions = n(),
    .groups = "drop"
  ) %>%
  group_by(MonthYear, severity_bin) %>%
  mutate(pct = round(n_mentions / sum(n_mentions) * 100, 1)) %>%
  ungroup()

cat("\nCoverage by Month × Severity × Credibility:\n")
print(time_severity_source %>% arrange(MonthYear, severity_bin, credibility_tier), n = 50)

# ==============================================================================
# ANALYSIS 5: CORRELATION - SEVERITY METRICS VS SOURCE QUALITY
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 5: STATISTICAL CORRELATIONS\n")
cat("================================================================\n")

# Aggregate to event level with source quality metrics
event_level <- events_mentions %>%
  group_by(GLOBALEVENTID, GoldsteinScale, QuadClass, ActionGeo_CountryCode, Year) %>%
  summarize(
    n_mentions = n(),
    n_tier1_mentions = sum(credibility_tier == "Tier 1: Major Intl", na.rm = TRUE),
    n_tier2_mentions = sum(str_detect(credibility_tier, "Tier 2"), na.rm = TRUE),
    pct_tier1 = n_tier1_mentions / n_mentions * 100,
    pct_tier12 = (n_tier1_mentions + n_tier2_mentions) / n_mentions * 100,
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    .groups = "drop"
  )

# Correlation: GoldsteinScale vs % Tier 1 coverage
cor_goldstein_tier1 <- cor.test(
  event_level$GoldsteinScale,
  event_level$pct_tier1,
  method = "spearman",
  use = "complete.obs"
)

cat("\nCorrelation: Event Severity (GoldsteinScale) vs % Tier 1 Coverage\n")
cat("  Spearman rho:", round(cor_goldstein_tier1$estimate, 3), "\n")
cat("  p-value:", format(cor_goldstein_tier1$p.value, digits = 3), "\n")
cat("  Interpretation: Negative = more severe events get MORE Tier 1 coverage\n")

# Correlation: GoldsteinScale vs % Tier 1+2 coverage
cor_goldstein_tier12 <- cor.test(
  event_level$GoldsteinScale,
  event_level$pct_tier12,
  method = "spearman",
  use = "complete.obs"
)

cat("\nCorrelation: Event Severity vs % Tier 1+2 (Major) Coverage\n")
cat("  Spearman rho:", round(cor_goldstein_tier12$estimate, 3), "\n")
cat("  p-value:", format(cor_goldstein_tier12$p.value, digits = 3), "\n")

# ==============================================================================
# ANALYSIS 6: ACLED FATALITIES × SOURCE TYPE
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 6: FATALITIES (ACLED) VS SOURCE TYPE COVERAGE\n")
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

  # Aggregate mentions by country-year-source type
  mentions_by_country_year_source <- events_mentions %>%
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
  mentions_wide <- mentions_by_country_year_source %>%
    pivot_wider(
      names_from = credibility_tier,
      values_from = c(n_mentions, n_events),
      values_fill = 0
    )

  # Join with fatalities
  coverage_fatalities <- mentions_wide %>%
    rename(year = Year) %>%
    left_join(fatalities, by = c("geocode", "year")) %>%
    filter(!is.na(casualty), casualty > 0)

  if (nrow(coverage_fatalities) > 5) {
    cat("\nCountries with fatality data matched:\n")
    print(coverage_fatalities %>%
            select(geocode, year, casualty, starts_with("n_mentions")) %>%
            arrange(desc(casualty)) %>%
            head(15))

    # Calculate totals
    coverage_fatalities <- coverage_fatalities %>%
      mutate(
        total_mentions = rowSums(select(., starts_with("n_mentions_")), na.rm = TRUE)
      )

    # Correlation: fatalities vs total mentions
    if (sum(!is.na(coverage_fatalities$total_mentions)) > 5) {
      cor_fat_mentions <- cor.test(
        coverage_fatalities$casualty,
        coverage_fatalities$total_mentions,
        method = "spearman"
      )

      cat("\nCorrelation: Fatalities vs Total Mentions\n")
      cat("  Spearman rho:", round(cor_fat_mentions$estimate, 3), "\n")
      cat("  p-value:", format(cor_fat_mentions$p.value, digits = 3), "\n")
    }

    # Check if Tier 1 column exists
    tier1_col <- names(coverage_fatalities)[str_detect(names(coverage_fatalities), "n_mentions_Tier 1")]
    if (length(tier1_col) > 0) {
      cor_fat_tier1 <- cor.test(
        coverage_fatalities$casualty,
        coverage_fatalities[[tier1_col[1]]],
        method = "spearman"
      )

      cat("\nCorrelation: Fatalities vs Tier 1 Mentions\n")
      cat("  Spearman rho:", round(cor_fat_tier1$estimate, 3), "\n")
      cat("  p-value:", format(cor_fat_tier1$p.value, digits = 3), "\n")
    }
  }

} else {
  cat("\nACLED fatalities file not found. Skipping this analysis.\n")
}

# ==============================================================================
# ANALYSIS 7: BY COUNTRY - SEVERE EVENTS × SOURCE TYPE
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("ANALYSIS 7: BY COUNTRY - HOW ARE SEVERE EVENTS COVERED?\n")
cat("================================================================\n")

country_severity_source <- events_mentions %>%
  filter(ActionGeo_CountryCode %in% top_event_countries) %>%
  filter(severity_bin %in% c("Severe Conflict", "Mild Conflict")) %>%  # Focus on conflicts
  group_by(ActionGeo_CountryCode, severity_bin, credibility_tier) %>%
  summarize(
    n_mentions = n(),
    .groups = "drop"
  ) %>%
  group_by(ActionGeo_CountryCode, severity_bin) %>%
  mutate(pct = round(n_mentions / sum(n_mentions) * 100, 1)) %>%
  ungroup() %>%
  filter(n_mentions >= 3)

cat("\nConflict Coverage by Country × Severity × Source Tier:\n")
print(country_severity_source %>%
        arrange(ActionGeo_CountryCode, severity_bin, credibility_tier), n = 60)

# ==============================================================================
# SUMMARY
# ==============================================================================

cat("\n")
cat("================================================================\n")
cat("SUMMARY OF FINDINGS\n")
cat("================================================================\n")

cat("\n1. SEVERITY × CREDIBILITY:\n")
cat("   - Check if Tier 1/2 sources cover severe events more than Tier 3/4\n")

cat("\n2. SOURCE TYPE:\n")
cat("   - Which types (News, Wire, NGO, Academic) focus on conflicts?\n")

cat("\n3. GEOGRAPHY:\n")
cat("   - Do local sources cover local events more?\n")
cat("   - Is there 'parachute journalism' (foreign sources covering foreign events)?\n")

cat("\n4. CORRELATIONS:\n")
cat("   - GoldsteinScale vs Source Quality: rho =", round(cor_goldstein_tier1$estimate, 3), "\n")
cat("   - Interpretation: ",
    ifelse(cor_goldstein_tier1$estimate < 0,
           "More severe events get MORE major source coverage",
           "More severe events get LESS major source coverage"), "\n")

cat("\n================================================================\n")
cat("Script complete.\n")

# ==============================================================================
# SAVE OUTPUTS
# ==============================================================================

write_csv(severity_by_credibility, "02_data/processed/severity_by_credibility.csv")
write_csv(event_level, "02_data/processed/event_level_source_quality.csv")
cat("\nOutputs saved to 02_data/processed/\n")
