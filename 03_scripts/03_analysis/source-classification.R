# ==============================================================================
# SOURCE CLASSIFICATION ANALYSIS
# ==============================================================================

library(tidyverse)

mentions <- read_csv('02_data/processed/GDELT_Sample_Mentions_Clean.csv', show_col_types = FALSE)

# Get all unique sources with counts
sources <- mentions %>%
  group_by(MentionSourceName) %>%
  summarize(
    n_mentions = n(),
    n_events = n_distinct(GLOBALEVENTID),
    avg_confidence = mean(Confidence, na.rm = TRUE),
    avg_doc_length = mean(MentionDocLen, na.rm = TRUE),
    avg_tone = mean(MentionDocTone, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(n_mentions))

cat('=== TOP 50 SOURCES ===\n')
print(sources %>% head(50), n = 50)

cat('\n\n=== TOTAL UNIQUE SOURCES:', n_distinct(sources$MentionSourceName), '===\n')

# ==============================================================================
# CLASSIFICATION DIMENSIONS
# ==============================================================================

# 1. CREDIBILITY TIER - Based on known major outlets
tier1_major_international <- c(
  "reuters.com", "apnews.com", "afp.com",                    # Wire services
  "bbc.com", "bbc.co.uk", "cnn.com", "nytimes.com",          # Major broadcasters/papers
  "washingtonpost.com", "theguardian.com", "ft.com",
  "economist.com", "wsj.com", "bloomberg.com",
  "aljazeera.com", "dw.com", "france24.com"                  # International
)

tier2_national_major <- c(
  "usatoday.com", "latimes.com", "chicagotribune.com",       # US major
  "telegraph.co.uk", "independent.co.uk", "mirror.co.uk",    # UK major
  "thehindu.com", "timesofindia.indiatimes.com",             # India major
  "smh.com.au", "abc.net.au",                                # Australia
  "globalnews.ca", "cbc.ca",                                 # Canada
  "straitstimes.com", "scmp.com"                             # Asia
)

# 2. SOURCE TYPE - Based on domain patterns and known sites
classify_source_type <- function(source) {
  case_when(
    str_detect(source, "\\.gov($|\\.)") ~ "Government",
    str_detect(source, "\\.edu($|\\.)") ~ "Academic",
    str_detect(source, "\\.mil($|\\.)") ~ "Military",
    str_detect(source, "\\.org($|\\.)") ~ "NGO/Organization",
    str_detect(source, "yahoo\\.com|msn\\.com|aol\\.com") ~ "Aggregator/Portal",
    str_detect(source, "blog|wordpress|medium\\.com|substack") ~ "Blog/Opinion",
    str_detect(source, "twitter\\.com|facebook\\.com|reddit\\.com") ~ "Social Media",
    str_detect(source, "reuters|apnews|afp\\.com") ~ "Wire Service",
    TRUE ~ "News/Media"
  )
}

# 3. GEOGRAPHY - Based on TLD and known outlets
classify_geography <- function(source) {
  case_when(
    # Country TLDs
    str_detect(source, "\\.uk($|\\.)") ~ "UK",
    str_detect(source, "\\.au($|\\.)") ~ "Australia",
    str_detect(source, "\\.ca($|\\.)") ~ "Canada",
    str_detect(source, "\\.in($|\\.)") ~ "India",
    str_detect(source, "\\.ng($|\\.)") ~ "Nigeria",
    str_detect(source, "\\.za($|\\.)") ~ "South Africa",
    str_detect(source, "\\.pk($|\\.)") ~ "Pakistan",
    str_detect(source, "\\.de($|\\.)") ~ "Germany",
    str_detect(source, "\\.fr($|\\.)") ~ "France",
    str_detect(source, "\\.jp($|\\.)") ~ "Japan",
    str_detect(source, "\\.cn($|\\.)") ~ "China",
    str_detect(source, "\\.my($|\\.)") ~ "Malaysia",
    str_detect(source, "\\.sg($|\\.)") ~ "Singapore",
    str_detect(source, "\\.ph($|\\.)") ~ "Philippines",
    str_detect(source, "\\.ie($|\\.)") ~ "Ireland",
    str_detect(source, "\\.nz($|\\.)") ~ "New Zealand",
    str_detect(source, "\\.ke($|\\.)") ~ "Kenya",
    str_detect(source, "\\.gh($|\\.)") ~ "Ghana",
    # Known US outlets (most .com are US-based)
    str_detect(source, "nytimes|washingtonpost|usatoday|cnn\\.com|foxnews|nbcnews|cbsnews|abcnews") ~ "USA",
    str_detect(source, "\\.com($|\\.)") ~ "USA/International",  # Default for .com
    TRUE ~ "Other/Unknown"
  )
}

# 4. CREDIBILITY TIER
classify_credibility <- function(source, tier1, tier2) {
  case_when(
    source %in% tier1 ~ "Tier 1: Major International",
    source %in% tier2 ~ "Tier 2: National Major",
    str_detect(source, "\\.gov($|\\.)") ~ "Tier 2: Government",
    str_detect(source, "\\.edu($|\\.)") ~ "Tier 2: Academic",
    str_detect(source, "reuters|apnews|afp") ~ "Tier 1: Wire Service",
    str_detect(source, "blog|wordpress|substack") ~ "Tier 4: Blog/Opinion",
    TRUE ~ "Tier 3: Regional/Local/Other"
  )
}

# Apply classifications
sources_classified <- sources %>%
  mutate(
    source_type = classify_source_type(MentionSourceName),
    geography = classify_geography(MentionSourceName),
    credibility_tier = classify_credibility(MentionSourceName, tier1_major_international, tier2_national_major)
  )

# ==============================================================================
# SUMMARIES BY CLASSIFICATION
# ==============================================================================

cat('\n\n=== BY CREDIBILITY TIER ===\n')
tier_summary <- sources_classified %>%
  group_by(credibility_tier) %>%
  summarize(
    n_sources = n(),
    total_mentions = sum(n_mentions),
    avg_doc_length = weighted.mean(avg_doc_length, n_mentions, na.rm = TRUE),
    avg_confidence = weighted.mean(avg_confidence, n_mentions, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(credibility_tier)
print(tier_summary)

cat('\n\n=== BY SOURCE TYPE ===\n')
type_summary <- sources_classified %>%
  group_by(source_type) %>%
  summarize(
    n_sources = n(),
    total_mentions = sum(n_mentions),
    avg_doc_length = weighted.mean(avg_doc_length, n_mentions, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(total_mentions))
print(type_summary)

cat('\n\n=== BY GEOGRAPHY ===\n')
geo_summary <- sources_classified %>%
  group_by(geography) %>%
  summarize(
    n_sources = n(),
    total_mentions = sum(n_mentions),
    .groups = 'drop'
  ) %>%
  arrange(desc(total_mentions))
print(geo_summary)

cat('\n\n=== SAMPLE CLASSIFIED SOURCES ===\n')
print(sources_classified %>%
        select(MentionSourceName, n_mentions, credibility_tier, source_type, geography) %>%
        head(30), n = 30)

# ==============================================================================
# CROSS-TABULATION: CREDIBILITY x GEOGRAPHY
# ==============================================================================

cat('\n\n=== CREDIBILITY BY GEOGRAPHY ===\n')
cross_tab <- sources_classified %>%
  group_by(credibility_tier, geography) %>%
  summarize(
    n_sources = n(),
    total_mentions = sum(n_mentions),
    .groups = 'drop'
  ) %>%
  filter(total_mentions > 10) %>%
  arrange(credibility_tier, desc(total_mentions))
print(cross_tab, n = 40)

# Save classified sources
write_csv(sources_classified, "02_data/processed/gdelt_sources_classified.csv")
cat('\n\nClassified sources saved to: 02_data/processed/gdelt_sources_classified.csv\n')
