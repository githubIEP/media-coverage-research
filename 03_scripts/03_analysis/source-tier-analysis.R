# =============================================================================
# PHASE 5: SOURCE-TIER ANALYSIS
# =============================================================================
# Analyzes how different media types (wire services, major outlets, regional,
# local, digital-native) cover conflicts differently
#
# Milestones:
#   5.1 Source Classification
#   5.2 Source-Tier Coverage Volumes
#   5.3 Coverage Gap by Source Tier
#   5.4 Source Diversity Analysis
#   5.5 Temporal Patterns by Source Tier
#
# Inputs:
#   - 02_data/raw/GPI2026/GDELTMentions.csv (source-level GDELT data)
#   - 02_data/processed/acled_gdelt_monthly.csv (joined ACLED-GDELT data)
#
# Outputs:
#   - 02_data/processed/source_classification.csv (domain classifications)
#   - 02_data/processed/coverage_by_tier.csv
#   - 02_data/processed/coverage_gap_by_tier.csv
#   - 02_data/processed/source_diversity_metrics.csv
#   - 04_outputs/charts/tier_coverage_*.png
# =============================================================================

library(tidyverse)
library(scales)

# =============================================================================
# CONFIGURATION
# =============================================================================

# File paths
MENTIONS_FILE <- "02_data/raw/GPI2026/GDELTMentions.csv"
ACLED_GDELT_FILE <- "02_data/processed/GPI2026/acled_gdelt_joined.csv"
OUTPUT_DIR <- "02_data/processed/GPI2026"
CHART_DIR <- "04_outputs/charts"

# Conflict event codes (CAMEO)
CONFLICT_CODES <- c("14", "18", "19", "20")

# Number of top domains to analyze for classification
TOP_N_DOMAINS <- 500

# =============================================================================
# KNOWN SOURCE CLASSIFICATIONS
# =============================================================================
# Pre-defined classifications for major known sources
# Tiers:
#   1 = Wire Services (AP, Reuters, AFP)
#   2 = Major International (BBC, CNN, NYT, Guardian, etc.)
#   3 = Regional/National (major national papers, regional broadcasters)
#   4 = Local/Niche (local papers, specialized outlets)
#   5 = Digital-Native (online-only, blogs, aggregators)

KNOWN_SOURCES <- tribble(
  ~domain_pattern, ~tier, ~tier_name,
  # --- Tier 1: Wire Services ---
  "apnews.com", 1, "Wire Service",
  "ap.org", 1, "Wire Service",
  "reuters.com", 1, "Wire Service",
  "afp.com", 1, "Wire Service",
  "news.yahoo.com", 1, "Wire Service",  # Often wire content
  "upi.com", 1, "Wire Service",
  "xinhuanet.com", 1, "Wire Service",
  "itar-tass.com", 1, "Wire Service",
  "tass.com", 1, "Wire Service",
  "ria.ru", 1, "Wire Service",
  "efe.com", 1, "Wire Service",
  "prnewswire.com", 1, "Wire Service",


  # --- Tier 2: Major International ---
  "bbc.com", 2, "Major International",
  "bbc.co.uk", 2, "Major International",
  "cnn.com", 2, "Major International",
  "nytimes.com", 2, "Major International",
  "washingtonpost.com", 2, "Major International",
  "theguardian.com", 2, "Major International",
  "aljazeera.com", 2, "Major International",
  "aljazeera.net", 2, "Major International",
  "dw.com", 2, "Major International",
  "france24.com", 2, "Major International",
  "rt.com", 2, "Major International",
  "economist.com", 2, "Major International",
  "ft.com", 2, "Major International",
  "wsj.com", 2, "Major International",
  "nbcnews.com", 2, "Major International",
  "cbsnews.com", 2, "Major International",
  "abcnews.go.com", 2, "Major International",
  "foxnews.com", 2, "Major International",
  "usatoday.com", 2, "Major International",
  "latimes.com", 2, "Major International",
  "time.com", 2, "Major International",
  "newsweek.com", 2, "Major International",
  "independent.co.uk", 2, "Major International",
  "telegraph.co.uk", 2, "Major International",
  "spiegel.de", 2, "Major International",
  "lemonde.fr", 2, "Major International",
  "elpais.com", 2, "Major International",
  "scmp.com", 2, "Major International",
  "thehindu.com", 2, "Major International",
  "timesofindia.indiatimes.com", 2, "Major International",
  "globalnews.ca", 2, "Major International",
  "abc.net.au", 2, "Major International",
  "news.sky.com", 2, "Major International",
  "skynews.com.au", 2, "Major International",

  # --- Tier 3: Regional/National ---
  "chicagotribune.com", 3, "Regional/National",
  "bostonglobe.com", 3, "Regional/National",
  "sfchronicle.com", 3, "Regional/National",
  "denverpost.com", 3, "Regional/National",
  "seattletimes.com", 3, "Regional/National",
  "dallasnews.com", 3, "Regional/National",
  "houstonchronicle.com", 3, "Regional/National",
  "miamiherald.com", 3, "Regional/National",
  "sun-sentinel.com", 3, "Regional/National",
  "orlandosentinel.com", 3, "Regional/National",
  "startribune.com", 3, "Regional/National",
  "jsonline.com", 3, "Regional/National",
  "freep.com", 3, "Regional/National",
  "detroitnews.com", 3, "Regional/National",
  "dispatch.com", 3, "Regional/National",
  "cleveland.com", 3, "Regional/National",
  "philly.com", 3, "Regional/National",
  "inquirer.com", 3, "Regional/National",
  "baltimoresun.com", 3, "Regional/National",
  "dailymail.co.uk", 3, "Regional/National",
  "thesun.co.uk", 3, "Regional/National",
  "mirror.co.uk", 3, "Regional/National",
  "express.co.uk", 3, "Regional/National",
  "standard.co.uk", 3, "Regional/National",
  "smh.com.au", 3, "Regional/National",
  "theage.com.au", 3, "Regional/National",
  "news.com.au", 3, "Regional/National",
  "stuff.co.nz", 3, "Regional/National",
  "nzherald.co.nz", 3, "Regional/National",
  "thestar.com", 3, "Regional/National",
  "globeandmail.com", 3, "Regional/National",
  "cbc.ca", 3, "Regional/National",
  "nationalpost.com", 3, "Regional/National",
  "timeslive.co.za", 3, "Regional/National",
  "news24.com", 3, "Regional/National",
  "iol.co.za", 3, "Regional/National",
  "nation.co.ke", 3, "Regional/National",
  "standardmedia.co.ke", 3, "Regional/National",
  "dailynation.com", 3, "Regional/National",
  "punch.ng", 3, "Regional/National",
  "punchng.com", 3, "Regional/National",
  "vanguardngr.com", 3, "Regional/National",
  "guardian.ng", 3, "Regional/National",
  "thenationonlineng.net", 3, "Regional/National",
  "egyptindependent.com", 3, "Regional/National",
  "egypttoday.com", 3, "Regional/National",
  "ahram.org.eg", 3, "Regional/National",
  "jordantimes.com", 3, "Regional/National",
  "gulfnews.com", 3, "Regional/National",
  "khaleejtimes.com", 3, "Regional/National",
  "arabnews.com", 3, "Regional/National",
  "thenationalnews.com", 3, "Regional/National",
  "dawn.com", 3, "Regional/National",
  "geo.tv", 3, "Regional/National",
  "ndtv.com", 3, "Regional/National",
  "hindustantimes.com", 3, "Regional/National",
  "indianexpress.com", 3, "Regional/National",
  "deccanherald.com", 3, "Regional/National",
  "bangkokpost.com", 3, "Regional/National",
  "straitstimes.com", 3, "Regional/National",
  "channelnewsasia.com", 3, "Regional/National",
  "japantimes.co.jp", 3, "Regional/National",
  "asahi.com", 3, "Regional/National",
  "koreaherald.com", 3, "Regional/National",
  "koreatimes.co.kr", 3, "Regional/National",

  # --- Tier 5: Digital-Native ---
  "huffpost.com", 5, "Digital-Native",
  "huffingtonpost.com", 5, "Digital-Native",
  "buzzfeed.com", 5, "Digital-Native",
  "buzzfeednews.com", 5, "Digital-Native",
  "vox.com", 5, "Digital-Native",
  "vice.com", 5, "Digital-Native",
  "axios.com", 5, "Digital-Native",
  "theintercept.com", 5, "Digital-Native",
  "politico.com", 5, "Digital-Native",
  "thedailybeast.com", 5, "Digital-Native",
  "slate.com", 5, "Digital-Native",
  "salon.com", 5, "Digital-Native",
  "breitbart.com", 5, "Digital-Native",
  "dailycaller.com", 5, "Digital-Native",
  "theblaze.com", 5, "Digital-Native",
  "infowars.com", 5, "Digital-Native",
  "rawstory.com", 5, "Digital-Native",
  "commondreams.org", 5, "Digital-Native",
  "truthout.org", 5, "Digital-Native",
  "oann.com", 5, "Digital-Native",
  "zerohedge.com", 5, "Digital-Native",
  "businessinsider.com", 5, "Digital-Native",
  "insider.com", 5, "Digital-Native",
  "msn.com", 5, "Digital-Native",
  "news.google.com", 5, "Digital-Native"
)

# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

#' Clean and normalize domain names
clean_domain <- function(domain) {
  if (is.na(domain) || is.null(domain) || domain == "") {
    return(NA_character_)
  }
  domain %>%
    tolower() %>%
    str_remove("^www\\.") %>%
    str_remove("^m\\.") %>%
    str_remove("^amp\\.") %>%
    str_remove("^mobile\\.") %>%
    str_trim()
}

#' Classify a domain based on known sources
classify_domain <- function(domain, known_sources = KNOWN_SOURCES) {
  domain_clean <- clean_domain(domain)

  # Handle NA/empty domains

  if (is.na(domain_clean) || domain_clean == "") {
    return(list(tier = 4, tier_name = "Local/Niche"))
  }

  # Check for exact match
  match <- known_sources %>%
    filter(domain_pattern == domain_clean)

  if (nrow(match) > 0) {
    return(list(tier = match$tier[1], tier_name = match$tier_name[1]))
  }

  # Check for partial match (domain contains pattern)
  for (i in seq_len(nrow(known_sources))) {
    pattern <- known_sources$domain_pattern[i]
    if (!is.na(pattern) && !is.na(domain_clean)) {
      match_result <- str_detect(domain_clean, fixed(pattern))
      if (!is.na(match_result) && match_result) {
        return(list(tier = known_sources$tier[i], tier_name = known_sources$tier_name[i]))
      }
    }
  }

  # Default: Tier 4 (Local/Niche) for unclassified
  return(list(tier = 4, tier_name = "Local/Niche"))
}

#' Calculate Herfindahl-Hirschman Index
calc_hhi <- function(shares) {
  sum(shares^2, na.rm = TRUE)
}

#' Calculate effective number of sources (inverse HHI)
calc_effective_n <- function(shares) {
  hhi <- calc_hhi(shares)
  if (hhi > 0) return(1 / hhi)
  return(NA_real_)
}

# =============================================================================
# LOAD DATA
# =============================================================================

cat("=" %>% rep(70) %>% paste(collapse = ""), "\n")
cat("PHASE 5: SOURCE-TIER ANALYSIS\n")
cat("=" %>% rep(70) %>% paste(collapse = ""), "\n\n")

# Load GDELT mentions data
cat("Loading GDELT mentions data...\n")
mentions_raw <- read_csv(MENTIONS_FILE, show_col_types = FALSE)
cat("  Rows:", format(nrow(mentions_raw), big.mark = ","), "\n")
cat("  Columns:", ncol(mentions_raw), "\n\n")

# Filter to conflict events only
cat("Filtering to conflict events (codes:", paste(CONFLICT_CODES, collapse = ", "), ")...\n")
mentions <- mentions_raw %>%
  filter(EventRootCode %in% CONFLICT_CODES)
cat("  Rows after filter:", format(nrow(mentions), big.mark = ","), "\n\n")

# Load ACLED-GDELT joined data for coverage gap analysis
cat("Loading ACLED-GDELT joined data...\n")
acled_gdelt <- read_csv(ACLED_GDELT_FILE, show_col_types = FALSE)
cat("  Rows:", format(nrow(acled_gdelt), big.mark = ","), "\n\n")

# =============================================================================
# 5.1 SOURCE CLASSIFICATION
# =============================================================================

cat("=" %>% rep(70) %>% paste(collapse = ""), "\n")
cat("5.1 SOURCE CLASSIFICATION\n")
cat("=" %>% rep(70) %>% paste(collapse = ""), "\n\n")

# Aggregate by domain to find top sources
cat("Aggregating by source domain...\n")
domain_stats <- mentions %>%
  mutate(source_domain_clean = clean_domain(source_domain)) %>%
  group_by(source_domain_clean) %>%
  summarise(
    total_articles = sum(articles_by_domain, na.rm = TRUE),
    total_events_covered = sum(events_covered_by_domain, na.rm = TRUE),
    countries_covered = n_distinct(country_code),
    months_active = n_distinct(year_month),
    avg_confidence = weighted.mean(avg_confidence, articles_by_domain, na.rm = TRUE),
    avg_tone = weighted.mean(avg_tone, articles_by_domain, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(total_articles))

cat("  Unique domains:", format(nrow(domain_stats), big.mark = ","), "\n")
cat("  Top 10 domains by article count:\n")
print(head(domain_stats, 10))
cat("\n")

# Classify top domains
cat("Classifying top", TOP_N_DOMAINS, "domains...\n")
top_domains <- domain_stats %>%
  head(TOP_N_DOMAINS) %>%
  rowwise() %>%
  mutate(
    classification = list(classify_domain(source_domain_clean)),
    tier = classification$tier,
    tier_name = classification$tier_name
  ) %>%
  ungroup() %>%
  select(-classification)

# Summary of classifications
tier_summary <- top_domains %>%
  group_by(tier, tier_name) %>%
  summarise(
    n_domains = n(),
    total_articles = sum(total_articles),
    .groups = "drop"
  ) %>%
  arrange(tier)

cat("\nTier distribution (top", TOP_N_DOMAINS, "domains):\n")
print(tier_summary)
cat("\n")

# Save source classification
source_classification_file <- file.path(OUTPUT_DIR, "source_classification.csv")
write_csv(top_domains, source_classification_file)
cat("Saved source classifications to:", source_classification_file, "\n\n")

# Create lookup table for all domains (including unclassified as Tier 4)
domain_tier_lookup <- top_domains %>%
  select(source_domain_clean, tier, tier_name)

# =============================================================================
# 5.2 SOURCE-TIER COVERAGE VOLUMES
# =============================================================================

cat("=" %>% rep(70) %>% paste(collapse = ""), "\n")
cat("5.2 SOURCE-TIER COVERAGE VOLUMES\n")
cat("=" %>% rep(70) %>% paste(collapse = ""), "\n\n")

# Add tier classification to mentions
mentions_classified <- mentions %>%
  mutate(source_domain_clean = clean_domain(source_domain)) %>%
  left_join(domain_tier_lookup, by = "source_domain_clean") %>%
  mutate(
    tier = if_else(is.na(tier), 4L, tier),
    tier_name = if_else(is.na(tier_name), "Local/Niche", tier_name)
  )

# Aggregate by tier and time
coverage_by_tier <- mentions_classified %>%
  group_by(year_month, tier, tier_name) %>%
  summarise(
    articles = sum(articles_by_domain, na.rm = TRUE),
    events_covered = sum(events_covered_by_domain, na.rm = TRUE),
    unique_domains = n_distinct(source_domain_clean),
    .groups = "drop"
  ) %>%
  arrange(year_month, tier)

# Calculate tier shares over time
coverage_by_tier <- coverage_by_tier %>%
  group_by(year_month) %>%
  mutate(
    total_articles = sum(articles),
    tier_share = articles / total_articles
  ) %>%
  ungroup()

cat("Coverage by tier (all time):\n")
tier_totals <- coverage_by_tier %>%
  group_by(tier, tier_name) %>%
  summarise(
    total_articles = sum(articles),
    total_events = sum(events_covered),
    .groups = "drop"
  ) %>%
  mutate(
    share = total_articles / sum(total_articles)
  ) %>%
  arrange(tier)

print(tier_totals)
cat("\n")

# Save
coverage_by_tier_file <- file.path(OUTPUT_DIR, "coverage_by_tier.csv")
write_csv(coverage_by_tier, coverage_by_tier_file)
cat("Saved coverage by tier to:", coverage_by_tier_file, "\n\n")

# --- Chart: Tier coverage over time ---
cat("Creating tier coverage chart...\n")

# Convert year_month to date
coverage_by_tier <- coverage_by_tier %>%
  mutate(date = as.Date(paste0(year_month, "01"), format = "%Y%m%d"))

p_tier_time <- ggplot(coverage_by_tier, aes(x = date, y = articles, fill = tier_name)) +
  geom_area(alpha = 0.8) +
  scale_y_continuous(labels = label_comma()) +
  scale_fill_brewer(palette = "Set2", name = "Source Tier") +
  labs(
    title = "Conflict Coverage by Source Tier Over Time",
    subtitle = "GDELT mentions of conflict events (CAMEO codes 14, 18, 19, 20)",
    x = "Year",
    y = "Monthly Articles"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave(
  file.path(CHART_DIR, "tier_coverage_over_time.png"),
  p_tier_time,
  width = 12,
  height = 7,
  dpi = 150
)

# --- Chart: Tier share over time ---
p_tier_share <- ggplot(coverage_by_tier, aes(x = date, y = tier_share, fill = tier_name)) +
  geom_area(alpha = 0.8) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_brewer(palette = "Set2", name = "Source Tier") +
  labs(
    title = "Source Tier Share of Conflict Coverage",
    subtitle = "Proportion of monthly articles by source tier",
    x = "Year",
    y = "Share of Articles"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave(
  file.path(CHART_DIR, "tier_share_over_time.png"),
  p_tier_share,
  width = 12,
  height = 7,
  dpi = 150
)

cat("Saved tier coverage charts\n\n")

# =============================================================================
# 5.3 COVERAGE GAP BY SOURCE TIER
# =============================================================================

cat("=" %>% rep(70) %>% paste(collapse = ""), "\n")
cat("5.3 COVERAGE GAP BY SOURCE TIER\n")
cat("=" %>% rep(70) %>% paste(collapse = ""), "\n\n")

# Aggregate mentions by country, month, and tier
coverage_by_country_tier <- mentions_classified %>%
  group_by(country_code, year_month, tier, tier_name) %>%
  summarise(
    articles = sum(articles_by_domain, na.rm = TRUE),
    events_covered = sum(events_covered_by_domain, na.rm = TRUE),
    .groups = "drop"
  )

# Pivot to wide format (one column per tier)
coverage_wide <- coverage_by_country_tier %>%
  select(country_code, year_month, tier, articles) %>%
  pivot_wider(
    names_from = tier,
    values_from = articles,
    names_prefix = "tier_",
    values_fill = 0
  )

# Join with ACLED fatalities
# ACLED uses year/month columns, create year_month for joining
acled_for_join <- acled_gdelt %>%
  mutate(year_month = paste0(year, sprintf("%02d", month))) %>%
  select(iso3c, year_month, deaths, event_count) %>%
  rename(country_code_acled = iso3c, fatalities = deaths, events = event_count)

# GDELT uses FIPS codes, ACLED uses ISO3C - create mapping inline
# Common FIPS to ISO3C mappings used by GDELT
fips_to_iso3c <- tribble(
  ~fips, ~iso3c,
  "AF", "AFG", "AL", "ALB", "AG", "DZA", "AO", "AGO", "AR", "ARG", "AM", "ARM",
  "AS", "AUS", "AU", "AUT", "AJ", "AZE", "BA", "BHR", "BG", "BGD", "BB", "BRB",
  "BO", "BLR", "BE", "BEL", "BH", "BLZ", "BN", "BEN", "BT", "BTN", "BL", "BOL",
  "BK", "BIH", "BC", "BWA", "BR", "BRA", "BX", "BRN", "BU", "BGR", "UV", "BFA",
  "BY", "BDI", "CB", "KHM", "CM", "CMR", "CA", "CAN", "CV", "CPV", "CT", "CAF",
  "CD", "TCD", "CI", "CHL", "CH", "CHN", "CO", "COL", "CN", "COM", "CF", "COG",
  "CG", "COD", "CS", "CRI", "IV", "CIV", "HR", "HRV", "CU", "CUB", "CY", "CYP",
  "EZ", "CZE", "DA", "DNK", "DJ", "DJI", "DO", "DMA", "DR", "DOM", "EC", "ECU",
  "EG", "EGY", "ES", "SLV", "EK", "GNQ", "ER", "ERI", "EN", "EST", "ET", "ETH",
  "FJ", "FJI", "FI", "FIN", "FR", "FRA", "GB", "GAB", "GA", "GMB", "GG", "GEO",
  "GM", "DEU", "GH", "GHA", "GR", "GRC", "GT", "GTM", "GV", "GIN", "PU", "GNB",
  "GY", "GUY", "HA", "HTI", "HO", "HND", "HU", "HUN", "IC", "ISL", "IN", "IND",
  "ID", "IDN", "IR", "IRN", "IZ", "IRQ", "EI", "IRL", "IS", "ISR", "IT", "ITA",
  "JM", "JAM", "JA", "JPN", "JO", "JOR", "KZ", "KAZ", "KE", "KEN", "KN", "PRK",
  "KS", "KOR", "KU", "KWT", "KG", "KGZ", "LA", "LAO", "LG", "LVA", "LE", "LBN",
  "LT", "LSO", "LI", "LBR", "LY", "LBY", "LS", "LIE", "LH", "LTU", "LU", "LUX",
  "MK", "MKD", "MA", "MDG", "MI", "MWI", "MY", "MYS", "MV", "MDV", "ML", "MLI",
  "MT", "MLT", "MR", "MRT", "MP", "MUS", "MX", "MEX", "MD", "MDA", "MN", "MCO",
  "MG", "MNG", "MJ", "MNE", "MO", "MAR", "MZ", "MOZ", "BM", "MMR", "WA", "NAM",
  "NP", "NPL", "NL", "NLD", "NZ", "NZL", "NU", "NIC", "NG", "NER", "NI", "NGA",
  "NO", "NOR", "MU", "OMN", "PK", "PAK", "PM", "PAN", "PP", "PNG", "PA", "PRY",
  "PE", "PER", "RP", "PHL", "PL", "POL", "PO", "PRT", "QA", "QAT", "RO", "ROU",
  "RS", "RUS", "RW", "RWA", "SC", "KNA", "ST", "LCA", "VC", "VCT", "WS", "WSM",
  "SM", "SMR", "TP", "STP", "SA", "SAU", "SG", "SEN", "RI", "SRB", "SE", "SYC",
  "SL", "SLE", "SN", "SGP", "LO", "SVK", "SI", "SVN", "BP", "SLB", "SO", "SOM",
  "SF", "ZAF", "OD", "SSD", "SP", "ESP", "CE", "LKA", "SU", "SDN", "NS", "SUR",
  "WZ", "SWZ", "SW", "SWE", "SZ", "CHE", "SY", "SYR", "TW", "TWN", "TI", "TJK",
  "TZ", "TZA", "TH", "THA", "TT", "TLS", "TO", "TGO", "TN", "TON", "TD", "TTO",
  "TS", "TUN", "TU", "TUR", "TX", "TKM", "TV", "TUV", "UG", "UGA", "UP", "UKR",
  "AE", "ARE", "UK", "GBR", "US", "USA", "UY", "URY", "UZ", "UZB", "NH", "VUT",
  "VE", "VEN", "VM", "VNM", "YM", "YEM", "ZA", "ZMB", "ZI", "ZWE", "XK", "XKX"
)

coverage_gap_by_tier <- coverage_wide %>%
  left_join(fips_to_iso3c, by = c("country_code" = "fips")) %>%
  left_join(acled_for_join, by = c("iso3c" = "country_code_acled", "year_month")) %>%
  filter(!is.na(fatalities) & fatalities > 0)

cat("Joined coverage-fatalities data points:", nrow(coverage_gap_by_tier), "\n\n")

# Calculate coverage ratios by tier
coverage_gap_by_tier <- coverage_gap_by_tier %>%
  mutate(
    tier_1_per_fatality = tier_1 / fatalities,
    tier_2_per_fatality = tier_2 / fatalities,
    tier_3_per_fatality = tier_3 / fatalities,
    tier_4_per_fatality = tier_4 / fatalities,
    tier_5_per_fatality = if_else("tier_5" %in% names(.), tier_5 / fatalities, NA_real_),
    total_coverage = tier_1 + tier_2 + tier_3 + tier_4 + if_else("tier_5" %in% names(.), tier_5, 0),
    total_per_fatality = total_coverage / fatalities
  )

# Fix tier_5 if it doesn't exist
if (!"tier_5" %in% names(coverage_gap_by_tier)) {
  coverage_gap_by_tier$tier_5 <- 0
  coverage_gap_by_tier$tier_5_per_fatality <- 0
}

# Summary statistics
cat("Coverage per fatality by tier:\n")
tier_coverage_summary <- coverage_gap_by_tier %>%
  summarise(
    across(starts_with("tier_") & ends_with("_per_fatality"),
           list(median = ~median(., na.rm = TRUE),
                mean = ~mean(., na.rm = TRUE)),
           .names = "{.col}_{.fn}")
  )

# Reshape for display
tier_names <- c("Wire Service", "Major International", "Regional/National", "Local/Niche", "Digital-Native")
tier_stats <- tibble(
  tier = 1:5,
  tier_name = tier_names,
  median_per_fatality = c(
    median(coverage_gap_by_tier$tier_1_per_fatality, na.rm = TRUE),
    median(coverage_gap_by_tier$tier_2_per_fatality, na.rm = TRUE),
    median(coverage_gap_by_tier$tier_3_per_fatality, na.rm = TRUE),
    median(coverage_gap_by_tier$tier_4_per_fatality, na.rm = TRUE),
    median(coverage_gap_by_tier$tier_5_per_fatality, na.rm = TRUE)
  ),
  mean_per_fatality = c(
    mean(coverage_gap_by_tier$tier_1_per_fatality, na.rm = TRUE),
    mean(coverage_gap_by_tier$tier_2_per_fatality, na.rm = TRUE),
    mean(coverage_gap_by_tier$tier_3_per_fatality, na.rm = TRUE),
    mean(coverage_gap_by_tier$tier_4_per_fatality, na.rm = TRUE),
    mean(coverage_gap_by_tier$tier_5_per_fatality, na.rm = TRUE)
  )
)

print(tier_stats)
cat("\n")

# Save coverage gap by tier
coverage_gap_file <- file.path(OUTPUT_DIR, "coverage_gap_by_tier.csv")
write_csv(coverage_gap_by_tier, coverage_gap_file)
cat("Saved coverage gap by tier to:", coverage_gap_file, "\n\n")

# --- Chart: Coverage per fatality by tier ---
coverage_long <- coverage_gap_by_tier %>%
  select(country_code, year_month, fatalities,
         tier_1_per_fatality, tier_2_per_fatality,
         tier_3_per_fatality, tier_4_per_fatality, tier_5_per_fatality) %>%
  pivot_longer(
    cols = ends_with("_per_fatality"),
    names_to = "tier",
    values_to = "coverage_per_fatality"
  ) %>%
  mutate(
    tier_num = as.integer(str_extract(tier, "\\d")),
    tier_name = case_when(
      tier_num == 1 ~ "Wire Service",
      tier_num == 2 ~ "Major International",
      tier_num == 3 ~ "Regional/National",
      tier_num == 4 ~ "Local/Niche",
      tier_num == 5 ~ "Digital-Native"
    )
  )

p_gap_tier <- ggplot(coverage_long %>% filter(coverage_per_fatality < quantile(coverage_per_fatality, 0.99, na.rm = TRUE)),
                     aes(x = reorder(tier_name, tier_num), y = coverage_per_fatality, fill = tier_name)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  scale_y_log10(labels = label_comma()) +
  scale_fill_brewer(palette = "Set2", guide = "none") +
  labs(
    title = "Coverage per Fatality by Source Tier",
    subtitle = "Distribution of articles per conflict fatality by media type",
    x = "Source Tier",
    y = "Articles per Fatality (log scale)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave(
  file.path(CHART_DIR, "coverage_gap_by_tier_boxplot.png"),
  p_gap_tier,
  width = 10,
  height = 7,
  dpi = 150
)

cat("Saved coverage gap chart\n\n")

# =============================================================================
# 5.4 SOURCE DIVERSITY ANALYSIS
# =============================================================================

cat("=" %>% rep(70) %>% paste(collapse = ""), "\n")
cat("5.4 SOURCE DIVERSITY ANALYSIS\n")
cat("=" %>% rep(70) %>% paste(collapse = ""), "\n\n")

# Calculate diversity metrics by country and month
diversity_metrics <- mentions_classified %>%
  group_by(country_code, year_month) %>%
  summarise(
    total_articles = sum(articles_by_domain, na.rm = TRUE),
    unique_sources = n_distinct(source_domain_clean),
    unique_tiers = n_distinct(tier),
    .groups = "drop"
  )

# Calculate tier concentration (HHI)
tier_concentration <- mentions_classified %>%
  group_by(country_code, year_month, tier) %>%
  summarise(
    tier_articles = sum(articles_by_domain, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(country_code, year_month) %>%
  mutate(
    total = sum(tier_articles),
    share = tier_articles / total
  ) %>%
  summarise(
    tier_hhi = calc_hhi(share),
    tier_effective_n = calc_effective_n(share),
    .groups = "drop"
  )

# Calculate source concentration within each observation
source_concentration <- mentions_classified %>%
  group_by(country_code, year_month, source_domain_clean) %>%
  summarise(
    source_articles = sum(articles_by_domain, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(country_code, year_month) %>%
  mutate(
    total = sum(source_articles),
    share = source_articles / total
  ) %>%
  summarise(
    # Top source share
    top_source_share = max(share),
    top_3_share = sum(sort(share, decreasing = TRUE)[1:min(3, n())]),
    # HHI
    source_hhi = calc_hhi(share),
    source_effective_n = calc_effective_n(share),
    .groups = "drop"
  )

# Combine metrics
diversity_metrics <- diversity_metrics %>%
  left_join(tier_concentration, by = c("country_code", "year_month")) %>%
  left_join(source_concentration, by = c("country_code", "year_month"))

# Join with fatalities to analyze diversity vs conflict severity
diversity_with_fatalities <- diversity_metrics %>%
  left_join(fips_to_iso3c, by = c("country_code" = "fips")) %>%
  left_join(acled_for_join, by = c("iso3c" = "country_code_acled", "year_month")) %>%
  filter(!is.na(fatalities))

cat("Diversity metrics summary:\n")
diversity_summary <- diversity_metrics %>%
  summarise(
    median_unique_sources = median(unique_sources, na.rm = TRUE),
    median_unique_tiers = median(unique_tiers, na.rm = TRUE),
    median_tier_hhi = median(tier_hhi, na.rm = TRUE),
    median_source_hhi = median(source_hhi, na.rm = TRUE),
    median_top_source_share = median(top_source_share, na.rm = TRUE),
    median_effective_sources = median(source_effective_n, na.rm = TRUE)
  )
print(diversity_summary)
cat("\n")

# Save diversity metrics
diversity_file <- file.path(OUTPUT_DIR, "source_diversity_metrics.csv")
write_csv(diversity_metrics, diversity_file)
cat("Saved diversity metrics to:", diversity_file, "\n\n")

# --- Chart: Diversity vs conflict severity ---
p_diversity_severity <- ggplot(diversity_with_fatalities %>% filter(fatalities > 0),
                               aes(x = fatalities, y = source_effective_n)) +
  geom_point(alpha = 0.3, size = 0.5) +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  scale_x_log10(labels = label_comma()) +
  scale_y_log10() +
  labs(
    title = "Source Diversity vs Conflict Severity",
    subtitle = "Higher fatality events attract more diverse source coverage",
    x = "Monthly Fatalities (log scale)",
    y = "Effective Number of Sources (log scale)"
  ) +
  theme_minimal()

ggsave(
  file.path(CHART_DIR, "diversity_vs_severity.png"),
  p_diversity_severity,
  width = 10,
  height = 7,
  dpi = 150
)

# --- Chart: Top source concentration over time ---
concentration_time <- diversity_metrics %>%
  mutate(date = as.Date(paste0(year_month, "01"), format = "%Y%m%d")) %>%
  group_by(date) %>%
  summarise(
    median_top_source_share = median(top_source_share, na.rm = TRUE),
    median_top_3_share = median(top_3_share, na.rm = TRUE),
    median_effective_n = median(source_effective_n, na.rm = TRUE),
    .groups = "drop"
  )

p_concentration_time <- ggplot(concentration_time, aes(x = date)) +
  geom_line(aes(y = median_top_source_share, color = "Top Source Share"), linewidth = 1) +
  geom_line(aes(y = median_top_3_share, color = "Top 3 Sources Share"), linewidth = 1) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  scale_color_manual(values = c("Top Source Share" = "red", "Top 3 Sources Share" = "darkred"),
                     name = "Metric") +
  labs(
    title = "Source Concentration Over Time",
    subtitle = "Median share of coverage from top sources",
    x = "Year",
    y = "Share of Coverage"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave(
  file.path(CHART_DIR, "source_concentration_over_time.png"),
  p_concentration_time,
  width = 12,
  height = 7,
  dpi = 150
)

cat("Saved diversity charts\n\n")

# =============================================================================
# 5.5 TEMPORAL PATTERNS BY SOURCE TIER
# =============================================================================

cat("=" %>% rep(70) %>% paste(collapse = ""), "\n")
cat("5.5 TEMPORAL PATTERNS BY SOURCE TIER\n")
cat("=" %>% rep(70) %>% paste(collapse = ""), "\n\n")

# Analyze which tiers respond first to conflicts
# Compare tier shares during high-fatality vs low-fatality months

# Define high/low fatality thresholds
fatality_thresholds <- coverage_gap_by_tier %>%
  summarise(
    q25 = quantile(fatalities, 0.25, na.rm = TRUE),
    q75 = quantile(fatalities, 0.75, na.rm = TRUE)
  )

coverage_gap_by_tier <- coverage_gap_by_tier %>%
  mutate(
    severity_category = case_when(
      fatalities <= fatality_thresholds$q25 ~ "Low",
      fatalities >= fatality_thresholds$q75 ~ "High",
      TRUE ~ "Medium"
    )
  )

# Calculate tier shares by severity
tier_by_severity <- coverage_gap_by_tier %>%
  group_by(severity_category) %>%
  summarise(
    tier_1_share = sum(tier_1) / sum(total_coverage),
    tier_2_share = sum(tier_2) / sum(total_coverage),
    tier_3_share = sum(tier_3) / sum(total_coverage),
    tier_4_share = sum(tier_4) / sum(total_coverage),
    tier_5_share = sum(tier_5) / sum(total_coverage),
    n_observations = n(),
    .groups = "drop"
  )

cat("Tier shares by conflict severity:\n")
tier_by_severity_long <- tier_by_severity %>%
  pivot_longer(
    cols = ends_with("_share"),
    names_to = "tier",
    values_to = "share"
  ) %>%
  mutate(
    tier_num = as.integer(str_extract(tier, "\\d")),
    tier_name = case_when(
      tier_num == 1 ~ "Wire Service",
      tier_num == 2 ~ "Major International",
      tier_num == 3 ~ "Regional/National",
      tier_num == 4 ~ "Local/Niche",
      tier_num == 5 ~ "Digital-Native"
    )
  )

print(tier_by_severity_long %>% select(severity_category, tier_name, share) %>%
        pivot_wider(names_from = severity_category, values_from = share))
cat("\n")

# --- Chart: Tier composition by severity ---
tier_by_severity_long$severity_category <- factor(
  tier_by_severity_long$severity_category,
  levels = c("Low", "Medium", "High")
)

p_tier_severity <- ggplot(tier_by_severity_long,
                          aes(x = severity_category, y = share, fill = reorder(tier_name, tier_num))) +
  geom_col(position = "stack", alpha = 0.8) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_brewer(palette = "Set2", name = "Source Tier") +
  labs(
    title = "Source Tier Composition by Conflict Severity",
    subtitle = "How media mix changes with conflict intensity",
    x = "Conflict Severity (by fatalities)",
    y = "Share of Coverage"
  ) +
  theme_minimal() +
  theme(legend.position = "right")

ggsave(
  file.path(CHART_DIR, "tier_composition_by_severity.png"),
  p_tier_severity,
  width = 10,
  height = 7,
  dpi = 150
)

# Calculate response patterns - which tiers grow most during escalation
cat("Tier growth during high-severity conflicts:\n")
baseline_shares <- tier_by_severity_long %>%
  filter(severity_category == "Low") %>%
  select(tier_name, baseline = share)

tier_growth <- tier_by_severity_long %>%
  filter(severity_category == "High") %>%
  left_join(baseline_shares, by = "tier_name") %>%
  mutate(
    growth_ratio = share / baseline,
    pp_change = share - baseline
  ) %>%
  arrange(desc(growth_ratio))

print(tier_growth %>% select(tier_name, baseline, share, growth_ratio, pp_change))
cat("\n")

# Save temporal patterns
temporal_patterns_file <- file.path(OUTPUT_DIR, "tier_temporal_patterns.csv")
write_csv(tier_by_severity_long, temporal_patterns_file)
cat("Saved temporal patterns to:", temporal_patterns_file, "\n\n")

cat("Saved temporal pattern chart\n\n")

# =============================================================================
# SUMMARY
# =============================================================================

cat("=" %>% rep(70) %>% paste(collapse = ""), "\n")
cat("PHASE 5 COMPLETE - SUMMARY\n")
cat("=" %>% rep(70) %>% paste(collapse = ""), "\n\n")

cat("KEY FINDINGS:\n")
cat("-" %>% rep(40) %>% paste(collapse = ""), "\n\n")

cat("1. SOURCE CLASSIFICATION\n")
cat("   - Classified top", TOP_N_DOMAINS, "domains into 5 tiers\n")
cat("   - Wire services identified:", sum(top_domains$tier == 1), "domains\n")
cat("   - Major international:", sum(top_domains$tier == 2), "domains\n")
cat("   - Regional/National:", sum(top_domains$tier == 3), "domains\n")
cat("   - Local/Niche:", sum(top_domains$tier == 4), "domains\n")
cat("   - Digital-Native:", sum(top_domains$tier == 5), "domains\n\n")

cat("2. COVERAGE VOLUME BY TIER\n")
cat("   - Total conflict articles analyzed:", format(sum(tier_totals$total_articles), big.mark = ","), "\n")
top_tier <- tier_totals %>% slice_max(share, n = 1)
cat("   - Dominant tier:", top_tier$tier_name, "(", percent(top_tier$share), "of coverage)\n\n")

cat("3. COVERAGE GAP BY TIER\n")
cat("   - Median coverage per fatality by tier:\n")
for (i in 1:nrow(tier_stats)) {
  cat("     ", tier_stats$tier_name[i], ":", round(tier_stats$median_per_fatality[i], 2), "articles/fatality\n")
}
cat("\n")

cat("4. SOURCE DIVERSITY\n")
cat("   - Median unique sources per country-month:", round(diversity_summary$median_unique_sources, 0), "\n")
cat("   - Median effective number of sources:", round(diversity_summary$median_effective_sources, 1), "\n")
cat("   - Median top source concentration:", percent(diversity_summary$median_top_source_share), "\n\n")

cat("5. TEMPORAL PATTERNS\n")
high_severity <- tier_growth %>% slice_max(growth_ratio, n = 1)
cat("   - Tier with largest increase during high-severity conflicts:", high_severity$tier_name, "\n")
cat("   - Growth ratio:", round(high_severity$growth_ratio, 2), "x baseline\n\n")

cat("OUTPUT FILES:\n")
cat("-" %>% rep(40) %>% paste(collapse = ""), "\n")
cat("  Data:\n")
cat("    -", source_classification_file, "\n")
cat("    -", coverage_by_tier_file, "\n")
cat("    -", coverage_gap_file, "\n")
cat("    -", diversity_file, "\n")
cat("    -", temporal_patterns_file, "\n")
cat("  Charts:\n")
cat("    - tier_coverage_over_time.png\n")
cat("    - tier_share_over_time.png\n")
cat("    - coverage_gap_by_tier_boxplot.png\n")
cat("    - diversity_vs_severity.png\n")
cat("    - source_concentration_over_time.png\n")
cat("    - tier_composition_by_severity.png\n\n")

cat("Phase 5 analysis complete!\n")
