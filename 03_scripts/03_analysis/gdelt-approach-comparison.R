# GDELT Approach Comparison Analysis
# Compares CAMEO-filtered (Events) vs GKG-filtered approaches for conflict coverage

library(tidyverse)
library(lubridate)

# =============================================================================
# DATA PATHS
# =============================================================================
# Conflict-filtered data
events_path <- "C:/Users/EmmaShum/OneDrive - Institute for Economics and Peace/Emma Misc/GDELTGPI/GDELTEventsLevel1Sample.csv"
gkg_path <- "C:/Users/EmmaShum/OneDrive - Institute for Economics and Peace/Emma Misc/GDELTGPI/GDELTGKGSample.csv"

# Total article counts (all topics, for normalization)
events_total_path <- "C:/Users/EmmaShum/OneDrive - Institute for Economics and Peace/Emma Misc/GDELTGPI/GDELTEventsTotArtSample.csv"
gkg_total_path <- "C:/Users/EmmaShum/OneDrive - Institute for Economics and Peace/Emma Misc/GDELTGPI/GDELTGKGTotArtSample.csv"

# =============================================================================
# APPROACH A: CAMEO-FILTERED (Events Database)
# =============================================================================
# CAMEO Root Codes for conflict:
#   18 = Assault
#   19 = Fight
#   20 = Use unconventional mass violence
# Note: Code 14 (Protest) excluded

cat("=== APPROACH A: CAMEO-filtered Events ===\n\n")

events_raw <- read_csv(events_path, show_col_types = FALSE)

cat("Events data columns:\n")
print(names(events_raw))
cat("\nUnique EventRootCodes in data:\n")
print(sort(unique(events_raw$EventRootCode)))

# Define conflict-relevant CAMEO codes (Protest code 14 excluded)
conflict_codes <- c(18, 19, 20)

cat("\nUsing CAMEO codes:", paste(conflict_codes, collapse = ", "), "\n")

# Filter to conflict codes and aggregate by country/month
approach_a <- events_raw %>%
  filter(EventRootCode %in% conflict_codes) %>%
  group_by(country_code, year_month) %>%
  summarise(
    articles_conflict_events = sum(total_articles, na.rm = TRUE),
    events_count = sum(distinct_event_count, na.rm = TRUE),
    sources_count = sum(unique_source_count, na.rm = TRUE),
    avg_goldstein = weighted.mean(avg_goldstein, distinct_event_count, na.rm = TRUE),
    avg_tone = weighted.mean(avg_tone, distinct_event_count, na.rm = TRUE),
    .groups = "drop"
  )

# Load total article counts for Approach A
events_total <- read_csv(events_total_path, show_col_types = FALSE)

# Join total articles and calculate coverage_share
approach_a <- approach_a %>%
  left_join(events_total, by = c("country_code", "year_month")) %>%
  mutate(coverage_share = articles_conflict_events / articles_total)

cat("\nApproach A summary:\n")
cat("  Rows:", nrow(approach_a), "\n")
cat("  Countries:", n_distinct(approach_a$country_code), "\n")
cat("  Date range:", min(approach_a$year_month), "-", max(approach_a$year_month), "\n")
cat("  Mean coverage_share:", round(mean(approach_a$coverage_share, na.rm = TRUE), 4), "\n")

# =============================================================================
# APPROACH B: GKG-FILTERED (Global Knowledge Graph)
# =============================================================================
# Themes: ARMED_CONFLICT, KILL, MILITARY, TERROR

cat("\n\n=== APPROACH B: GKG-filtered ===\n\n")

gkg_raw <- read_csv(gkg_path, show_col_types = FALSE)

cat("GKG data columns:\n")
print(names(gkg_raw))

# GKG data already aggregated by country/month with conflict themes
approach_b <- gkg_raw %>%
  select(country_code, year_month, articles_conflict_gkg,
         n_armed_conflict, n_kill, n_military, n_terror)

# Load total article counts for Approach B
gkg_total <- read_csv(gkg_total_path, show_col_types = FALSE)

# Join total articles and calculate coverage_share
approach_b <- approach_b %>%
  left_join(gkg_total, by = c("country_code", "year_month")) %>%
  mutate(coverage_share = articles_conflict_gkg / articles_total)

cat("\nApproach B summary:\n")
cat("  Rows:", nrow(approach_b), "\n")
cat("  Countries:", n_distinct(approach_b$country_code), "\n")
cat("  Date range:", min(approach_b$year_month), "-", max(approach_b$year_month), "\n")
cat("  Mean coverage_share:", round(mean(approach_b$coverage_share, na.rm = TRUE), 4), "\n")

# =============================================================================
# CORRELATION ANALYSIS
# =============================================================================

cat("\n\n=== CORRELATION ANALYSIS ===\n\n")

# Join both approaches on country_code + year_month
comparison <- approach_a %>%
  inner_join(approach_b, by = c("country_code", "year_month"))

cat("Matched observations:", nrow(comparison), "\n")
cat("Matched countries:", n_distinct(comparison$country_code), "\n")

if (nrow(comparison) > 2) {
  # Calculate correlation
  correlation <- cor(comparison$articles_conflict_events,
                     comparison$articles_conflict_gkg,
                     use = "complete.obs")

  cat("\n*** CORRELATION RESULT ***\n")
  cat("Pearson correlation:", round(correlation, 4), "\n")

  if (correlation > 0.80) {
    cat("STATUS: Correlation > 0.80 - Approaches are highly consistent\n")
    cat("RECOMMENDATION: Use whichever approach is cleaner/more reliable\n")
  } else if (correlation > 0.60) {
    cat("STATUS: Moderate correlation (0.60-0.80) - Some divergence\n")
    cat("RECOMMENDATION: Investigate differences, consider combining\n")
  } else {
    cat("STATUS: Low correlation (<0.60) - Approaches capture different signals\n")
    cat("RECOMMENDATION: Examine methodology differences carefully\n")
  }

  # Additional correlation metrics
  spearman_cor <- cor(comparison$articles_conflict_events,
                      comparison$articles_conflict_gkg,
                      method = "spearman",
                      use = "complete.obs")
  cat("\nSpearman correlation:", round(spearman_cor, 4), "\n")

  # Summary statistics comparison
  cat("\n--- Summary Statistics ---\n")
  cat("Approach A (Events) - mean:", round(mean(comparison$articles_conflict_events), 2),
      "sd:", round(sd(comparison$articles_conflict_events), 2), "\n")
  cat("Approach B (GKG)    - mean:", round(mean(comparison$articles_conflict_gkg), 2),
      "sd:", round(sd(comparison$articles_conflict_gkg), 2), "\n")

  # Also compare coverage_share between approaches
  if ("coverage_share.x" %in% names(comparison) && "coverage_share.y" %in% names(comparison)) {
    coverage_cor <- cor(comparison$coverage_share.x, comparison$coverage_share.y,
                        use = "complete.obs")
    cat("\n--- Coverage Share Correlation (original denominators) ---\n")
    cat("Pearson correlation (coverage_share):", round(coverage_cor, 4), "\n")
  }

  # --- Diagnostic: Same denominator test ---
  # Use GKG's articles_total as denominator for BOTH approaches
  # This isolates whether divergence is due to different denominators
  cat("\n--- Diagnostic: Same Denominator Test ---\n")
  cat("Using GKG articles_total as denominator for both approaches\n")

  comparison <- comparison %>%
    mutate(
      # Recalculate coverage_share using GKG denominator for both
      coverage_share_a_gkg_denom = articles_conflict_events / articles_total.y,
      coverage_share_b_gkg_denom = articles_conflict_gkg / articles_total.y
    )

  coverage_cor_same_denom <- cor(comparison$coverage_share_a_gkg_denom,
                                  comparison$coverage_share_b_gkg_denom,
                                  use = "complete.obs")
  cat("Pearson correlation (same GKG denominator):", round(coverage_cor_same_denom, 4), "\n")

  if (coverage_cor_same_denom > 0.80 && coverage_cor < 0.80) {
    cat("FINDING: Divergence was due to different denominators, not numerators\n")
    cat("IMPLICATION: Either denominator is valid; pick based on conceptual fit\n")
  }

} else {
  cat("WARNING: Not enough matched observations for correlation analysis\n")
  correlation <- NA
}

# =============================================================================
# CREATE FINAL OUTPUT
# =============================================================================

cat("\n\n=== FINAL OUTPUT CREATION ===\n\n")

# Select approach based on correlation analysis
# TODO: Update this based on correlation analysis decision
use_approach <- "A"  # Change to "B" if GKG is preferred

if (use_approach == "A") {
  cat("Using Approach A (CAMEO-filtered Events) as primary measure\n")
  final_output <- approach_a %>%
    select(country_code, year_month,
           articles_conflict = articles_conflict_events,
           articles_total, coverage_share)
} else {
  cat("Using Approach B (GKG-filtered) as primary measure\n")
  final_output <- approach_b %>%
    select(country_code, year_month,
           articles_conflict = articles_conflict_gkg,
           articles_total, coverage_share)
}

# Parse year_month into separate columns and finalize
final_output <- final_output %>%
  mutate(
    year = as.integer(substr(year_month, 1, 4)),
    month = as.integer(substr(year_month, 5, 6))
  ) %>%
  # Rename country_code to iso3c (mapping file to be applied later)
  rename(iso3c = country_code) %>%
  select(iso3c, year, month, year_month, articles_conflict, articles_total, coverage_share) %>%
  arrange(iso3c, year, month)

# Output to CSV
output_path <- "02_data/processed/GPI2026/gdelt_country_month.csv"
write_csv(final_output, output_path)

cat("\nOutput saved to:", output_path, "\n")
cat("Output rows:", nrow(final_output), "\n")
cat("Output columns:", paste(names(final_output), collapse = ", "), "\n")

# =============================================================================
# DOCUMENTATION: Analysis Decision
# =============================================================================

cat("\n\n=== DOCUMENTATION ===\n")
cat("Correlation between approaches:", ifelse(is.na(correlation), "N/A", round(correlation, 4)), "\n")
cat("Selected approach:", use_approach, "\n")
cat("Rationale: [Update based on analysis results]\n")

# =============================================================================
# TODO
# =============================================================================
# Country mapping: Apply ISO3C mapping file when provided
