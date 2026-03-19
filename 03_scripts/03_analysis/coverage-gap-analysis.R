# Coverage Gap Analysis
# Identifies over-covered and under-covered conflicts using log-log regression
# Residuals from expected coverage (based on fatalities) = "coverage gap"

library(tidyverse)
library(countrycode)

# Ensure output directory exists
if (!dir.exists("04_outputs/charts")) {
  dir.create("04_outputs/charts", recursive = TRUE)
}

# --- Load joined data ---
joined <- read_csv("02_data/processed/GPI2026/acled_gdelt_joined.csv", show_col_types = FALSE)

# Focus on matched rows only
matched <- joined %>%
  filter(!is.na(deaths) & !is.na(distinct_events))

# Add region info
matched <- matched %>%
  mutate(
    continent = countrycode(iso3c, origin = "iso3c", destination = "continent", warn = FALSE),
    region = countrycode(iso3c, origin = "iso3c", destination = "region", warn = FALSE)
  )

cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("COVERAGE GAP ANALYSIS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# =============================================================================
# PART 1: DATA DIAGNOSTICS - What gets dropped?
# =============================================================================
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 1: DATA DIAGNOSTICS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("--- COUNTRY-MONTH-YEAR LEVEL ---\n\n")

total_obs_monthly <- nrow(matched)
cat("Total matched observations (country-month-year):", total_obs_monthly, "\n")

# Filter: deaths > 0 (required for log transformation)
zero_deaths_monthly <- matched %>% filter(deaths == 0)
has_deaths_monthly <- matched %>% filter(deaths > 0)

cat("Observations with deaths = 0:", nrow(zero_deaths_monthly),
    "(", round(nrow(zero_deaths_monthly)/total_obs_monthly * 100, 1), "%)\n")
cat("Observations with deaths > 0:", nrow(has_deaths_monthly),
    "(", round(nrow(has_deaths_monthly)/total_obs_monthly * 100, 1), "%)\n\n")

# Breakdown of zero-death observations by continent
cat("Zero-death observations by continent:\n")
zero_by_continent <- zero_deaths_monthly %>%
  group_by(continent) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  arrange(desc(n))
print(zero_by_continent)

# Filter: conflict_articles > 0 (required for log transformation)
zero_articles_monthly <- has_deaths_monthly %>% filter(conflict_articles == 0)
has_both_monthly <- has_deaths_monthly %>% filter(conflict_articles > 0)

cat("\nOf observations with deaths > 0:\n")
cat("  - conflict_articles = 0:", nrow(zero_articles_monthly),
    "(", round(nrow(zero_articles_monthly)/nrow(has_deaths_monthly) * 100, 1), "%)\n")
cat("  - conflict_articles > 0:", nrow(has_both_monthly),
    "(", round(nrow(has_both_monthly)/nrow(has_deaths_monthly) * 100, 1), "%)\n")

cat("\nFINAL MONTHLY SAMPLE: ", nrow(has_both_monthly), " observations (",
    round(nrow(has_both_monthly)/total_obs_monthly * 100, 1), "% of original)\n", sep = "")
cat("  Countries:", n_distinct(has_both_monthly$iso3c), "\n")
cat("  Year range:", min(has_both_monthly$year), "-", max(has_both_monthly$year), "\n")

# --- COUNTRY-YEAR LEVEL ---
cat("\n--- COUNTRY-YEAR LEVEL ---\n\n")

country_year <- matched %>%
  group_by(iso3c, country, year, continent, region) %>%
  summarise(
    deaths = sum(deaths, na.rm = TRUE),
    conflict_articles = sum(conflict_articles, na.rm = TRUE),
    event_count = sum(event_count, na.rm = TRUE),
    n_months = n(),
    .groups = "drop"
  )

total_obs_yearly <- nrow(country_year)
cat("Total country-year observations:", total_obs_yearly, "\n")

zero_deaths_yearly <- country_year %>% filter(deaths == 0)
has_deaths_yearly <- country_year %>% filter(deaths > 0)

cat("Observations with deaths = 0:", nrow(zero_deaths_yearly),
    "(", round(nrow(zero_deaths_yearly)/total_obs_yearly * 100, 1), "%)\n")
cat("Observations with deaths > 0:", nrow(has_deaths_yearly),
    "(", round(nrow(has_deaths_yearly)/total_obs_yearly * 100, 1), "%)\n\n")

# Breakdown of zero-death country-years by continent
cat("Zero-death country-years by continent:\n")
zero_yearly_by_continent <- zero_deaths_yearly %>%
  group_by(continent) %>%
  summarise(n = n(), .groups = "drop") %>%
  mutate(pct = round(n / sum(n) * 100, 1)) %>%
  arrange(desc(n))
print(zero_yearly_by_continent)

# Zero articles check
zero_articles_yearly <- has_deaths_yearly %>% filter(conflict_articles == 0)
has_both_yearly <- has_deaths_yearly %>% filter(conflict_articles > 0)

cat("\nOf country-years with deaths > 0:\n")
cat("  - conflict_articles = 0:", nrow(zero_articles_yearly),
    "(", round(nrow(zero_articles_yearly)/nrow(has_deaths_yearly) * 100, 1), "%)\n")
cat("  - conflict_articles > 0:", nrow(has_both_yearly),
    "(", round(nrow(has_both_yearly)/nrow(has_deaths_yearly) * 100, 1), "%)\n")

cat("\nFINAL YEARLY SAMPLE: ", nrow(has_both_yearly), " observations (",
    round(nrow(has_both_yearly)/total_obs_yearly * 100, 1), "% of original)\n", sep = "")
cat("  Countries:", n_distinct(has_both_yearly$iso3c), "\n")
cat("  Year range:", min(has_both_yearly$year), "-", max(has_both_yearly$year), "\n")

# =============================================================================
# PART 2: LOG-LOG REGRESSION - MONTHLY LEVEL
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 2: LOG-LOG REGRESSION - COUNTRY-MONTH-YEAR LEVEL\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Prepare data
monthly_data <- has_both_monthly %>%
  mutate(
    log_deaths = log(deaths),
    log_articles = log(conflict_articles),
    coverage_ratio = conflict_articles / deaths
  )

# Fit log-log regression
model_monthly <- lm(log_articles ~ log_deaths, data = monthly_data)

cat("Model: log(conflict_articles) ~ log(deaths)\n\n")
cat("Regression Summary:\n")
print(summary(model_monthly))

# Extract residuals
monthly_data <- monthly_data %>%
  mutate(
    fitted = fitted(model_monthly),
    residual = resid(model_monthly),
    # Standardized residual (z-score)
    coverage_gap = (residual - mean(residual)) / sd(residual)
  )

cat("\nCoverage Gap Distribution (monthly):\n")
cat("  Mean:", round(mean(monthly_data$coverage_gap), 3), "\n")
cat("  SD:", round(sd(monthly_data$coverage_gap), 3), "\n")
cat("  Min:", round(min(monthly_data$coverage_gap), 2), "\n")
cat("  Max:", round(max(monthly_data$coverage_gap), 2), "\n")

# =============================================================================
# PART 3: LOG-LOG REGRESSION - YEARLY LEVEL
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 3: LOG-LOG REGRESSION - COUNTRY-YEAR LEVEL\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Prepare data
yearly_data <- has_both_yearly %>%
  mutate(
    log_deaths = log(deaths),
    log_articles = log(conflict_articles),
    coverage_ratio = conflict_articles / deaths
  )

# Fit log-log regression
model_yearly <- lm(log_articles ~ log_deaths, data = yearly_data)

cat("Model: log(conflict_articles) ~ log(deaths)\n\n")
cat("Regression Summary:\n")
print(summary(model_yearly))

# Extract residuals
yearly_data <- yearly_data %>%
  mutate(
    fitted = fitted(model_yearly),
    residual = resid(model_yearly),
    coverage_gap = (residual - mean(residual)) / sd(residual)
  )

cat("\nCoverage Gap Distribution (yearly):\n")
cat("  Mean:", round(mean(yearly_data$coverage_gap), 3), "\n")
cat("  SD:", round(sd(yearly_data$coverage_gap), 3), "\n")
cat("  Min:", round(min(yearly_data$coverage_gap), 2), "\n")
cat("  Max:", round(max(yearly_data$coverage_gap), 2), "\n")

# Compare R-squared
cat("\n--- MODEL COMPARISON ---\n")
cat("Monthly R-squared:", round(summary(model_monthly)$r.squared, 3), "\n")
cat("Yearly R-squared:", round(summary(model_yearly)$r.squared, 3), "\n")
cat("\nYearly aggregation ",
    ifelse(summary(model_yearly)$r.squared > summary(model_monthly)$r.squared,
           "IMPROVES", "REDUCES"),
    " model fit (less noise)\n", sep = "")

# =============================================================================
# PART 4: IDENTIFY EXTREMES - YEARLY LEVEL
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 4: COVERAGE GAP EXTREMES (Country-Year Level)\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Top 10 OVER-COVERED (highest positive residuals) ---
cat("=== TOP 10 OVER-COVERED (More coverage than expected) ===\n")
cat("Positive coverage gap = more articles than predicted by fatality count\n\n")

over_covered <- yearly_data %>%
  arrange(desc(coverage_gap)) %>%
  head(10) %>%
  select(iso3c, country, year, deaths, conflict_articles, coverage_ratio, coverage_gap, continent)

print(over_covered)

# --- Top 10 UNDER-COVERED (most negative residuals) ---
cat("\n=== TOP 10 UNDER-COVERED (Less coverage than expected) ===\n")
cat("Negative coverage gap = fewer articles than predicted by fatality count\n\n")

under_covered <- yearly_data %>%
  arrange(coverage_gap) %>%
  head(10) %>%
  select(iso3c, country, year, deaths, conflict_articles, coverage_ratio, coverage_gap, continent)

print(under_covered)

# =============================================================================
# PART 5: COMPARISON PAIRS - Similar fatalities, different coverage
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 5: STRIKING COMPARISON PAIRS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("Finding pairs with similar fatalities but very different coverage...\n\n")

# Get over and under covered observations
over_pool <- yearly_data %>% filter(coverage_gap > 1.5)  # > 1.5 SD above mean
under_pool <- yearly_data %>% filter(coverage_gap < -1.5)  # > 1.5 SD below mean

cat("Candidates: ", nrow(over_pool), " over-covered, ", nrow(under_pool), " under-covered\n\n")

# Find pairs where log_deaths are similar (within 0.5)
find_pairs <- function(over_df, under_df, max_log_diff = 0.5) {
  pairs <- list()

  for (i in 1:nrow(over_df)) {
    over_obs <- over_df[i, ]

    # Find under-covered with similar deaths
    matches <- under_df %>%
      filter(abs(log_deaths - over_obs$log_deaths) < max_log_diff) %>%
      mutate(
        log_diff = abs(log_deaths - over_obs$log_deaths),
        gap_diff = over_obs$coverage_gap - coverage_gap
      ) %>%
      arrange(desc(gap_diff)) %>%
      head(1)

    if (nrow(matches) > 0) {
      pairs[[length(pairs) + 1]] <- list(
        over = over_obs,
        under = matches,
        log_diff = matches$log_diff,
        gap_diff = matches$gap_diff
      )
    }
  }

  # Sort by gap difference and return top pairs
  pairs <- pairs[order(sapply(pairs, function(x) -x$gap_diff))]
  return(pairs)
}

pairs <- find_pairs(over_pool, under_pool)

if (length(pairs) >= 3) {
  cat("=== TOP 3 COMPARISON PAIRS ===\n\n")

  for (i in 1:min(3, length(pairs))) {
    pair <- pairs[[i]]

    cat("--- PAIR ", i, " ---\n", sep = "")
    cat("Gap difference:", round(pair$gap_diff, 2), "standard deviations\n")
    cat("Log(deaths) difference:", round(pair$log_diff, 3), "\n\n")

    cat("OVER-COVERED:\n")
    cat("  ", pair$over$country, " (", pair$over$year, ")\n", sep = "")
    cat("  Deaths:", pair$over$deaths, "\n")
    cat("  Articles:", pair$over$conflict_articles, "\n")
    cat("  Ratio:", round(pair$over$coverage_ratio, 1), "articles per death\n")
    cat("  Coverage gap:", round(pair$over$coverage_gap, 2), "SD\n\n")

    cat("UNDER-COVERED:\n")
    cat("  ", pair$under$country, " (", pair$under$year, ")\n", sep = "")
    cat("  Deaths:", pair$under$deaths, "\n")
    cat("  Articles:", pair$under$conflict_articles, "\n")
    cat("  Ratio:", round(pair$under$coverage_ratio, 1), "articles per death\n")
    cat("  Coverage gap:", round(pair$under$coverage_gap, 2), "SD\n\n")

    # Calculate how different the coverage is
    ratio_diff <- pair$over$coverage_ratio / pair$under$coverage_ratio
    cat("The over-covered conflict received ", round(ratio_diff, 1),
        "x more articles per death\n\n", sep = "")
  }
} else {
  cat("Not enough pairs found with current criteria.\n")
}

# =============================================================================
# PART 6: COUNTRY-LEVEL SUMMARY (Average coverage gap across years)
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 6: COUNTRY-LEVEL SUMMARY\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

country_summary <- yearly_data %>%
  group_by(iso3c, country, continent) %>%
  summarise(
    n_years = n(),
    total_deaths = sum(deaths),
    total_articles = sum(conflict_articles),
    mean_coverage_gap = mean(coverage_gap),
    sd_coverage_gap = sd(coverage_gap),
    .groups = "drop"
  ) %>%
  filter(n_years >= 3) %>%  # At least 3 years of data
  arrange(desc(mean_coverage_gap))

cat("Countries with at least 3 years of data:", nrow(country_summary), "\n\n")

cat("=== TOP 10 CONSISTENTLY OVER-COVERED COUNTRIES ===\n")
print(head(country_summary %>%
             select(iso3c, country, continent, n_years, total_deaths, mean_coverage_gap), 10))

cat("\n=== TOP 10 CONSISTENTLY UNDER-COVERED COUNTRIES ===\n")
print(tail(country_summary %>%
             select(iso3c, country, continent, n_years, total_deaths, mean_coverage_gap), 10) %>%
        arrange(mean_coverage_gap))

# =============================================================================
# PART 7: VISUALIZATIONS
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 7: VISUALIZATIONS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Plot 1: Log-log scatter with regression line ---
# Highlight extreme cases
yearly_data <- yearly_data %>%
  mutate(
    extreme = case_when(
      coverage_gap > 2 ~ "Over-covered (>2 SD)",
      coverage_gap < -2 ~ "Under-covered (<-2 SD)",
      TRUE ~ "Normal"
    )
  )

p1 <- ggplot(yearly_data, aes(x = log_deaths, y = log_articles)) +
  geom_point(aes(color = extreme), alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linewidth = 1) +
  scale_color_manual(values = c("Over-covered (>2 SD)" = "#E41A1C",
                                 "Under-covered (<-2 SD)" = "#377EB8",
                                 "Normal" = "gray50")) +
  labs(
    title = "Coverage Gap: Log-Log Regression of GDELT Articles vs ACLED Deaths",
    subtitle = paste0("Country-year level (n=", nrow(yearly_data),
                      "). R² = ", round(summary(model_yearly)$r.squared, 3)),
    x = "Log(Deaths)",
    y = "Log(Conflict Articles)",
    color = "Coverage Status"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/coverage_gap_scatter.png", p1, width = 10, height = 8, dpi = 150)
cat("Saved: 04_outputs/charts/coverage_gap_scatter.png\n")

# --- Plot 2: Coverage gap by continent ---
p2 <- ggplot(yearly_data, aes(x = reorder(continent, coverage_gap, FUN = median), y = coverage_gap)) +
  geom_boxplot(fill = "steelblue", alpha = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  coord_flip() +
  labs(
    title = "Coverage Gap by Continent",
    subtitle = "Positive = over-covered, Negative = under-covered",
    x = "",
    y = "Coverage Gap (Standard Deviations)"
  ) +
  theme_minimal()

ggsave("04_outputs/charts/coverage_gap_by_continent.png", p2, width = 10, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/coverage_gap_by_continent.png\n")

# --- Plot 3: Coverage gap over time ---
gap_by_year <- yearly_data %>%
  group_by(year, continent) %>%
  summarise(
    mean_gap = mean(coverage_gap),
    median_gap = median(coverage_gap),
    .groups = "drop"
  )

p3 <- ggplot(gap_by_year, aes(x = year, y = mean_gap, color = continent)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "Average Coverage Gap Over Time by Continent",
    subtitle = "Positive = over-covered relative to deaths, Negative = under-covered",
    x = "Year",
    y = "Mean Coverage Gap (SD)",
    color = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/coverage_gap_over_time.png", p3, width = 12, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/coverage_gap_over_time.png\n")

# --- Plot 4: Top/Bottom countries ---
top_bottom <- bind_rows(
  country_summary %>% head(10) %>% mutate(type = "Over-covered"),
  country_summary %>% tail(10) %>% mutate(type = "Under-covered")
)

p4 <- ggplot(top_bottom, aes(x = reorder(country, mean_coverage_gap), y = mean_coverage_gap, fill = type)) +
  geom_col() +
  geom_hline(yintercept = 0, color = "black") +
  coord_flip() +
  scale_fill_manual(values = c("Over-covered" = "#E41A1C", "Under-covered" = "#377EB8")) +
  labs(
    title = "Top 10 Most Over-Covered and Under-Covered Countries",
    subtitle = "Based on average coverage gap across all years with data",
    x = "",
    y = "Mean Coverage Gap (SD)",
    fill = ""
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/coverage_gap_top_bottom.png", p4, width = 10, height = 8, dpi = 150)
cat("Saved: 04_outputs/charts/coverage_gap_top_bottom.png\n")

# =============================================================================
# PART 8: SAVE OUTPUTS
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 8: OUTPUT FILES\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Full ranked list (yearly)
yearly_output <- yearly_data %>%
  select(iso3c, country, year, continent, region,
         deaths, conflict_articles, coverage_ratio,
         log_deaths, log_articles, fitted, residual, coverage_gap) %>%
  arrange(desc(coverage_gap))

write_csv(yearly_output, "02_data/processed/GPI2026/coverage_gap_country_year.csv")
cat("Saved: coverage_gap_country_year.csv (", nrow(yearly_output), " rows)\n", sep = "")

# Country summary
write_csv(country_summary, "02_data/processed/GPI2026/coverage_gap_country_summary.csv")
cat("Saved: coverage_gap_country_summary.csv (", nrow(country_summary), " rows)\n", sep = "")

# Comparison pairs
if (length(pairs) >= 3) {
  pairs_df <- bind_rows(lapply(1:min(5, length(pairs)), function(i) {
    pair <- pairs[[i]]
    tibble(
      pair_id = i,
      type = c("over", "under"),
      iso3c = c(pair$over$iso3c, pair$under$iso3c),
      country = c(pair$over$country, pair$under$country),
      year = c(pair$over$year, pair$under$year),
      deaths = c(pair$over$deaths, pair$under$deaths),
      articles = c(pair$over$conflict_articles, pair$under$conflict_articles),
      coverage_ratio = c(pair$over$coverage_ratio, pair$under$coverage_ratio),
      coverage_gap = c(pair$over$coverage_gap, pair$under$coverage_gap),
      gap_difference = pair$gap_diff
    )
  }))

  write_csv(pairs_df, "02_data/processed/GPI2026/coverage_gap_comparison_pairs.csv")
  cat("Saved: coverage_gap_comparison_pairs.csv (", nrow(pairs_df), " rows)\n", sep = "")
}

# =============================================================================
# SUMMARY
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("SUMMARY\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("METHODOLOGY:\n")
cat("  - Model: log(articles) = β₀ + β₁ × log(deaths) + ε\n")
cat("  - Coverage gap = standardized residual (z-score)\n")
cat("  - Positive gap = more coverage than expected\n")
cat("  - Negative gap = less coverage than expected\n\n")

cat("KEY FINDINGS:\n")
cat("  1. Model explains ", round(summary(model_yearly)$r.squared * 100, 1),
    "% of variance in coverage\n", sep = "")
cat("  2. Coefficient on log(deaths): ", round(coef(model_yearly)[2], 3),
    " (elasticity)\n", sep = "")
cat("     → A 1% increase in deaths → ", round(coef(model_yearly)[2], 2),
    "% increase in articles\n", sep = "")

# Most over-covered
top_over <- country_summary %>% head(3)
cat("\n  3. Most consistently over-covered:\n")
for (i in 1:3) {
  cat("     - ", top_over$country[i], " (+", round(top_over$mean_coverage_gap[i], 2), " SD)\n", sep = "")
}

# Most under-covered
top_under <- country_summary %>% tail(3) %>% arrange(mean_coverage_gap)
cat("\n  4. Most consistently under-covered:\n")
for (i in 1:3) {
  cat("     - ", top_under$country[i], " (", round(top_under$mean_coverage_gap[i], 2), " SD)\n", sep = "")
}

cat("\nAll output saved to 02_data/processed/GPI2026/ and 04_outputs/charts/\n")
