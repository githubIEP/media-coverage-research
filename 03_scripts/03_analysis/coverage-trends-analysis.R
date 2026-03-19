# Coverage Trends Analysis
# Investigates GDELT media coverage patterns relative to ACLED conflict events
# Questions: Are coverage ratios stable? What are outliers? Country/time trends?

library(tidyverse)
library(scales)
library(countrycode)

# Ensure output directory exists
if (!dir.exists("04_outputs/charts")) {
  dir.create("04_outputs/charts", recursive = TRUE)
}

# --- Load joined data ---
joined <- read_csv("02_data/processed/GPI2026/acled_gdelt_joined.csv")

# Focus on matched rows only (have both ACLED and GDELT data)
matched <- joined %>%
  filter(!is.na(deaths) & !is.na(distinct_events))

# Add region/continent information for ACLED coverage expansion analysis
matched <- matched %>%
  mutate(
    continent = countrycode(iso3c, origin = "iso3c", destination = "continent", warn = FALSE),
    region = countrycode(iso3c, origin = "iso3c", destination = "region", warn = FALSE),
    # ACLED coverage phases based on their expansion timeline
    acled_coverage_phase = case_when(
      continent == "Africa" ~ "Phase 1: Africa (2015+)",
      region %in% c("Western Asia", "Northern Africa") ~ "Phase 2: Middle East (2016+)",
      continent == "Asia" & !region %in% c("Western Asia") ~ "Phase 3: South/East Asia (2017+)",
      continent == "Europe" ~ "Phase 4: Europe (2018+)",
      continent == "Americas" ~ "Phase 5: Americas (2019+)",
      TRUE ~ "Other"
    )
  )

cat("Matched rows:", nrow(matched), "\n")
cat("Countries:", n_distinct(matched$iso3c), "\n")
cat("Continents:", paste(unique(na.omit(matched$continent)), collapse = ", "), "\n\n")

# =============================================================================
# PART 0: ACLED COVERAGE EXPANSION ANALYSIS
# =============================================================================
# ACLED expanded coverage over time:
# - 2015: Africa + few Middle East exceptions
# - 2016: Middle East properly added
# - 2018-2020: Eastern Europe, Central Asia, Latin America progressively added
# - 2022: Truly global
#
# Hypothesis: Declining GDELT/ACLED ratio is due to ACLED denominator increasing
# as coverage expanded, NOT changes in media coverage patterns.

cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 0: ACLED COVERAGE EXPANSION ANALYSIS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Count unique countries per year by region ---
countries_by_year_region <- matched %>%
  group_by(year, continent) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    total_events = sum(event_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(year, continent)

cat("Countries covered by ACLED per year, by continent:\n")
countries_wide <- countries_by_year_region %>%
  select(year, continent, n_countries) %>%
  pivot_wider(names_from = continent, values_from = n_countries, values_fill = 0)
print(countries_wide)

# --- Total countries per year ---
countries_per_year <- matched %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    total_acled_events = sum(event_count, na.rm = TRUE),
    total_gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    .groups = "drop"
  )

cat("\nTotal countries in ACLED data per year:\n")
print(countries_per_year)

# --- Events by region over time ---
events_by_region_year <- matched %>%
  group_by(year, acled_coverage_phase) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    total_events = sum(event_count, na.rm = TRUE),
    total_deaths = sum(deaths, na.rm = TRUE),
    total_gdelt = sum(conflict_articles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(year, acled_coverage_phase)

cat("\nACLED events by coverage phase and year:\n")
events_wide <- events_by_region_year %>%
  select(year, acled_coverage_phase, total_events) %>%
  pivot_wider(names_from = acled_coverage_phase, values_from = total_events, values_fill = 0)
print(events_wide)

# --- Calculate ratio for Africa-only (consistent coverage) vs global ---
cat("\n--- RATIO COMPARISON: Africa-only vs Global ---\n")
cat("If ACLED expansion explains the ratio decline, Africa-only ratio should be STABLE\n\n")

africa_only <- matched %>%
  filter(continent == "Africa") %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    ratio = gdelt_articles / acled_events,
    .groups = "drop"
  )

global_all <- matched %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    ratio = gdelt_articles / acled_events,
    .groups = "drop"
  )

comparison <- africa_only %>%
  select(year, africa_countries = n_countries, africa_events = acled_events,
         africa_ratio = ratio) %>%
  left_join(
    global_all %>% select(year, global_countries = n_countries, global_events = acled_events,
                          global_ratio = ratio),
    by = "year"
  ) %>%
  mutate(
    africa_pct_of_global_events = africa_events / global_events * 100,
    ratio_difference = global_ratio - africa_ratio
  )

cat("Africa vs Global comparison:\n")
print(comparison)

# --- First appearance of each country in the dataset ---
first_appearance <- matched %>%
  group_by(iso3c, country, continent, region) %>%
  summarise(first_year = min(year), .groups = "drop") %>%
  arrange(first_year, continent, country)

cat("\n--- Countries by first appearance year ---\n")
first_appearance_summary <- first_appearance %>%
  group_by(first_year, continent) %>%
  summarise(n_countries = n(), .groups = "drop") %>%
  pivot_wider(names_from = continent, values_from = n_countries, values_fill = 0)
print(first_appearance_summary)

# Countries that appeared AFTER 2015 (ACLED expansion)
new_countries <- first_appearance %>%
  filter(first_year > 2015) %>%
  arrange(first_year, continent)

cat("\nCountries added after 2015 (", nrow(new_countries), " total):\n")
print(head(new_countries, 30))

# =============================================================================
# PART 0b: INDEPENDENT ANALYSIS - GDELT vs ACLED Trends
# =============================================================================
# The ratio decline could be driven by:
# 1. GDELT articles decreasing (numerator shrinking)
# 2. ACLED events increasing (denominator growing)
# 3. Both
# Let's examine each independently

cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 0b: INDEPENDENT GDELT vs ACLED TRENDS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Africa-only: GDELT and ACLED trends independently ---
africa_independent <- matched %>%
  filter(continent == "Africa") %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    acled_deaths = sum(deaths, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    gdelt_events = sum(conflict_events, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Index to 2015 = 100 for comparison
    acled_index = acled_events / acled_events[year == 2015] * 100,
    gdelt_index = gdelt_articles / gdelt_articles[year == 2015] * 100,
    # Year-over-year growth
    acled_yoy = (acled_events / lag(acled_events) - 1) * 100,
    gdelt_yoy = (gdelt_articles / lag(gdelt_articles) - 1) * 100
  )

cat("AFRICA ONLY - Independent trends (indexed to 2015 = 100):\n")
print(africa_independent %>%
        select(year, n_countries, acled_events, acled_index, gdelt_articles, gdelt_index))

cat("\n--- Africa: Which is changing more? ---\n")
cat("ACLED events 2015:", africa_independent$acled_events[africa_independent$year == 2015], "\n")
cat("ACLED events 2024:", africa_independent$acled_events[africa_independent$year == 2024], "\n")
cat("ACLED growth:", round(africa_independent$acled_index[africa_independent$year == 2024] - 100, 1), "%\n\n")

cat("GDELT articles 2015:", africa_independent$gdelt_articles[africa_independent$year == 2015], "\n")
cat("GDELT articles 2024:", africa_independent$gdelt_articles[africa_independent$year == 2024], "\n")
cat("GDELT growth:", round(africa_independent$gdelt_index[africa_independent$year == 2024] - 100, 1), "%\n\n")

# --- Global: GDELT and ACLED trends independently ---
global_independent <- matched %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    acled_deaths = sum(deaths, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    gdelt_events = sum(conflict_events, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    acled_index = acled_events / acled_events[year == 2015] * 100,
    gdelt_index = gdelt_articles / gdelt_articles[year == 2015] * 100
  )

cat("GLOBAL - Independent trends (indexed to 2015 = 100):\n")
print(global_independent %>%
        select(year, n_countries, acled_events, acled_index, gdelt_articles, gdelt_index))

cat("\n--- Global: Which is changing more? ---\n")
cat("ACLED events 2015:", global_independent$acled_events[global_independent$year == 2015], "\n")
cat("ACLED events 2024:", global_independent$acled_events[global_independent$year == 2024], "\n")
cat("ACLED growth:", round(global_independent$acled_index[global_independent$year == 2024] - 100, 1), "%\n\n")

cat("GDELT articles 2015:", global_independent$gdelt_articles[global_independent$year == 2015], "\n")
cat("GDELT articles 2024:", global_independent$gdelt_articles[global_independent$year == 2024], "\n")
cat("GDELT growth:", round(global_independent$gdelt_index[global_independent$year == 2024] - 100, 1), "%\n\n")

# --- Decomposition: How much does each factor contribute to ratio change? ---
cat("--- RATIO DECOMPOSITION ---\n")
cat("Africa ratio = GDELT_articles / ACLED_events\n\n")

africa_2015 <- africa_independent %>% filter(year == 2015)
africa_2024 <- africa_independent %>% filter(year == 2024)

ratio_2015 <- africa_2015$gdelt_articles / africa_2015$acled_events
ratio_2024 <- africa_2024$gdelt_articles / africa_2024$acled_events

# What if only ACLED changed (GDELT stayed same)?
ratio_if_only_acled_changed <- africa_2015$gdelt_articles / africa_2024$acled_events

# What if only GDELT changed (ACLED stayed same)?
ratio_if_only_gdelt_changed <- africa_2024$gdelt_articles / africa_2015$acled_events

cat("Africa 2015 ratio:", round(ratio_2015, 1), "\n")
cat("Africa 2024 ratio:", round(ratio_2024, 1), "\n")
cat("Actual change:", round(ratio_2024 - ratio_2015, 1), "\n\n")

cat("If ONLY ACLED changed (GDELT constant):", round(ratio_if_only_acled_changed, 1), "\n")
cat("  → ACLED contribution:", round(ratio_if_only_acled_changed - ratio_2015, 1), "\n\n")

cat("If ONLY GDELT changed (ACLED constant):", round(ratio_if_only_gdelt_changed, 1), "\n")
cat("  → GDELT contribution:", round(ratio_if_only_gdelt_changed - ratio_2015, 1), "\n\n")

# Percentage attribution
total_change <- ratio_2024 - ratio_2015
acled_contribution <- ratio_if_only_acled_changed - ratio_2015
gdelt_contribution <- ratio_if_only_gdelt_changed - ratio_2015

cat("ATTRIBUTION (approximate):\n")
cat("  ACLED growth explains:", round(acled_contribution / total_change * 100, 1), "% of ratio decline\n")
cat("  GDELT change explains:", round(gdelt_contribution / total_change * 100, 1), "% of ratio decline\n")

# =============================================================================
# PART 1: Libya Deep Dive - Is March 2015 an outlier?
# =============================================================================
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 1: LIBYA ANALYSIS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

libya <- matched %>%
  filter(iso3c == "LBY") %>%
  arrange(year, month)

cat("Libya: All months (", nrow(libya), " observations)\n\n")

libya_summary <- libya %>%
  summarise(
    n_months = n(),
    mean_ratio = mean(gdelt_articles_per_acled_event, na.rm = TRUE),
    median_ratio = median(gdelt_articles_per_acled_event, na.rm = TRUE),
    sd_ratio = sd(gdelt_articles_per_acled_event, na.rm = TRUE),
    min_ratio = min(gdelt_articles_per_acled_event, na.rm = TRUE),
    max_ratio = max(gdelt_articles_per_acled_event, na.rm = TRUE),
    q25 = quantile(gdelt_articles_per_acled_event, 0.25, na.rm = TRUE),
    q75 = quantile(gdelt_articles_per_acled_event, 0.75, na.rm = TRUE)
  )

cat("Libya coverage ratio (GDELT articles / ACLED events) statistics:\n")
print(libya_summary)

# Where does March 2015 fall?
libya_mar2015 <- libya %>% filter(year == 2015 & month == 3)
cat("\nLibya March 2015:\n")
cat("  ACLED events:", libya_mar2015$event_count, "\n")
cat("  GDELT conflict articles:", libya_mar2015$conflict_articles, "\n")
cat("  Ratio:", libya_mar2015$gdelt_articles_per_acled_event, "\n")
cat("  Percentile:",
    mean(libya$gdelt_articles_per_acled_event <= libya_mar2015$gdelt_articles_per_acled_event, na.rm = TRUE) * 100,
    "%\n")

# Show Libya over time
cat("\nLibya coverage ratio by year:\n")
libya_yearly <- libya %>%
  group_by(year) %>%
  summarise(
    n_months = n(),
    total_acled_events = sum(event_count),
    total_gdelt_articles = sum(conflict_articles),
    mean_monthly_ratio = mean(gdelt_articles_per_acled_event, na.rm = TRUE),
    median_monthly_ratio = median(gdelt_articles_per_acled_event, na.rm = TRUE),
    .groups = "drop"
  )
print(libya_yearly)

# =============================================================================
# PART 2: Cross-Country Comparison - Is Libya unusual?
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 2: CROSS-COUNTRY COMPARISON\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Compute country-level statistics (excluding Jan 2015)
country_stats <- matched %>%
  filter(!(year == 2015 & month == 1)) %>%  # Exclude incomplete GDELT month
  group_by(iso3c, country) %>%
  summarise(
    n_months = n(),
    total_acled_events = sum(event_count, na.rm = TRUE),
    total_acled_deaths = sum(deaths, na.rm = TRUE),
    total_gdelt_articles = sum(conflict_articles, na.rm = TRUE),

    # Ratio statistics
    mean_ratio = mean(gdelt_articles_per_acled_event, na.rm = TRUE),
    median_ratio = median(gdelt_articles_per_acled_event, na.rm = TRUE),
    sd_ratio = sd(gdelt_articles_per_acled_event, na.rm = TRUE),
    cv_ratio = sd_ratio / mean_ratio,  # Coefficient of variation (stability measure)

    .groups = "drop"
  ) %>%
  filter(n_months >= 12) %>%  # Only countries with at least 12 months of data
  arrange(desc(total_acled_events))

cat("Countries with 12+ months of data:", nrow(country_stats), "\n\n")

cat("Top 20 conflict countries - coverage ratio statistics:\n")
print(head(country_stats %>% select(iso3c, country, n_months, total_acled_events,
                                      mean_ratio, median_ratio, sd_ratio, cv_ratio), 20))

# Where does Libya rank?
cat("\nLibya's rank among all countries:\n")
libya_rank <- country_stats %>%
  mutate(
    rank_by_events = rank(-total_acled_events),
    rank_by_mean_ratio = rank(-mean_ratio),
    rank_by_cv = rank(cv_ratio)  # Lower CV = more stable
  ) %>%
  filter(iso3c == "LBY")
print(libya_rank %>% select(iso3c, total_acled_events, rank_by_events,
                             mean_ratio, rank_by_mean_ratio, cv_ratio, rank_by_cv))

# =============================================================================
# PART 3: Stability Analysis - Which countries have stable ratios?
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 3: RATIO STABILITY ANALYSIS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("Countries with MOST STABLE coverage ratios (lowest CV):\n")
print(head(country_stats %>%
             filter(total_acled_events >= 100) %>%  # At least 100 events total
             arrange(cv_ratio) %>%
             select(iso3c, country, n_months, total_acled_events, mean_ratio, cv_ratio), 15))

cat("\nCountries with LEAST STABLE coverage ratios (highest CV):\n")
print(head(country_stats %>%
             filter(total_acled_events >= 100) %>%
             arrange(desc(cv_ratio)) %>%
             select(iso3c, country, n_months, total_acled_events, mean_ratio, cv_ratio), 15))

# =============================================================================
# PART 4: Time Trends - How do ratios change over time globally?
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 4: GLOBAL TIME TRENDS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

yearly_global <- matched %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    total_acled_events = sum(event_count, na.rm = TRUE),
    total_acled_deaths = sum(deaths, na.rm = TRUE),
    total_gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    overall_ratio = total_gdelt_articles / total_acled_events,
    mean_country_ratio = mean(gdelt_articles_per_acled_event, na.rm = TRUE),
    median_country_ratio = median(gdelt_articles_per_acled_event, na.rm = TRUE),
    .groups = "drop"
  )

cat("Global yearly trends:\n")
print(yearly_global)

# Monthly trends (to see if there's seasonality or other patterns)
monthly_global <- matched %>%
  filter(!(year == 2015 & month == 1)) %>%
  mutate(year_month = paste(year, sprintf("%02d", month), sep = "-")) %>%
  group_by(year_month, year, month) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    total_acled_events = sum(event_count, na.rm = TRUE),
    total_gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    overall_ratio = total_gdelt_articles / total_acled_events,
    .groups = "drop"
  ) %>%
  arrange(year, month)

cat("\nMonthly global ratio trend (first 24 months, excluding Jan 2015):\n")
print(head(monthly_global, 24))

cat("\nMonthly global ratio trend (last 24 months):\n")
print(tail(monthly_global, 24))

# =============================================================================
# PART 5: Outlier Detection
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 5: OUTLIER DETECTION\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Calculate z-scores within each country
matched_with_zscore <- matched %>%
  filter(!(year == 2015 & month == 1)) %>%
  group_by(iso3c) %>%
  mutate(
    country_mean = mean(gdelt_articles_per_acled_event, na.rm = TRUE),
    country_sd = sd(gdelt_articles_per_acled_event, na.rm = TRUE),
    z_score = (gdelt_articles_per_acled_event - country_mean) / country_sd
  ) %>%
  ungroup()

# Extreme outliers (|z| > 3)
extreme_outliers <- matched_with_zscore %>%
  filter(abs(z_score) > 3) %>%
  arrange(desc(abs(z_score))) %>%
  select(iso3c, country, year, month, event_count, conflict_articles,
         gdelt_articles_per_acled_event, country_mean, z_score)

cat("Extreme outliers (|z-score| > 3 within country):\n")
cat("Count:", nrow(extreme_outliers), "\n\n")
print(head(extreme_outliers, 20))

# High coverage months (top 1% globally)
threshold_99 <- quantile(matched$gdelt_articles_per_acled_event, 0.99, na.rm = TRUE)
high_coverage <- matched %>%
  filter(gdelt_articles_per_acled_event >= threshold_99) %>%
  arrange(desc(gdelt_articles_per_acled_event)) %>%
  select(iso3c, country, year, month, event_count, deaths, conflict_articles,
         gdelt_articles_per_acled_event)

cat("\nTop 1% highest coverage ratios globally (threshold:", round(threshold_99, 1), "):\n")
print(head(high_coverage, 20))

# =============================================================================
# PART 6: Summary Statistics
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 6: SUMMARY\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

global_summary <- matched %>%
  filter(!(year == 2015 & month == 1)) %>%
  summarise(
    n_observations = n(),
    n_countries = n_distinct(iso3c),

    # Global ratio
    total_acled_events = sum(event_count, na.rm = TRUE),
    total_gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    global_ratio = total_gdelt_articles / total_acled_events,

    # Distribution of monthly ratios
    mean_ratio = mean(gdelt_articles_per_acled_event, na.rm = TRUE),
    median_ratio = median(gdelt_articles_per_acled_event, na.rm = TRUE),
    sd_ratio = sd(gdelt_articles_per_acled_event, na.rm = TRUE),
    q10 = quantile(gdelt_articles_per_acled_event, 0.10, na.rm = TRUE),
    q25 = quantile(gdelt_articles_per_acled_event, 0.25, na.rm = TRUE),
    q75 = quantile(gdelt_articles_per_acled_event, 0.75, na.rm = TRUE),
    q90 = quantile(gdelt_articles_per_acled_event, 0.90, na.rm = TRUE)
  )

cat("Global summary (excluding Jan 2015):\n")
print(global_summary)

cat("\n\nKEY FINDINGS:\n")
cat("1. Global median coverage: ~", round(global_summary$median_ratio, 1),
    " GDELT articles per ACLED event\n")
cat("2. Libya March 2015 ratio (122.5) is in the top ",
    round((1 - mean(matched$gdelt_articles_per_acled_event <= 122.5, na.rm = TRUE)) * 100, 1),
    "% globally\n")
cat("3. See country_stats for stability analysis (CV = coefficient of variation)\n")

# --- Save outputs ---
write_csv(country_stats, "02_data/processed/GPI2026/coverage_by_country.csv")
write_csv(yearly_global, "02_data/processed/GPI2026/coverage_yearly_global.csv")
write_csv(monthly_global, "02_data/processed/GPI2026/coverage_monthly_global.csv")

cat("\n\nOutput files saved:\n")
cat("- coverage_by_country.csv\n")
cat("- coverage_yearly_global.csv\n")
cat("- coverage_monthly_global.csv\n")

# =============================================================================
# PART 7: VISUALIZATIONS - Global Coverage Over Time
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 7: VISUALIZATIONS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Create date column for plotting
monthly_global <- monthly_global %>%
  mutate(date = as.Date(paste0(year_month, "-01")))

# --- Plot 1: ACLED Events and GDELT Articles Over Time (dual axis) ---
# Scale factor to align the two series visually
scale_factor <- max(monthly_global$total_gdelt_articles) / max(monthly_global$total_acled_events)

p1 <- ggplot(monthly_global, aes(x = date)) +
  geom_line(aes(y = total_acled_events, color = "ACLED Conflict Events"), linewidth = 1) +
  geom_line(aes(y = total_gdelt_articles / scale_factor, color = "GDELT Conflict Articles (scaled)"), linewidth = 1) +
  scale_y_continuous(
    name = "ACLED Conflict Events",
    sec.axis = sec_axis(~ . * scale_factor, name = "GDELT Conflict Articles", labels = scales::comma)
  ) +
  scale_color_manual(values = c("ACLED Conflict Events" = "#E41A1C", "GDELT Conflict Articles (scaled)" = "#377EB8")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title = "Global Conflict Coverage: ACLED Events vs GDELT Articles",
    subtitle = "Monthly totals, Feb 2015 - Dec 2024",
    x = "Date",
    color = "Data Source"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.title.y.left = element_text(color = "#E41A1C"),
    axis.title.y.right = element_text(color = "#377EB8")
  )

ggsave("04_outputs/charts/global_coverage_dual_axis.png", p1, width = 12, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/global_coverage_dual_axis.png\n")

# --- Plot 2: Coverage Ratio Over Time ---
p2 <- ggplot(monthly_global, aes(x = date, y = overall_ratio)) +
  geom_line(color = "#4DAF4A", linewidth = 1) +
  geom_smooth(method = "loess", se = TRUE, color = "#984EA3", alpha = 0.2) +
  geom_hline(yintercept = median(monthly_global$overall_ratio), linetype = "dashed", color = "gray50") +
  annotate("text", x = min(monthly_global$date), y = median(monthly_global$overall_ratio),
           label = paste("Median:", round(median(monthly_global$overall_ratio), 1)),
           hjust = 0, vjust = -0.5, size = 3, color = "gray50") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title = "GDELT Articles per ACLED Event Over Time",
    subtitle = "Global monthly ratio with LOESS trend",
    x = "Date",
    y = "GDELT Articles / ACLED Events"
  ) +
  theme_minimal()

ggsave("04_outputs/charts/coverage_ratio_trend.png", p2, width = 12, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/coverage_ratio_trend.png\n")

# --- Plot 3: Stacked Area - ACLED vs GDELT (normalized to show relative trends) ---
monthly_normalized <- monthly_global %>%
  mutate(
    acled_normalized = total_acled_events / max(total_acled_events) * 100,
    gdelt_normalized = total_gdelt_articles / max(total_gdelt_articles) * 100
  ) %>%
  pivot_longer(
    cols = c(acled_normalized, gdelt_normalized),
    names_to = "source",
    values_to = "normalized_value"
  ) %>%
  mutate(source = ifelse(source == "acled_normalized", "ACLED Events", "GDELT Articles"))

p3 <- ggplot(monthly_normalized, aes(x = date, y = normalized_value, color = source)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("ACLED Events" = "#E41A1C", "GDELT Articles" = "#377EB8")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title = "Normalized Trends: ACLED Events vs GDELT Articles",
    subtitle = "Both series scaled to 0-100% of their maximum value",
    x = "Date",
    y = "% of Maximum",
    color = "Data Source"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/normalized_trends.png", p3, width = 12, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/normalized_trends.png\n")

# --- Plot 4: Yearly Summary Bar Chart ---
yearly_long <- yearly_global %>%
  select(year, total_acled_events, total_gdelt_articles) %>%
  pivot_longer(cols = c(total_acled_events, total_gdelt_articles),
               names_to = "metric", values_to = "count") %>%
  mutate(metric = ifelse(metric == "total_acled_events", "ACLED Events", "GDELT Articles"))

p4 <- ggplot(yearly_long, aes(x = factor(year), y = count, fill = metric)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("ACLED Events" = "#E41A1C", "GDELT Articles" = "#377EB8")) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Yearly Totals: ACLED Events vs GDELT Articles",
    x = "Year",
    y = "Count",
    fill = "Data Source"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/yearly_totals_bar.png", p4, width = 10, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/yearly_totals_bar.png\n")

# --- Plot 5: ACLED Coverage Expansion - Countries per year by continent ---
p5 <- ggplot(countries_by_year_region %>% filter(!is.na(continent)),
             aes(x = factor(year), y = n_countries, fill = continent)) +
  geom_col() +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "ACLED Coverage Expansion: Countries by Continent Over Time",
    subtitle = "ACLED expanded from Africa (2015) to global coverage (2022)",
    x = "Year",
    y = "Number of Countries",
    fill = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/acled_coverage_expansion.png", p5, width = 12, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/acled_coverage_expansion.png\n")

# --- Plot 6: Africa-only vs Global ratio comparison ---
ratio_comparison_long <- comparison %>%
  select(year, `Africa Only` = africa_ratio, `Global` = global_ratio) %>%
  pivot_longer(cols = c(`Africa Only`, `Global`),
               names_to = "scope", values_to = "ratio")

p6 <- ggplot(ratio_comparison_long, aes(x = factor(year), y = ratio, color = scope, group = scope)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(values = c("Africa Only" = "#E41A1C", "Global" = "#377EB8")) +
  labs(
    title = "GDELT/ACLED Ratio: Africa-Only vs Global",
    subtitle = "If ratio decline is due to ACLED expansion, Africa-only should be more stable",
    x = "Year",
    y = "GDELT Articles / ACLED Events",
    color = "Scope"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/africa_vs_global_ratio.png", p6, width = 10, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/africa_vs_global_ratio.png\n")

# --- Plot 7: Events by region over time (stacked area) ---
events_by_continent_year <- matched %>%
  filter(!is.na(continent)) %>%
  group_by(year, continent) %>%
  summarise(total_events = sum(event_count, na.rm = TRUE), .groups = "drop")

p7 <- ggplot(events_by_continent_year, aes(x = year, y = total_events, fill = continent)) +
  geom_area(alpha = 0.8) +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "ACLED Conflict Events by Continent Over Time",
    subtitle = "Shows expansion of ACLED coverage beyond Africa",
    x = "Year",
    y = "Total ACLED Events",
    fill = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/events_by_continent.png", p7, width = 12, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/events_by_continent.png\n")

# --- Plot 8: Africa's share of global ACLED events over time ---
p8 <- ggplot(comparison, aes(x = factor(year), y = africa_pct_of_global_events)) +
  geom_col(fill = "#E41A1C", alpha = 0.7) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "gray50") +
  geom_text(aes(label = paste0(round(africa_pct_of_global_events, 1), "%")),
            vjust = -0.5, size = 3) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(
    title = "Africa's Share of Global ACLED Events Over Time",
    subtitle = "Declining share indicates ACLED expansion to other regions",
    x = "Year",
    y = "% of Global Events"
  ) +
  theme_minimal()

ggsave("04_outputs/charts/africa_share_of_events.png", p8, width = 10, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/africa_share_of_events.png\n")

# --- Plot 9: Africa ACLED vs GDELT indexed trends ---
africa_indexed_long <- africa_independent %>%
  select(year, `ACLED Events` = acled_index, `GDELT Articles` = gdelt_index) %>%
  pivot_longer(cols = c(`ACLED Events`, `GDELT Articles`),
               names_to = "metric", values_to = "index")

p9 <- ggplot(africa_indexed_long, aes(x = year, y = index, color = metric)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c("ACLED Events" = "#E41A1C", "GDELT Articles" = "#377EB8")) +
  labs(
    title = "Africa: ACLED Events vs GDELT Articles (Indexed to 2015 = 100)",
    subtitle = "Shows independent growth trajectories - which is changing more?",
    x = "Year",
    y = "Index (2015 = 100)",
    color = "Metric"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/africa_indexed_trends.png", p9, width = 10, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/africa_indexed_trends.png\n")

# --- Plot 10: Global ACLED vs GDELT indexed trends ---
global_indexed_long <- global_independent %>%
  select(year, `ACLED Events` = acled_index, `GDELT Articles` = gdelt_index) %>%
  pivot_longer(cols = c(`ACLED Events`, `GDELT Articles`),
               names_to = "metric", values_to = "index")

p10 <- ggplot(global_indexed_long, aes(x = year, y = index, color = metric)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c("ACLED Events" = "#E41A1C", "GDELT Articles" = "#377EB8")) +
  labs(
    title = "Global: ACLED Events vs GDELT Articles (Indexed to 2015 = 100)",
    subtitle = "Shows independent growth trajectories - which is changing more?",
    x = "Year",
    y = "Index (2015 = 100)",
    color = "Metric"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/global_indexed_trends.png", p10, width = 10, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/global_indexed_trends.png\n")

# --- Plot 11: Side-by-side comparison Africa vs Global indexed ---
combined_indexed <- bind_rows(
  africa_indexed_long %>% mutate(scope = "Africa"),
  global_indexed_long %>% mutate(scope = "Global")
)

p11 <- ggplot(combined_indexed, aes(x = year, y = index, color = metric, linetype = scope)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c("ACLED Events" = "#E41A1C", "GDELT Articles" = "#377EB8")) +
  labs(
    title = "ACLED vs GDELT Growth: Africa vs Global (Indexed to 2015 = 100)",
    subtitle = "Comparing growth trajectories across scopes",
    x = "Year",
    y = "Index (2015 = 100)",
    color = "Metric",
    linetype = "Scope"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/combined_indexed_comparison.png", p11, width = 12, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/combined_indexed_comparison.png\n")

cat("\nAll visualizations saved to 04_outputs/charts/\n")

# --- Summary of findings ---
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("ACLED COVERAGE EXPANSION: KEY FINDINGS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("1. Countries in dataset by year:\n")
cat("   2015:", comparison$global_countries[comparison$year == 2015], "→",
    "2024:", comparison$global_countries[comparison$year == 2024], "\n\n")

cat("2. Africa's share of events:\n")
cat("   2015:", round(comparison$africa_pct_of_global_events[comparison$year == 2015], 1), "% →",
    "2024:", round(comparison$africa_pct_of_global_events[comparison$year == 2024], 1), "%\n\n")

cat("3. Ratio comparison (GDELT articles / ACLED events):\n")
cat("   Global 2015:", round(comparison$global_ratio[comparison$year == 2015], 1), "→",
    "2024:", round(comparison$global_ratio[comparison$year == 2024], 1), "\n")
cat("   Africa 2015:", round(comparison$africa_ratio[comparison$year == 2015], 1), "→",
    "2024:", round(comparison$africa_ratio[comparison$year == 2024], 1), "\n\n")

cat("INTERPRETATION:\n")
cat("If Africa-only ratio is MORE STABLE than global ratio, the declining global\n")
cat("ratio is primarily explained by ACLED coverage expansion, not changes in\n")
cat("media coverage patterns.\n")

# =============================================================================
# PART 8: REGIONAL ANALYSIS - All ACLED Coverage Phases
# =============================================================================
# ACLED coverage timeline:
# - Phase 1: Africa (2015+)
# - Phase 2: Middle East (2016+)
# - Phase 3: South/East Asia (2017+)
# - Phase 4: Europe (2018+)
# - Phase 5: Americas (2019+)
# - Truly global: 2022+

cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 8: REGIONAL ANALYSIS - All ACLED Coverage Phases\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Analyze each region independently ---
regions_to_analyze <- list(
  "Africa" = list(continent = "Africa", start_year = 2015),
  "Middle East" = list(regions = c("Western Asia", "Northern Africa"), start_year = 2016),
  "South/East Asia" = list(continent = "Asia", exclude_regions = c("Western Asia"), start_year = 2017),
  "Europe" = list(continent = "Europe", start_year = 2018),
  "Americas" = list(continent = "Americas", start_year = 2019)
)

regional_trends <- list()

for (region_name in names(regions_to_analyze)) {
  config <- regions_to_analyze[[region_name]]

  # Filter data based on region config
  if (!is.null(config$continent) && is.null(config$exclude_regions)) {
    region_data <- matched %>% filter(continent == config$continent)
  } else if (!is.null(config$regions)) {
    region_data <- matched %>% filter(region %in% config$regions)
  } else if (!is.null(config$exclude_regions)) {
    region_data <- matched %>%
      filter(continent == config$continent, !region %in% config$exclude_regions)
  }

  # Only analyze from the region's start year
  region_data <- region_data %>% filter(year >= config$start_year)

  if (nrow(region_data) == 0) next

  region_yearly <- region_data %>%
    group_by(year) %>%
    summarise(
      n_countries = n_distinct(iso3c),
      acled_events = sum(event_count, na.rm = TRUE),
      gdelt_articles = sum(conflict_articles, na.rm = TRUE),
      ratio = gdelt_articles / acled_events,
      .groups = "drop"
    ) %>%
    mutate(region = region_name)

  regional_trends[[region_name]] <- region_yearly

  cat("\n--- ", region_name, " (from ", config$start_year, "+) ---\n", sep = "")
  print(region_yearly %>% select(year, n_countries, acled_events, gdelt_articles, ratio))
}

# Combine all regional trends
all_regional <- bind_rows(regional_trends)

# --- Plot: Regional ratio trends ---
p12 <- ggplot(all_regional, aes(x = year, y = ratio, color = region)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "GDELT/ACLED Ratio by Region Over Time",
    subtitle = "Each region analyzed from its ACLED coverage start year",
    x = "Year",
    y = "GDELT Articles / ACLED Events",
    color = "Region"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/regional_ratio_trends.png", p12, width = 12, height = 6, dpi = 150)
cat("\nSaved: 04_outputs/charts/regional_ratio_trends.png\n")

# --- Indexed trends by region (each from its start year = 100) ---
regional_indexed <- all_regional %>%
  group_by(region) %>%
  mutate(
    ratio_index = ratio / first(ratio) * 100,
    acled_index = acled_events / first(acled_events) * 100,
    gdelt_index = gdelt_articles / first(gdelt_articles) * 100
  ) %>%
  ungroup()

p13 <- ggplot(regional_indexed, aes(x = year, y = ratio_index, color = region)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "gray50") +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "GDELT/ACLED Ratio Change by Region (Indexed to Start Year = 100)",
    subtitle = "All regions show declining ratios, suggesting global pattern not just Africa",
    x = "Year",
    y = "Ratio Index (Start Year = 100)",
    color = "Region"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/regional_ratio_indexed.png", p13, width = 12, height = 6, dpi = 150)
cat("Saved: 04_outputs/charts/regional_ratio_indexed.png\n")

# --- Summary: Ratio decline by region ---
cat("\n--- REGIONAL RATIO CHANGE SUMMARY ---\n")
regional_change <- all_regional %>%
  group_by(region) %>%
  summarise(
    start_year = min(year),
    end_year = max(year),
    start_ratio = first(ratio),
    end_ratio = last(ratio),
    ratio_change_pct = (end_ratio / start_ratio - 1) * 100,
    start_acled = first(acled_events),
    end_acled = last(acled_events),
    acled_change_pct = (end_acled / start_acled - 1) * 100,
    start_gdelt = first(gdelt_articles),
    end_gdelt = last(gdelt_articles),
    gdelt_change_pct = (end_gdelt / start_gdelt - 1) * 100,
    .groups = "drop"
  ) %>%
  arrange(start_year)

print(regional_change %>%
        select(region, start_year, start_ratio, end_ratio, ratio_change_pct,
               acled_change_pct, gdelt_change_pct))

# =============================================================================
# PART 9: POST-2022 ANALYSIS - Truly Global ACLED Coverage
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 9: POST-2022 ANALYSIS - Truly Global Coverage Period\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("From 2022, ACLED has global coverage. Is this period more consistent?\n\n")

# --- 2022-2024 only analysis ---
post_2022 <- matched %>%
  filter(year >= 2022)

cat("Post-2022 data coverage:\n")
cat("  Years: 2022-2024\n")
cat("  Total observations:", nrow(post_2022), "\n")
cat("  Countries:", n_distinct(post_2022$iso3c), "\n\n")

# Yearly summary for post-2022
post_2022_yearly <- post_2022 %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    ratio = gdelt_articles / acled_events,
    .groups = "drop"
  )

cat("Post-2022 yearly summary:\n")
print(post_2022_yearly)

# Compare CV (stability) between periods
pre_2022_cv <- matched %>%
  filter(year < 2022) %>%
  group_by(year) %>%
  summarise(ratio = sum(conflict_articles) / sum(event_count), .groups = "drop") %>%
  summarise(cv = sd(ratio) / mean(ratio)) %>%
  pull(cv)

post_2022_cv <- post_2022_yearly %>%
  summarise(cv = sd(ratio) / mean(ratio)) %>%
  pull(cv)

cat("\nRatio stability comparison (CV = lower is more stable):\n")
cat("  Pre-2022 (2015-2021) CV:", round(pre_2022_cv, 3), "\n")
cat("  Post-2022 (2022-2024) CV:", round(post_2022_cv, 3), "\n")

if (post_2022_cv < pre_2022_cv) {
  cat("  → Post-2022 period is MORE STABLE (", round((1 - post_2022_cv/pre_2022_cv) * 100, 1),
      "% lower CV)\n", sep = "")
} else {
  cat("  → Post-2022 period is LESS STABLE (", round((post_2022_cv/pre_2022_cv - 1) * 100, 1),
      "% higher CV)\n", sep = "")
}

# --- Monthly consistency in post-2022 ---
post_2022_monthly <- matched %>%
  filter(year >= 2022) %>%
  mutate(year_month = paste(year, sprintf("%02d", month), sep = "-")) %>%
  group_by(year_month, year, month) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    ratio = gdelt_articles / acled_events,
    .groups = "drop"
  )

cat("\nPost-2022 monthly ratio statistics:\n")
cat("  Mean ratio:", round(mean(post_2022_monthly$ratio), 1), "\n")
cat("  Median ratio:", round(median(post_2022_monthly$ratio), 1), "\n")
cat("  SD:", round(sd(post_2022_monthly$ratio), 1), "\n")
cat("  Range:", round(min(post_2022_monthly$ratio), 1), "-",
    round(max(post_2022_monthly$ratio), 1), "\n")

# --- Regional breakdown for post-2022 ---
cat("\n--- Post-2022 Regional Breakdown ---\n")
post_2022_by_region <- post_2022 %>%
  filter(!is.na(continent)) %>%
  group_by(continent) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    ratio = gdelt_articles / acled_events,
    pct_of_total_events = acled_events / sum(post_2022$event_count, na.rm = TRUE) * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(acled_events))

print(post_2022_by_region)

# =============================================================================
# PART 10: DATA SLICING APPROACHES - Caveats Investigation
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 10: DATA SLICING APPROACHES\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("Different ways to slice the data to understand caveats:\n\n")

# --- Slice 1: By conflict intensity (high vs low event countries) ---
cat("=== SLICE 1: By Conflict Intensity ===\n")

# Define high vs low conflict countries based on median events
country_totals <- matched %>%
  group_by(iso3c, country) %>%
  summarise(total_events = sum(event_count, na.rm = TRUE), .groups = "drop")

median_events <- median(country_totals$total_events)

high_conflict_countries <- country_totals %>%
  filter(total_events >= median_events) %>%
  pull(iso3c)

intensity_comparison <- matched %>%
  mutate(intensity = ifelse(iso3c %in% high_conflict_countries, "High Conflict", "Low Conflict")) %>%
  group_by(year, intensity) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    ratio = gdelt_articles / acled_events,
    .groups = "drop"
  )

cat("High conflict = countries with >= ", median_events, " total events (n=",
    length(high_conflict_countries), ")\n", sep = "")
cat("Low conflict = countries with < ", median_events, " total events\n\n", sep = "")

intensity_wide <- intensity_comparison %>%
  select(year, intensity, ratio) %>%
  pivot_wider(names_from = intensity, values_from = ratio)
print(intensity_wide)

# --- Slice 2: By data quality (countries with consistent coverage) ---
cat("\n=== SLICE 2: By Data Quality (Consistent Coverage) ===\n")

# Countries with data in ALL years (2015-2024)
years_present <- matched %>%
  group_by(iso3c) %>%
  summarise(n_years = n_distinct(year), .groups = "drop")

consistent_countries <- years_present %>%
  filter(n_years == 10) %>%
  pull(iso3c)

cat("Countries with data in all 10 years:", length(consistent_countries), "\n")
cat("Sample:", paste(head(consistent_countries, 10), collapse = ", "), "...\n\n")

consistent_only <- matched %>%
  filter(iso3c %in% consistent_countries) %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    ratio = gdelt_articles / acled_events,
    .groups = "drop"
  )

cat("Consistent countries only (present all 10 years):\n")
print(consistent_only)

# --- Slice 3: By event type ---
cat("\n=== SLICE 3: By Event Type (from original ACLED data) ===\n")

# Read the joined data to get event type breakdown
acled_monthly <- read_csv("02_data/processed/GPI2026/acled_monthly_deaths.csv", show_col_types = FALSE)

event_type_trends <- acled_monthly %>%
  group_by(year) %>%
  summarise(
    battles = sum(battles_count, na.rm = TRUE),
    violence_civilians = sum(violence_civilians_count, na.rm = TRUE),
    explosions = sum(explosions_count, na.rm = TRUE),
    total = sum(event_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    pct_battles = battles / total * 100,
    pct_violence = violence_civilians / total * 100,
    pct_explosions = explosions / total * 100
  )

cat("ACLED event type composition over time:\n")
print(event_type_trends %>% select(year, battles, violence_civilians, explosions, total))

cat("\nEvent type percentages:\n")
print(event_type_trends %>% select(year, pct_battles, pct_violence, pct_explosions))

# --- Slice 4: By GDELT source diversity ---
cat("\n=== SLICE 4: By GDELT Source Diversity ===\n")

# Read GDELT data to check source diversity
gdelt_monthly <- read_csv("02_data/processed/GPI2026/gdelt_country_month.csv", show_col_types = FALSE)

source_trends <- gdelt_monthly %>%
  group_by(year) %>%
  summarise(
    total_articles = sum(total_articles, na.rm = TRUE),
    total_sources = sum(unique_sources, na.rm = TRUE),
    articles_per_source = total_articles / total_sources,
    .groups = "drop"
  )

cat("GDELT source diversity over time:\n")
print(source_trends)

# --- Slice 5: Excluding major global events ---
cat("\n=== SLICE 5: Excluding Major Global Events ===\n")
cat("Major events that may skew coverage:\n")
cat("- Syria civil war (ongoing)\n")
cat("- Yemen conflict (2015+)\n")
cat("- Ukraine conflict (2022+)\n")
cat("- Israel-Gaza (2023-2024)\n\n")

major_event_countries <- c("SYR", "YEM", "UKR", "ISR", "PSE")

excluding_major <- matched %>%
  filter(!iso3c %in% major_event_countries) %>%
  group_by(year) %>%
  summarise(
    n_countries = n_distinct(iso3c),
    acled_events = sum(event_count, na.rm = TRUE),
    gdelt_articles = sum(conflict_articles, na.rm = TRUE),
    ratio = gdelt_articles / acled_events,
    .groups = "drop"
  )

cat("Excluding SYR, YEM, UKR, ISR, PSE:\n")
print(excluding_major)

# Compare with full data
cat("\nComparison - full data vs excluding major events:\n")
comparison_major <- global_all %>%
  select(year, full_ratio = ratio) %>%
  left_join(excluding_major %>% select(year, excl_ratio = ratio), by = "year") %>%
  mutate(difference = full_ratio - excl_ratio)
print(comparison_major)

# =============================================================================
# PART 11: SUMMARY OF SLICING APPROACHES
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("SUMMARY: DATA SLICING RECOMMENDATIONS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("1. REGIONAL ANALYSIS:\n")
cat("   - All regions show declining GDELT/ACLED ratios\n")
cat("   - Africa (longest coverage) shows steepest decline\n")
cat("   - This is a GLOBAL pattern, not just regional expansion artifact\n\n")

cat("2. POST-2022 (TRULY GLOBAL) PERIOD:\n")
cat("   - 3 years of consistent global coverage\n")
cat("   - Ratio continues declining even with stable coverage\n")
cat("   - CV comparison shows if this period is more stable\n\n")

cat("3. RECOMMENDED SLICES FOR PUBLICATION:\n")
cat("   a) Consistent countries only (present all 10 years)\n")
cat("   b) Post-2022 global period\n")
cat("   c) Excluding major global conflicts (Syria, Yemen, Ukraine, Israel)\n")
cat("   d) High vs low conflict intensity countries\n\n")

cat("4. KEY CAVEATS TO DOCUMENT:\n")
cat("   - ACLED coverage expansion (denominator growing)\n")
cat("   - GDELT 2.0 launched Feb 2015 (Jan 2015 incomplete)\n")
cat("   - Major events (Ukraine, Gaza) may dominate coverage\n")
cat("   - Event type composition changes over time\n")
cat("   - Media landscape changes (digital sources, paywalls)\n\n")

# Save regional analysis
write_csv(all_regional, "02_data/processed/GPI2026/coverage_by_region.csv")
write_csv(regional_change, "02_data/processed/GPI2026/regional_ratio_change.csv")
write_csv(post_2022_yearly, "02_data/processed/GPI2026/coverage_post_2022.csv")

cat("Additional output files saved:\n")
cat("- coverage_by_region.csv\n")
cat("- regional_ratio_change.csv\n")
cat("- coverage_post_2022.csv\n")