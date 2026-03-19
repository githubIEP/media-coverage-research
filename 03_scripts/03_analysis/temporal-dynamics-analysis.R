# Temporal Dynamics Analysis (Phase 3)
# Analyzes attention decay, lead-lag relationships, and phase-specific coverage
# for focal conflicts identified by total fatalities

library(tidyverse)
library(scales)

# Check optional packages
has_lmtest <- require(lmtest, quietly = TRUE)
if (!has_lmtest) cat("Note: lmtest not installed - Granger causality tests will be skipped\n")

# Helper function: rolling mean (base R, no zoo dependency)
rollmean_simple <- function(x, k = 3) {
  n <- length(x)
  result <- rep(NA_real_, n)
  half_k <- floor(k / 2)
  for (i in (half_k + 1):(n - half_k)) {
    result[i] <- mean(x[(i - half_k):(i + half_k)], na.rm = TRUE)
  }
  return(result)
}

# Ensure output directories exist
if (!dir.exists("04_outputs/charts")) dir.create("04_outputs/charts", recursive = TRUE)
if (!dir.exists("04_outputs/tables")) dir.create("04_outputs/tables", recursive = TRUE)

cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PHASE 3: TEMPORAL DYNAMICS ANALYSIS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# =============================================================================
# CONFIGURATION
# =============================================================================

# Focal conflict selection
N_FOCAL_CONFLICTS <- 20           # Number of top conflicts to analyze
FATALITY_THRESHOLD <- 10          # Minimum monthly fatalities for "active" window
MIN_ACTIVE_MONTHS <- 6            # Minimum months to qualify as focal conflict

# Attention decay parameters
POST_PEAK_MONTHS <- 12            # Months to track after peak

# Lead-lag parameters
MAX_LAG <- 6                      # CCF lags from -6 to +6 months

# =============================================================================
# PART 1: LOAD DATA AND SELECT FOCAL CONFLICTS
# =============================================================================
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 3.1: SELECT FOCAL CONFLICTS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Load monthly panel data
panel_month <- readRDS("02_data/processed/GPI2026/panel_country_month.rds")

cat("Loaded panel_country_month.rds:", nrow(panel_month), "rows\n")
cat("Countries:", n_distinct(panel_month$iso3c), "\n")
cat("Date range:", min(panel_month$year), "-", max(panel_month$year), "\n\n")

# --- Identify top conflicts by total fatalities ---
cat("--- Ranking conflicts by total fatalities ---\n\n")

conflict_totals <- panel_month %>%
  group_by(iso3c, country) %>%
  summarise(
    total_deaths = sum(deaths, na.rm = TRUE),
    total_articles = sum(conflict_articles, na.rm = TRUE),
    total_events = sum(event_count, na.rm = TRUE),
    n_months = n(),
    first_month = min(paste0(year, "-", sprintf("%02d", month))),
    last_month = max(paste0(year, "-", sprintf("%02d", month))),
    continent = first(continent),
    .groups = "drop"
  ) %>%
  arrange(desc(total_deaths))

cat("Top 25 conflicts by total fatalities (2015-2024):\n")
print(head(conflict_totals %>%
             select(iso3c, country, total_deaths, total_articles, continent), 25))

# --- Define active conflict window ---
cat("\n--- Defining active conflict windows (threshold:", FATALITY_THRESHOLD, "deaths/month) ---\n\n")

# For each country, find first and last month exceeding threshold
active_windows <- panel_month %>%
  filter(deaths >= FATALITY_THRESHOLD) %>%
  group_by(iso3c, country) %>%
  summarise(
    active_start = min(paste0(year, "-", sprintf("%02d", month))),
    active_end = max(paste0(year, "-", sprintf("%02d", month))),
    active_months = n(),
    deaths_in_active = sum(deaths, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(active_months >= MIN_ACTIVE_MONTHS) %>%
  arrange(desc(deaths_in_active))

cat("Conflicts with >=", MIN_ACTIVE_MONTHS, "active months:\n")
print(head(active_windows, 25))

# --- Select focal conflicts ---
# Criteria: top N by total deaths AND at least MIN_ACTIVE_MONTHS active months
focal_conflicts <- conflict_totals %>%
  inner_join(active_windows %>% select(iso3c, active_start, active_end, active_months),
             by = "iso3c") %>%
  head(N_FOCAL_CONFLICTS)

cat("\n--- FOCAL CONFLICTS (n=", nrow(focal_conflicts), ") ---\n\n")
print(focal_conflicts %>%
        select(iso3c, country, total_deaths, active_months, active_start, active_end, continent))

# Regional distribution
cat("\nFocal conflicts by continent:\n")
print(focal_conflicts %>% count(continent, sort = TRUE))

# --- Create individual monthly time series ---
cat("\n--- Creating monthly time series for focal conflicts ---\n\n")

focal_monthly <- panel_month %>%
  filter(iso3c %in% focal_conflicts$iso3c) %>%
  arrange(iso3c, year, month) %>%
  # Add sequential month index for time series
  mutate(
    date_num = (year - 2015) * 12 + month,
    year_month = paste0(year, "-", sprintf("%02d", month))
  )

# Z-score for comparability across conflicts
focal_monthly <- focal_monthly %>%
  group_by(iso3c) %>%
  mutate(
    deaths_z = (deaths - mean(deaths, na.rm = TRUE)) / sd(deaths, na.rm = TRUE),
    articles_z = (conflict_articles - mean(conflict_articles, na.rm = TRUE)) /
                  sd(conflict_articles, na.rm = TRUE),
    # Handle case where SD is 0 or NA
    deaths_z = ifelse(is.finite(deaths_z), deaths_z, 0),
    articles_z = ifelse(is.finite(articles_z), articles_z, 0)
  ) %>%
  ungroup()

cat("Focal monthly time series created:\n")
cat("  Rows:", nrow(focal_monthly), "\n")
cat("  Conflicts:", n_distinct(focal_monthly$iso3c), "\n")
cat("  Months per conflict:", focal_monthly %>% count(iso3c) %>% pull(n) %>% mean() %>% round(1), "(avg)\n")

# Save focal conflicts list
write_csv(focal_conflicts, "02_data/processed/GPI2026/focal_conflicts.csv")
cat("\nSaved: focal_conflicts.csv\n")

# =============================================================================
# PART 2: ATTENTION DECAY CURVES
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 3.2: ATTENTION DECAY CURVES\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Identify month of peak coverage per conflict ---
peak_months <- focal_monthly %>%
  group_by(iso3c, country) %>%
  slice_max(conflict_articles, n = 1, with_ties = FALSE) %>%
  select(iso3c, country, peak_year = year, peak_month = month,
         peak_articles = conflict_articles, peak_deaths = deaths) %>%
  ungroup()

cat("Peak coverage months:\n")
print(peak_months %>%
        mutate(peak_date = paste0(peak_year, "-", sprintf("%02d", peak_month))) %>%
        select(iso3c, country, peak_date, peak_articles, peak_deaths))

# --- Create post-peak trajectories ---
# Index each conflict's peak to 100 and track subsequent months

decay_data <- focal_monthly %>%
  left_join(peak_months %>% select(iso3c, peak_year, peak_month, peak_articles),
            by = "iso3c") %>%
  mutate(
    months_from_peak = (year - peak_year) * 12 + (month - peak_month)
  ) %>%
  # Keep peak month and POST_PEAK_MONTHS months after
  filter(months_from_peak >= 0 & months_from_peak <= POST_PEAK_MONTHS) %>%
  mutate(
    # Index to peak = 100
    articles_indexed = (conflict_articles / peak_articles) * 100,
    articles_indexed = ifelse(is.finite(articles_indexed), articles_indexed, 0)
  )

cat("\nPost-peak data points:", nrow(decay_data), "\n")

# --- Calculate median decay trajectory ---
decay_median <- decay_data %>%
  group_by(months_from_peak) %>%
  summarise(
    n_conflicts = n(),
    median_indexed = median(articles_indexed, na.rm = TRUE),
    mean_indexed = mean(articles_indexed, na.rm = TRUE),
    q25 = quantile(articles_indexed, 0.25, na.rm = TRUE),
    q75 = quantile(articles_indexed, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

cat("\nMedian decay trajectory:\n")
print(decay_median)

# --- Compute attention half-life ---
# Half-life = months to drop to 50% of peak

half_life <- decay_data %>%
  group_by(iso3c, country) %>%
  arrange(months_from_peak) %>%
  mutate(
    below_50 = articles_indexed < 50
  ) %>%
  summarise(
    # First month where coverage drops below 50%
    half_life_month = ifelse(any(below_50),
                              min(months_from_peak[below_50], na.rm = TRUE),
                              NA_real_),
    # Did it ever recover above 50% after dropping?
    recovered = any(articles_indexed[months_from_peak > 0] >= 50, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(focal_conflicts %>% select(iso3c, continent, total_deaths), by = "iso3c")

cat("\nAttention half-life (months to 50% of peak):\n")
print(half_life %>% arrange(half_life_month))

cat("\nHalf-life summary statistics:\n")
cat("  Median:", median(half_life$half_life_month, na.rm = TRUE), "months\n")
cat("  IQR:", IQR(half_life$half_life_month, na.rm = TRUE), "months\n")
cat("  Range:", min(half_life$half_life_month, na.rm = TRUE), "-",
    max(half_life$half_life_month, na.rm = TRUE), "months\n")
cat("  Conflicts never dropping to 50%:", sum(is.na(half_life$half_life_month)), "\n")

# --- Half-life by region ---
cat("\nHalf-life by continent:\n")
half_life_by_region <- half_life %>%
  filter(!is.na(half_life_month)) %>%
  group_by(continent) %>%
  summarise(
    n = n(),
    median_half_life = median(half_life_month, na.rm = TRUE),
    mean_half_life = mean(half_life_month, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(median_half_life)
print(half_life_by_region)

# --- Add Western involvement flag for comparison ---
western_countries <- c("USA", "GBR", "FRA", "DEU", "CAN", "AUS", "ISR", "UKR", "RUS")
half_life <- half_life %>%
  mutate(western_involved = iso3c %in% western_countries)

cat("\nHalf-life by Western involvement:\n")
half_life %>%
  filter(!is.na(half_life_month)) %>%
  group_by(western_involved) %>%
  summarise(
    n = n(),
    median_half_life = median(half_life_month),
    mean_half_life = mean(half_life_month),
    .groups = "drop"
  ) %>%
  print()

# --- Plot: Attention Decay Curves ---
p_decay <- ggplot() +
  # Individual conflict trajectories (thin lines)
  geom_line(data = decay_data,
            aes(x = months_from_peak, y = articles_indexed, group = iso3c, color = continent),
            alpha = 0.4, linewidth = 0.5) +
  # Median trajectory (bold black line)
  geom_line(data = decay_median,
            aes(x = months_from_peak, y = median_indexed),
            color = "black", linewidth = 1.5) +
  # IQR ribbon
  geom_ribbon(data = decay_median,
              aes(x = months_from_peak, ymin = q25, ymax = q75),
              alpha = 0.2, fill = "gray50") +
  # 50% reference line
  geom_hline(yintercept = 50, linetype = "dashed", color = "red", linewidth = 0.8) +
  annotate("text", x = POST_PEAK_MONTHS, y = 52, label = "50% (half-life)",
           hjust = 1, color = "red", size = 3) +
  scale_color_brewer(palette = "Set1") +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25)) +
  labs(
    title = "Attention Decay Curves: Post-Peak Coverage Trajectories",
    subtitle = paste0("N=", n_distinct(decay_data$iso3c), " focal conflicts. ",
                      "Bold line = median. Shaded = IQR. Red dashed = 50% threshold."),
    x = "Months from Peak Coverage",
    y = "Coverage (Peak = 100)",
    color = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/attention_decay_curves.png", p_decay, width = 12, height = 8, dpi = 150)
ggsave("04_outputs/charts/attention_decay_curves.pdf", p_decay, width = 12, height = 8)
cat("\nSaved: attention_decay_curves.png/.pdf\n")

# --- Plot: Decay by Region ---
p_decay_region <- decay_data %>%
  group_by(continent, months_from_peak) %>%
  summarise(median_indexed = median(articles_indexed, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = months_from_peak, y = median_indexed, color = continent)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "gray50") +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "Attention Decay by Continent",
    subtitle = "Median post-peak coverage trajectory",
    x = "Months from Peak Coverage",
    y = "Coverage (Peak = 100)",
    color = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/attention_decay_by_region.png", p_decay_region, width = 10, height = 6, dpi = 150)
ggsave("04_outputs/charts/attention_decay_by_region.pdf", p_decay_region, width = 10, height = 6)
cat("Saved: attention_decay_by_region.png/.pdf\n")

# --- Plot: Half-life distribution ---
p_halflife <- half_life %>%
  filter(!is.na(half_life_month)) %>%
  ggplot(aes(x = half_life_month, fill = continent)) +
  geom_histogram(binwidth = 1, color = "white", alpha = 0.7) +
  geom_vline(xintercept = median(half_life$half_life_month, na.rm = TRUE),
             linetype = "dashed", color = "black", linewidth = 1) +
  scale_fill_brewer(palette = "Set1") +
  labs(
    title = "Distribution of Attention Half-Lives",
    subtitle = paste0("Median = ", median(half_life$half_life_month, na.rm = TRUE),
                      " months. Dashed line = median."),
    x = "Half-Life (Months to 50% of Peak Coverage)",
    y = "Number of Conflicts",
    fill = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/half_life_distribution.png", p_halflife, width = 10, height = 6, dpi = 150)
ggsave("04_outputs/charts/half_life_distribution.pdf", p_halflife, width = 10, height = 6)
cat("Saved: half_life_distribution.png/.pdf\n")

# Save half-life data
write_csv(half_life, "02_data/processed/GPI2026/attention_half_life.csv")
cat("Saved: attention_half_life.csv\n")

# =============================================================================
# PART 3: LEAD-LAG ANALYSIS
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 3.3: LEAD-LAG ANALYSIS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Compute CCF for each focal conflict ---
cat("--- Computing Cross-Correlation Functions (lags -", MAX_LAG, " to +", MAX_LAG, ") ---\n\n")

# Function to compute CCF and return optimal lag
compute_ccf <- function(df) {
  # Ensure enough observations
  if (nrow(df) < 12) return(NULL)

  # Remove NA values
  df_clean <- df %>% filter(!is.na(deaths) & !is.na(conflict_articles))
  if (nrow(df_clean) < 12) return(NULL)

  # Compute CCF
  ccf_result <- ccf(df_clean$deaths, df_clean$conflict_articles,
                    lag.max = MAX_LAG, plot = FALSE)

  # Extract results
  ccf_df <- data.frame(
    lag = ccf_result$lag[,1,1],
    ccf = ccf_result$acf[,1,1]
  )

  # Find optimal lag (highest absolute correlation)
  optimal <- ccf_df %>% slice_max(abs(ccf), n = 1)

  return(list(
    ccf_values = ccf_df,
    optimal_lag = optimal$lag,
    optimal_ccf = optimal$ccf
  ))
}

# Apply to each conflict
ccf_results <- focal_monthly %>%
  group_by(iso3c, country) %>%
  group_split() %>%
  map(function(df) {
    result <- compute_ccf(df)
    if (is.null(result)) return(NULL)

    tibble(
      iso3c = first(df$iso3c),
      country = first(df$country),
      optimal_lag = result$optimal_lag,
      optimal_ccf = result$optimal_ccf
    )
  }) %>%
  compact() %>%
  bind_rows() %>%
  left_join(focal_conflicts %>% select(iso3c, continent, total_deaths), by = "iso3c")

cat("CCF results for", nrow(ccf_results), "conflicts:\n")
print(ccf_results %>% arrange(optimal_lag))

# --- Summarise lead-lag patterns ---
cat("\n--- Lead-Lag Summary ---\n\n")

lead_lag_summary <- ccf_results %>%
  mutate(
    relationship = case_when(
      optimal_lag < 0 ~ "Coverage LEADS intensity",
      optimal_lag == 0 ~ "Simultaneous",
      optimal_lag > 0 ~ "Coverage LAGS intensity"
    )
  ) %>%
  count(relationship) %>%
  mutate(pct = n / sum(n) * 100)

cat("Proportion of conflicts by lead-lag relationship:\n")
print(lead_lag_summary)

# --- Plot: Optimal lag distribution ---
p_lag_hist <- ccf_results %>%
  ggplot(aes(x = optimal_lag, fill = continent)) +
  geom_histogram(binwidth = 1, color = "white", alpha = 0.7) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black", linewidth = 1) +
  scale_fill_brewer(palette = "Set1") +
  scale_x_continuous(breaks = seq(-MAX_LAG, MAX_LAG, 1)) +
  labs(
    title = "Distribution of Optimal Lags (Coverage vs Fatalities)",
    subtitle = paste0("Negative = coverage leads; Positive = coverage lags. N=", nrow(ccf_results)),
    x = "Optimal Lag (Months)",
    y = "Number of Conflicts",
    fill = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/lead_lag_distribution.png", p_lag_hist, width = 10, height = 6, dpi = 150)
ggsave("04_outputs/charts/lead_lag_distribution.pdf", p_lag_hist, width = 10, height = 6)
cat("\nSaved: lead_lag_distribution.png/.pdf\n")

# --- Plot: Lead-lag summary bar chart ---
p_lead_lag_bar <- lead_lag_summary %>%
  mutate(relationship = factor(relationship,
                                levels = c("Coverage LEADS intensity",
                                          "Simultaneous",
                                          "Coverage LAGS intensity"))) %>%
  ggplot(aes(x = relationship, y = pct, fill = relationship)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct, 1), "%\n(n=", n, ")")),
            vjust = -0.3, size = 4) +
  scale_fill_manual(values = c("Coverage LEADS intensity" = "#E41A1C",
                                "Simultaneous" = "#4DAF4A",
                                "Coverage LAGS intensity" = "#377EB8")) +
  scale_y_continuous(limits = c(0, max(lead_lag_summary$pct) * 1.2)) +
  labs(
    title = "Lead-Lag Relationship Between Coverage and Fatalities",
    subtitle = "Based on optimal CCF lag for each focal conflict",
    x = "",
    y = "Percentage of Conflicts",
    fill = ""
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("04_outputs/charts/lead_lag_summary.png", p_lead_lag_bar, width = 8, height = 6, dpi = 150)
ggsave("04_outputs/charts/lead_lag_summary.pdf", p_lead_lag_bar, width = 8, height = 6)
cat("Saved: lead_lag_summary.png/.pdf\n")

# --- Optional: Granger Causality Tests ---
if (has_lmtest) {
  cat("\n--- Granger Causality Tests (Appendix) ---\n\n")

  granger_results <- focal_monthly %>%
    group_by(iso3c, country) %>%
    group_split() %>%
    map(function(df) {
      # Need enough observations and no NA
      df_clean <- df %>%
        filter(!is.na(deaths) & !is.na(conflict_articles)) %>%
        arrange(year, month)

      if (nrow(df_clean) < 20) return(NULL)

      # Granger test: do deaths Granger-cause coverage?
      tryCatch({
        gc_deaths_to_coverage <- grangertest(conflict_articles ~ deaths, order = 3, data = df_clean)
        gc_coverage_to_deaths <- grangertest(deaths ~ conflict_articles, order = 3, data = df_clean)

        tibble(
          iso3c = first(df$iso3c),
          country = first(df$country),
          deaths_causes_coverage_p = gc_deaths_to_coverage$`Pr(>F)`[2],
          coverage_causes_deaths_p = gc_coverage_to_deaths$`Pr(>F)`[2]
        )
      }, error = function(e) NULL)
    }) %>%
    compact() %>%
    bind_rows()

  if (nrow(granger_results) > 0) {
    granger_results <- granger_results %>%
      mutate(
        deaths_causes_coverage = deaths_causes_coverage_p < 0.05,
        coverage_causes_deaths = coverage_causes_deaths_p < 0.05,
        bidirectional = deaths_causes_coverage & coverage_causes_deaths
      )

    cat("Granger causality summary (p < 0.05):\n")
    cat("  Deaths Granger-causes coverage:", sum(granger_results$deaths_causes_coverage),
        "/", nrow(granger_results), "\n")
    cat("  Coverage Granger-causes deaths:", sum(granger_results$coverage_causes_deaths),
        "/", nrow(granger_results), "\n")
    cat("  Bidirectional:", sum(granger_results$bidirectional),
        "/", nrow(granger_results), "\n")

    write_csv(granger_results, "02_data/processed/GPI2026/granger_causality_results.csv")
    cat("\nSaved: granger_causality_results.csv\n")
  }
} else {
  cat("Skipping Granger causality tests (lmtest not installed)\n")
}

# Save CCF results
write_csv(ccf_results, "02_data/processed/GPI2026/ccf_results.csv")
cat("Saved: ccf_results.csv\n")

# =============================================================================
# PART 4: PHASE-SPECIFIC COVERAGE
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 3.4: PHASE-SPECIFIC COVERAGE\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Classify each month by conflict phase ---
cat("--- Classifying conflict phases ---\n\n")

# Phase definitions based on fatality trajectory:
# - Onset: First months with fatalities > threshold (entry into conflict)
# - Escalation: Fatalities increasing toward peak
# - Peak: Within 90% of maximum fatalities
# - Sustained: High but not peak-level fatalities after peak
# - De-escalation: Declining fatalities after peak

phase_data <- focal_monthly %>%
  group_by(iso3c) %>%
  arrange(year, month) %>%
  mutate(
    # Rolling averages for smoothing (base R implementation)
    deaths_ma3 = rollmean_simple(deaths, k = 3),
    deaths_ma3 = ifelse(is.na(deaths_ma3), deaths, deaths_ma3),

    # Find peak month
    max_deaths = max(deaths, na.rm = TRUE),
    is_peak_month = deaths == max_deaths,
    peak_idx = which.max(deaths),
    current_idx = row_number(),

    # Relative position in conflict timeline
    pct_of_timeline = current_idx / n(),

    # Change from previous month
    deaths_change = deaths - lag(deaths, default = 0),
    deaths_pct_change = (deaths - lag(deaths, default = first(deaths))) / (lag(deaths, default = 1) + 1) * 100,

    # Phase classification
    conflict_phase = case_when(
      # Peak: within 90% of max fatalities
      deaths >= 0.9 * max_deaths & max_deaths > 0 ~ "Peak",

      # Onset: first 10% of timeline with fatalities
      pct_of_timeline <= 0.1 & deaths >= FATALITY_THRESHOLD ~ "Onset",

      # Before peak
      current_idx < peak_idx ~ case_when(
        deaths_change > 0 ~ "Escalation",
        TRUE ~ "Sustained (Pre-Peak)"
      ),

      # After peak
      current_idx > peak_idx ~ case_when(
        deaths_change < 0 ~ "De-escalation",
        TRUE ~ "Sustained (Post-Peak)"
      ),

      # Default
      TRUE ~ "Low Intensity"
    )
  ) %>%
  ungroup()

# Simplify phases for pooled analysis
phase_data <- phase_data %>%
  mutate(
    phase_simple = case_when(
      conflict_phase == "Onset" ~ "Onset",
      conflict_phase == "Escalation" ~ "Escalation",
      conflict_phase == "Peak" ~ "Peak",
      conflict_phase %in% c("Sustained (Pre-Peak)", "Sustained (Post-Peak)") ~ "Sustained",
      conflict_phase == "De-escalation" ~ "De-escalation",
      TRUE ~ "Low Intensity"
    ),
    phase_simple = factor(phase_simple,
                           levels = c("Onset", "Escalation", "Peak", "Sustained", "De-escalation", "Low Intensity"))
  )

cat("Phase classification distribution:\n")
print(phase_data %>% count(phase_simple, sort = TRUE))

# --- Compute average coverage ratio by phase ---
phase_coverage <- phase_data %>%
  filter(deaths > 0) %>%  # Only months with fatalities
  group_by(phase_simple) %>%
  summarise(
    n_months = n(),
    total_deaths = sum(deaths, na.rm = TRUE),
    total_articles = sum(conflict_articles, na.rm = TRUE),
    avg_deaths = mean(deaths, na.rm = TRUE),
    avg_articles = mean(conflict_articles, na.rm = TRUE),
    median_coverage_ratio = median(conflict_articles / deaths, na.rm = TRUE),
    mean_coverage_ratio = mean(conflict_articles / deaths, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(phase_simple)

cat("\nCoverage by conflict phase:\n")
print(phase_coverage)

# --- Plot: Phase-specific coverage ---
p_phase_bar <- phase_coverage %>%
  filter(phase_simple != "Low Intensity") %>%
  ggplot(aes(x = phase_simple, y = median_coverage_ratio, fill = phase_simple)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = round(median_coverage_ratio, 0)), vjust = -0.3, size = 4) +
  scale_fill_manual(values = c(
    "Onset" = "#FDB462",
    "Escalation" = "#FB8072",
    "Peak" = "#B3DE69",
    "Sustained" = "#80B1D3",
    "De-escalation" = "#BEBADA"
  )) +
  labs(
    title = "Median Coverage Ratio by Conflict Phase",
    subtitle = paste0("Pooled across ", n_distinct(phase_data$iso3c), " focal conflicts"),
    x = "Conflict Phase",
    y = "Median Articles per Death",
    fill = ""
  ) +
  theme_minimal() +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 15, hjust = 1))

ggsave("04_outputs/charts/phase_coverage_bar.png", p_phase_bar, width = 10, height = 6, dpi = 150)
ggsave("04_outputs/charts/phase_coverage_bar.pdf", p_phase_bar, width = 10, height = 6)
cat("\nSaved: phase_coverage_bar.png/.pdf\n")

# --- Plot: Phase coverage by continent ---
phase_by_region <- phase_data %>%
  filter(deaths > 0, phase_simple != "Low Intensity") %>%
  group_by(continent, phase_simple) %>%
  summarise(
    median_coverage_ratio = median(conflict_articles / deaths, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

p_phase_region <- phase_by_region %>%
  ggplot(aes(x = phase_simple, y = median_coverage_ratio, fill = continent)) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_brewer(palette = "Set1") +
  labs(
    title = "Coverage Ratio by Conflict Phase and Continent",
    subtitle = "Median articles per death",
    x = "Conflict Phase",
    y = "Median Coverage Ratio",
    fill = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 15, hjust = 1))

ggsave("04_outputs/charts/phase_coverage_by_region.png", p_phase_region, width = 12, height = 6, dpi = 150)
ggsave("04_outputs/charts/phase_coverage_by_region.pdf", p_phase_region, width = 12, height = 6)
cat("Saved: phase_coverage_by_region.png/.pdf\n")

# --- Plot: Phase trajectory over normalized time ---
# Normalize each conflict's timeline to 0-100%
phase_trajectory <- phase_data %>%
  filter(deaths > 0) %>%
  mutate(
    timeline_pct = ntile(pct_of_timeline, 10),  # Deciles
    coverage_ratio = conflict_articles / deaths
  ) %>%
  group_by(timeline_pct) %>%
  summarise(
    median_coverage = median(coverage_ratio, na.rm = TRUE),
    q25 = quantile(coverage_ratio, 0.25, na.rm = TRUE),
    q75 = quantile(coverage_ratio, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

p_trajectory <- ggplot(phase_trajectory, aes(x = timeline_pct * 10, y = median_coverage)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.2, fill = "steelblue") +
  geom_line(color = "steelblue", linewidth = 1.2) +
  geom_point(color = "steelblue", size = 3) +
  scale_x_continuous(breaks = seq(10, 100, 10)) +
  labs(
    title = "Coverage Trajectory Over Conflict Lifecycle",
    subtitle = "Normalized timeline (0% = start, 100% = end). Shaded = IQR.",
    x = "Conflict Timeline (%)",
    y = "Median Coverage Ratio (Articles/Death)"
  ) +
  theme_minimal()

ggsave("04_outputs/charts/phase_trajectory.png", p_trajectory, width = 10, height = 6, dpi = 150)
ggsave("04_outputs/charts/phase_trajectory.pdf", p_trajectory, width = 10, height = 6)
cat("Saved: phase_trajectory.png/.pdf\n")

# Save phase data
write_csv(phase_coverage, "02_data/processed/GPI2026/phase_coverage_summary.csv")
write_csv(phase_data %>% select(iso3c, country, year, month, deaths, conflict_articles,
                                  phase_simple, pct_of_timeline),
          "02_data/processed/GPI2026/focal_conflicts_with_phases.csv")
cat("Saved: phase_coverage_summary.csv, focal_conflicts_with_phases.csv\n")

# =============================================================================
# SUMMARY
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PHASE 3 SUMMARY: TEMPORAL DYNAMICS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

cat("3.1 FOCAL CONFLICTS:\n")
cat("  - Selected:", nrow(focal_conflicts), "conflicts by total fatalities\n")
cat("  - Criteria: Top", N_FOCAL_CONFLICTS, "with >=", MIN_ACTIVE_MONTHS,
    "months above", FATALITY_THRESHOLD, "deaths\n")
cat("  - Regional distribution:", paste(focal_conflicts %>% count(continent) %>%
                                          mutate(s = paste0(continent, " (", n, ")")) %>%
                                          pull(s), collapse = ", "), "\n\n")

cat("3.2 ATTENTION DECAY:\n")
cat("  - Median half-life:", median(half_life$half_life_month, na.rm = TRUE), "months\n")
cat("  - IQR:", IQR(half_life$half_life_month, na.rm = TRUE), "months\n")
cat("  - Range:", min(half_life$half_life_month, na.rm = TRUE), "-",
    max(half_life$half_life_month, na.rm = TRUE), "months\n\n")

cat("3.3 LEAD-LAG ANALYSIS:\n")
for (i in 1:nrow(lead_lag_summary)) {
  cat("  -", lead_lag_summary$relationship[i], ":",
      round(lead_lag_summary$pct[i], 1), "% (n=", lead_lag_summary$n[i], ")\n", sep = "")
}
cat("\n")

cat("3.4 PHASE-SPECIFIC COVERAGE:\n")
cat("  - Peak phases receive highest coverage ratio:",
    round(phase_coverage$median_coverage_ratio[phase_coverage$phase_simple == "Peak"], 0),
    "articles/death\n")
cat("  - De-escalation coverage:",
    round(phase_coverage$median_coverage_ratio[phase_coverage$phase_simple == "De-escalation"], 0),
    "articles/death\n\n")

cat("OUTPUT FILES:\n")
cat("  Data:\n")
cat("    - focal_conflicts.csv\n")
cat("    - attention_half_life.csv\n")
cat("    - ccf_results.csv\n")
if (has_lmtest) cat("    - granger_causality_results.csv\n")
cat("    - phase_coverage_summary.csv\n")
cat("    - focal_conflicts_with_phases.csv\n")
cat("  Charts:\n")
cat("    - attention_decay_curves.png/.pdf\n")
cat("    - attention_decay_by_region.png/.pdf\n")
cat("    - half_life_distribution.png/.pdf\n")
cat("    - lead_lag_distribution.png/.pdf\n")
cat("    - lead_lag_summary.png/.pdf\n")
cat("    - phase_coverage_bar.png/.pdf\n")
cat("    - phase_coverage_by_region.png/.pdf\n")
cat("    - phase_trajectory.png/.pdf\n")

cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("TEMPORAL DYNAMICS ANALYSIS COMPLETE\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
