# Coverage Gap Regression Analysis
# Advanced visualizations and regression models for coverage gap analysis
# Includes: scatterplots, regional comparisons, choropleth maps, OLS with clustered SEs

library(tidyverse)
library(scales)
library(broom)

# Check and load optional packages
has_ggrepel <- require(ggrepel, quietly = TRUE)
has_sf <- require(sf, quietly = TRUE)
has_rnaturalearth <- require(rnaturalearth, quietly = TRUE)
has_lme4 <- require(lme4, quietly = TRUE)
has_lmtest <- require(lmtest, quietly = TRUE)
has_sandwich <- require(sandwich, quietly = TRUE)

if (!has_ggrepel) cat("Note: ggrepel not installed - outlier labels will be skipped\n")
if (!has_sf || !has_rnaturalearth) cat("Note: sf/rnaturalearth not installed - choropleth map will be skipped\n")

# Ensure output directories exist
if (!dir.exists("04_outputs/charts")) dir.create("04_outputs/charts", recursive = TRUE)
if (!dir.exists("04_outputs/tables")) dir.create("04_outputs/tables", recursive = TRUE)

cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("COVERAGE GAP REGRESSION ANALYSIS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# =============================================================================
# PART 1: LOAD DATA
# =============================================================================
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 1: LOADING PANEL DATA\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

panel_year <- readRDS("02_data/processed/GPI2026/panel_country_year.rds")
panel_month <- readRDS("02_data/processed/GPI2026/panel_country_month.rds")

cat("Loaded panel_country_year.rds:", nrow(panel_year), "rows\n")
cat("Loaded panel_country_month.rds:", nrow(panel_month), "rows\n\n")

# Filter to observations with deaths > 0 for log-log regression
panel_year_pos <- panel_year %>%
  filter(deaths > 0, conflict_articles > 0)

cat("After filtering deaths > 0 & articles > 0:\n")
cat("  Yearly:", nrow(panel_year_pos), "observations\n")
cat("  Countries:", n_distinct(panel_year_pos$iso3c), "\n\n")

# =============================================================================
# PART 2: LOG-LOG REGRESSION FOR COVERAGE GAP
# =============================================================================
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 2: LOG-LOG REGRESSION (Coverage Gap Model)\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Baseline model: log(articles) ~ log(deaths)
model_baseline <- lm(log_articles ~ log_deaths, data = panel_year_pos)

cat("Baseline Model: log(articles) ~ log(deaths)\n")
print(summary(model_baseline))

# Extract residuals as coverage gap
panel_year_pos <- panel_year_pos %>%
  mutate(
    fitted_articles = fitted(model_baseline),
    residual = resid(model_baseline),
    coverage_gap = (residual - mean(residual)) / sd(residual)
  )

cat("\nCoverage Gap (standardized residual) distribution:\n")
cat("  Mean:", round(mean(panel_year_pos$coverage_gap), 3), "\n")
cat("  SD:", round(sd(panel_year_pos$coverage_gap), 3), "\n")
cat("  Range:", round(min(panel_year_pos$coverage_gap), 2), "to",
    round(max(panel_year_pos$coverage_gap), 2), "\n\n")

# =============================================================================
# PART 3: LOG-LOG SCATTERPLOT WITH REGIONAL COLORING
# =============================================================================
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 3: LOG-LOG SCATTERPLOT\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Identify outliers for labeling (top/bottom 5 by coverage gap)
top_outliers <- panel_year_pos %>%
  arrange(desc(coverage_gap)) %>%
  head(5) %>%
  mutate(label = paste0(iso3c, " ", year))

bottom_outliers <- panel_year_pos %>%
  arrange(coverage_gap) %>%
  head(5) %>%
  mutate(label = paste0(iso3c, " ", year))

outliers <- bind_rows(top_outliers, bottom_outliers)

# Create scatter plot
p1 <- ggplot(panel_year_pos, aes(x = log_deaths, y = log_articles, color = continent)) +
  geom_point(alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linewidth = 1, linetype = "dashed") +
  scale_color_brewer(palette = "Set1") +
  labs(
    title = "Log-Log Relationship: GDELT Articles vs ACLED Deaths",
    subtitle = paste0("Country-year observations (n=", nrow(panel_year_pos),
                      "). R² = ", round(summary(model_baseline)$r.squared, 3)),
    x = "Log(Deaths + 1)",
    y = "Log(Conflict Articles + 1)",
    color = "Continent"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# Add outlier labels if ggrepel available
if (has_ggrepel) {
  p1 <- p1 +
    geom_text_repel(
      data = outliers,
      aes(label = label),
      size = 3,
      max.overlaps = 15,
      show.legend = FALSE
    )
}

ggsave("04_outputs/charts/coverage_gap_scatter.png", p1, width = 12, height = 8, dpi = 150)
ggsave("04_outputs/charts/coverage_gap_scatter.pdf", p1, width = 12, height = 8)
cat("Saved: coverage_gap_scatter.png/.pdf\n")

# =============================================================================
# PART 4: REGIONAL COVERAGE RATIOS
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 4: REGIONAL COVERAGE ANALYSIS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Compute regional statistics
regional_stats <- panel_year_pos %>%
  filter(!is.na(continent)) %>%
  group_by(continent) %>%
  summarise(
    n_obs = n(),
    n_countries = n_distinct(iso3c),
    mean_coverage_ratio = mean(coverage_ratio, na.rm = TRUE),
    median_coverage_ratio = median(coverage_ratio, na.rm = TRUE),
    sd_coverage_ratio = sd(coverage_ratio, na.rm = TRUE),
    mean_coverage_gap = mean(coverage_gap, na.rm = TRUE),
    median_coverage_gap = median(coverage_gap, na.rm = TRUE),
    total_deaths = sum(deaths, na.rm = TRUE),
    total_articles = sum(conflict_articles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_coverage_gap))

cat("Regional Coverage Statistics:\n")
print(regional_stats)

# Dot/bar chart of regional coverage gap
p2 <- ggplot(regional_stats, aes(x = reorder(continent, mean_coverage_gap), y = mean_coverage_gap)) +
  geom_col(fill = "steelblue", alpha = 0.7) +
  geom_errorbar(
    aes(ymin = mean_coverage_gap - sd_coverage_ratio/sqrt(n_obs),
        ymax = mean_coverage_gap + sd_coverage_ratio/sqrt(n_obs)),
    width = 0.2
  ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  coord_flip() +
  labs(
    title = "Mean Coverage Gap by Continent",
    subtitle = "Positive = over-covered relative to deaths, Negative = under-covered",
    x = "",
    y = "Mean Coverage Gap (Standard Deviations)"
  ) +
  theme_minimal()

ggsave("04_outputs/charts/coverage_gap_by_continent.png", p2, width = 10, height = 6, dpi = 150)
ggsave("04_outputs/charts/coverage_gap_by_continent.pdf", p2, width = 10, height = 6)
cat("\nSaved: coverage_gap_by_continent.png/.pdf\n")

# Coverage ratio (articles per death) by region
p3 <- ggplot(regional_stats, aes(x = reorder(continent, median_coverage_ratio), y = median_coverage_ratio)) +
  geom_point(size = 5, color = "darkblue") +
  geom_segment(aes(xend = continent, y = 0, yend = median_coverage_ratio), color = "darkblue") +
  coord_flip() +
  labs(
    title = "Median Coverage Ratio by Continent",
    subtitle = "GDELT conflict articles per ACLED death",
    x = "",
    y = "Median Articles per Death"
  ) +
  theme_minimal()

ggsave("04_outputs/charts/coverage_ratio_by_continent.png", p3, width = 10, height = 6, dpi = 150)
ggsave("04_outputs/charts/coverage_ratio_by_continent.pdf", p3, width = 10, height = 6)
cat("Saved: coverage_ratio_by_continent.png/.pdf\n")

# =============================================================================
# PART 5: KRUSKAL-WALLIS TEST FOR REGIONAL DIFFERENCES
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 5: KRUSKAL-WALLIS TEST\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Non-parametric test for regional differences in coverage gap
kw_test <- kruskal.test(coverage_gap ~ continent, data = panel_year_pos %>% filter(!is.na(continent)))

cat("Kruskal-Wallis Test: Coverage Gap ~ Continent\n")
cat("  Chi-squared:", round(kw_test$statistic, 2), "\n")
cat("  df:", kw_test$parameter, "\n")
cat("  p-value:", format.pval(kw_test$p.value, digits = 3), "\n")

if (kw_test$p.value < 0.05) {
  cat("\n  → Significant regional differences in coverage gap (p < 0.05)\n")
} else {
  cat("\n  → No significant regional differences (p >= 0.05)\n")
}

# Pairwise Wilcoxon tests (post-hoc)
cat("\nPairwise Wilcoxon Tests (Bonferroni adjusted):\n")
pairwise_result <- pairwise.wilcox.test(
  panel_year_pos$coverage_gap[!is.na(panel_year_pos$continent)],
  panel_year_pos$continent[!is.na(panel_year_pos$continent)],
  p.adjust.method = "bonferroni"
)
print(pairwise_result)

# =============================================================================
# PART 6: WORLD CHOROPLETH MAP
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 6: WORLD CHOROPLETH MAP\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

if (has_sf && has_rnaturalearth) {
  # Get world map
  world <- ne_countries(scale = "medium", returnclass = "sf")

  # Compute country-level average coverage gap
  country_avg <- panel_year_pos %>%
    group_by(iso3c) %>%
    summarise(
      mean_coverage_gap = mean(coverage_gap, na.rm = TRUE),
      n_years = n(),
      .groups = "drop"
    )

  # Join to world map
  world_data <- world %>%
    left_join(country_avg, by = c("iso_a3" = "iso3c"))

  # Create choropleth
  p4 <- ggplot(world_data) +
    geom_sf(aes(fill = mean_coverage_gap), color = "white", size = 0.1) +
    scale_fill_gradient2(
      low = "#2166AC", mid = "white", high = "#B2182B",
      midpoint = 0,
      na.value = "gray90",
      name = "Coverage Gap",
      limits = c(-3, 3),
      oob = scales::squish
    ) +
    labs(
      title = "Global Coverage Gap: Over-Covered vs Under-Covered Countries",
      subtitle = "Average coverage gap (2015-2024). Red = over-covered, Blue = under-covered, Gray = no data"
    ) +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      legend.key.width = unit(2, "cm"),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank()
    )

  ggsave("04_outputs/charts/coverage_gap_world_map.png", p4, width = 14, height = 8, dpi = 150)
  ggsave("04_outputs/charts/coverage_gap_world_map.pdf", p4, width = 14, height = 8)
  cat("Saved: coverage_gap_world_map.png/.pdf\n")
} else {
  cat("Skipping choropleth map (sf/rnaturalearth not installed)\n")
}

# =============================================================================
# PART 7: OLS REGRESSION WITH PREDICTORS
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 7: OLS REGRESSION WITH PREDICTORS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Prepare data for regression (drop NAs)
reg_data <- panel_year_pos %>%
  filter(
    !is.na(log_gdp_pc),
    !is.na(log_population),
    !is.na(log_dist_dc),
    !is.na(continent),
    is.finite(log_gdp_pc),
    is.finite(log_population)
  )

cat("Regression sample:", nrow(reg_data), "observations\n")
cat("Countries:", n_distinct(reg_data$iso3c), "\n\n")

# Full model
model_full <- lm(
  coverage_gap ~ continent + log_gdp_pc + log_population +
    english_official + western_military + dominant_event_type +
    log_dist_dc + log_dist_brussels,
  data = reg_data
)

cat("=== FULL MODEL ===\n")
cat("coverage_gap ~ continent + log_gdp_pc + log_population + english_official +\n")
cat("               western_military + dominant_event_type + log_dist_dc + log_dist_brussels\n\n")
print(summary(model_full))

# Clustered standard errors by country
if (has_lmtest && has_sandwich) {
  cat("\n=== CLUSTERED STANDARD ERRORS (by country) ===\n")

  # Compute clustered SEs
  clustered_se <- vcovCL(model_full, cluster = reg_data$iso3c)
  model_clustered <- coeftest(model_full, vcov = clustered_se)

  print(model_clustered)
} else {
  cat("Note: lmtest/sandwich not installed - skipping clustered SEs\n")
  model_clustered <- NULL
}

# Mixed effects model with country random intercepts
if (has_lme4) {
  cat("\n=== MIXED EFFECTS MODEL (country random intercepts) ===\n")

  model_mixed <- lmer(
    coverage_gap ~ continent + log_gdp_pc + log_population +
      english_official + western_military + dominant_event_type +
      log_dist_dc + log_dist_brussels + (1 | iso3c),
    data = reg_data
  )

  print(summary(model_mixed))
} else {
  cat("Note: lme4 not installed - skipping mixed effects model\n")
  model_mixed <- NULL
}

# =============================================================================
# PART 8: COEFFICIENT PLOT
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 8: COEFFICIENT PLOT\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Tidy the model coefficients
coef_df <- tidy(model_full, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    term_clean = case_when(
      term == "continentAmericas" ~ "Americas (vs Africa)",
      term == "continentAsia" ~ "Asia (vs Africa)",
      term == "continentEurope" ~ "Europe (vs Africa)",
      term == "continentOceania" ~ "Oceania (vs Africa)",
      term == "log_gdp_pc" ~ "Log GDP per capita",
      term == "log_population" ~ "Log Population",
      term == "english_official" ~ "English Official Language",
      term == "western_military" ~ "NATO/Western Military Ally",
      term == "dominant_event_typeexplosions" ~ "Explosions (vs Battles)",
      term == "dominant_event_typeviolence_civilians" ~ "Violence vs Civilians (vs Battles)",
      term == "log_dist_dc" ~ "Log Distance to DC",
      term == "log_dist_brussels" ~ "Log Distance to Brussels",
      TRUE ~ term
    ),
    significant = p.value < 0.05
  )

# Coefficient plot
p5 <- ggplot(coef_df, aes(x = estimate, y = reorder(term_clean, estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high, color = significant), size = 0.7) +
  scale_color_manual(values = c("TRUE" = "darkblue", "FALSE" = "gray50"),
                      labels = c("TRUE" = "p < 0.05", "FALSE" = "p >= 0.05")) +
  labs(
    title = "Predictors of Coverage Gap",
    subtitle = "OLS coefficients with 95% confidence intervals",
    x = "Coefficient (Effect on Coverage Gap in SD)",
    y = "",
    color = "Significance"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave("04_outputs/charts/coefficient_plot.png", p5, width = 10, height = 8, dpi = 150)
ggsave("04_outputs/charts/coefficient_plot.pdf", p5, width = 10, height = 8)
cat("Saved: coefficient_plot.png/.pdf\n")

# =============================================================================
# PART 9: PLAIN LANGUAGE INTERPRETATION
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 9: PLAIN LANGUAGE INTERPRETATION\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Extract key coefficients
interpret_coef <- function(term_name, coef_df) {
  row <- coef_df %>% filter(term == term_name)
  if (nrow(row) == 0) return(NULL)

  est <- round(row$estimate, 2)
  sig <- ifelse(row$p.value < 0.05, "significant", "not significant")

  return(list(estimate = est, significant = sig, p = row$p.value))
}

cat("KEY FINDINGS:\n\n")

# English official language
eng <- interpret_coef("english_official", coef_df)
if (!is.null(eng)) {
  cat("1. ENGLISH OFFICIAL LANGUAGE:\n")
  if (eng$estimate > 0) {
    cat("   Countries with English as official language receive ", abs(eng$estimate),
        " SD more coverage than expected (", eng$significant, ", p=",
        round(eng$p, 3), ")\n\n", sep = "")
  } else {
    cat("   Countries with English as official language receive ", abs(eng$estimate),
        " SD less coverage than expected (", eng$significant, ")\n\n", sep = "")
  }
}

# Western military
west <- interpret_coef("western_military", coef_df)
if (!is.null(west)) {
  cat("2. NATO/WESTERN MILITARY ALLY:\n")
  if (west$estimate > 0) {
    cat("   NATO members and partners receive ", abs(west$estimate),
        " SD more coverage than expected (", west$significant, ", p=",
        round(west$p, 3), ")\n\n", sep = "")
  } else {
    cat("   NATO members and partners receive ", abs(west$estimate),
        " SD less coverage than expected (", west$significant, ")\n\n", sep = "")
  }
}

# GDP per capita
gdp <- interpret_coef("log_gdp_pc", coef_df)
if (!is.null(gdp)) {
  cat("3. GDP PER CAPITA:\n")
  cat("   A 1% increase in GDP per capita is associated with ", round(gdp$estimate/100, 4),
      " SD change in coverage gap (", gdp$significant, ", p=",
      round(gdp$p, 3), ")\n\n", sep = "")
}

# Distance to DC
dist_dc <- interpret_coef("log_dist_dc", coef_df)
if (!is.null(dist_dc)) {
  cat("4. DISTANCE TO WASHINGTON DC:\n")
  if (dist_dc$estimate < 0) {
    cat("   Countries farther from DC receive less coverage\n")
    cat("   A doubling of distance is associated with ", round(dist_dc$estimate * log(2), 2),
        " SD decrease in coverage (", dist_dc$significant, ", p=",
        round(dist_dc$p, 3), ")\n\n", sep = "")
  } else {
    cat("   Distance to DC has a positive effect (unexpected)\n\n")
  }
}

# =============================================================================
# PART 10: ROBUSTNESS CHECKS
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 10: ROBUSTNESS CHECKS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# --- Robustness 1: UCDP deaths instead of ACLED deaths ---
cat("=== ROBUSTNESS 1: Using UCDP Deaths ===\n\n")

ucdp_data <- panel_year_pos %>%
  filter(!is.na(ucdp_deaths), ucdp_deaths > 0)

cat("Observations with UCDP deaths > 0:", nrow(ucdp_data), "\n")

if (nrow(ucdp_data) >= 50) {
  # Recompute coverage gap using UCDP deaths
  model_ucdp <- lm(log_articles ~ log_ucdp_deaths, data = ucdp_data)

  cat("\nModel: log(articles) ~ log(UCDP deaths)\n")
  cat("  R²:", round(summary(model_ucdp)$r.squared, 3), "\n")
  cat("  Coefficient:", round(coef(model_ucdp)[2], 3), "\n")

  # Compare to ACLED model
  model_acled_subset <- lm(log_articles ~ log_deaths, data = ucdp_data)

  cat("\nComparison with ACLED deaths (same sample):\n")
  cat("  ACLED R²:", round(summary(model_acled_subset)$r.squared, 3), "\n")
  cat("  ACLED Coefficient:", round(coef(model_acled_subset)[2], 3), "\n")
} else {
  cat("Not enough UCDP observations for robustness check\n")
}

# --- Robustness 2: Coverage share instead of raw counts ---
cat("\n=== ROBUSTNESS 2: Coverage Share ===\n\n")

# Compute coverage share gap
panel_year_pos <- panel_year_pos %>%
  mutate(
    log_coverage_share = log(coverage_share + 0.0001),
    log_deaths_share = log(deaths_share + 0.0001)
  )

model_share <- lm(log_coverage_share ~ log_deaths_share, data = panel_year_pos)

cat("Model: log(coverage_share) ~ log(deaths_share)\n")
cat("  R²:", round(summary(model_share)$r.squared, 3), "\n")
cat("  Coefficient:", round(coef(model_share)[2], 3), "\n")
cat("  (Elasticity: 1% more of global deaths → ",
    round(coef(model_share)[2], 2), "% more of global coverage)\n", sep = "")

# =============================================================================
# PART 11: SAVE OUTPUTS
# =============================================================================
cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("PART 11: SAVING OUTPUTS\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n\n")

# Save regression results
write_csv(coef_df, "04_outputs/tables/regression_coefficients.csv")
write_csv(regional_stats, "04_outputs/tables/regional_coverage_stats.csv")

# Save model summary
sink("04_outputs/tables/model_summary.txt")
cat("COVERAGE GAP REGRESSION MODEL\n")
cat("==============================\n\n")
cat("Model: coverage_gap ~ continent + log_gdp_pc + log_population +\n")
cat("       english_official + western_military + dominant_event_type +\n")
cat("       log_dist_dc + log_dist_brussels\n\n")
print(summary(model_full))
sink()

cat("Saved tables:\n")
cat("  - regression_coefficients.csv\n")
cat("  - regional_coverage_stats.csv\n")
cat("  - model_summary.txt\n\n")

# List all saved charts
cat("Saved charts (all in .png and .pdf):\n")
cat("  - coverage_gap_scatter\n")
cat("  - coverage_gap_by_continent\n")
cat("  - coverage_ratio_by_continent\n")
if (has_sf && has_rnaturalearth) cat("  - coverage_gap_world_map\n")
cat("  - coefficient_plot\n")

cat("\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
cat("ANALYSIS COMPLETE\n")
cat("=" %>% rep(80) %>% paste(collapse = ""), "\n")
