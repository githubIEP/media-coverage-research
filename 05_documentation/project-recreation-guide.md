# Media Coverage Research Project: Complete Recreation Guide

This document provides comprehensive documentation for recreating the ACLED-GDELT Media Coverage Analysis project from scratch.

---

## Table of Contents

1. [Project Overview](#1-project-overview)
2. [Directory Structure](#2-directory-structure)
3. [Data Sources](#3-data-sources)
4. [Required R Packages](#4-required-r-packages)
5. [Pipeline Execution Order](#5-pipeline-execution-order)
6. [Step-by-Step Script Documentation](#6-step-by-step-script-documentation)
7. [Output Files Reference](#7-output-files-reference)
8. [Key Methodologies](#8-key-methodologies)
9. [Data Caveats](#9-data-caveats)
10. [Troubleshooting](#10-troubleshooting)

---

## 1. Project Overview

### Research Question
Does global media coverage of armed conflict reflect actual human cost? Are certain countries systematically over-covered or under-covered relative to fatalities?

### Approach
1. **ACLED**: Armed Conflict Location & Event Data Project - provides ground-truth conflict events and fatalities (2015-2024)
2. **GDELT**: Global Database of Events, Language, and Tone - provides media article counts covering conflicts (2015-2024)
3. **Analysis**: Join datasets, compute coverage ratios, run log-log regression, extract "coverage gap" as standardized residuals

### Key Findings
- Media coverage is **not proportional to human cost**
- Western, English-speaking, wealthy nations receive 1,000-100,000x more coverage per death
- Model explains 54% of coverage gap variance
- Systematic bias: English language (+0.24 SD), Europe vs Africa (+0.50 SD), GDP per capita (+0.29 SD per unit)

---

## 2. Directory Structure

```
media-coverage-research/
├── 01_documentation/           # Project documentation (legacy folder)
├── 02_data/
│   ├── raw/
│   │   └── GPI2026/
│   │       ├── ACLED.rds                    # Raw ACLED data (API download)
│   │       ├── ACLED_API_2015_2024.rds      # Cached ACLED API response
│   │       ├── Events.CSV                   # GDELT sample events
│   │       └── Mentions.CSV                 # GDELT sample mentions
│   └── processed/
│       └── GPI2026/
│           ├── acled_monthly_deaths.csv     # ACLED aggregated
│           ├── gdelt_country_month.csv      # GDELT aggregated
│           ├── acled_gdelt_joined.csv       # Joined dataset
│           ├── panel_country_month.rds      # Monthly panel with covariates
│           ├── panel_country_year.rds       # Yearly panel with covariates
│           └── [various analysis outputs]
├── 03_scripts/
│   ├── 01_cleaning/
│   │   ├── gdelt-cleaning.R                 # GDELT processing
│   │   ├── gdelt-query.sql                  # BigQuery SQL for GDELT
│   │   ├── acled-aggregation.R              # ACLED processing
│   │   └── ucdp-ged-aggregation.R           # UCDP alternative deaths
│   ├── 02_processing/
│   │   └── prepare-panel-data.R             # Panel data with covariates
│   └── 03_analysis/
│       ├── acled-gdelt-join.R               # Join ACLED + GDELT
│       ├── coverage-trends-analysis.R       # Trend investigation
│       ├── coverage-gap-analysis.R          # Coverage gap calculation
│       └── coverage-gap-regression.R        # Advanced regression
├── 04_outputs/
│   ├── charts/                              # Visualizations
│   └── tables/                              # Regression tables
├── 05_documentation/
│   ├── analysis-findings.md                 # Key findings summary
│   ├── data-caveats-timeline.md             # Data quality issues
│   └── project-recreation-guide.md          # This document
└── media-coverage-research.Rproj            # RStudio project file
```

---

## 3. Data Sources

### 3.1 ACLED (Armed Conflict Location & Event Data Project)

**Source**: https://acleddata.com/

**Access Method**: ACLED API via `acledR` package

**Required Credentials**:
- Email: Register at acleddata.com
- API Key: Generated from user dashboard

**Event Types Included**:
- Battles
- Violence against civilians
- Explosions/Remote violence

**Fields Used**:
| Field | Description |
|-------|-------------|
| event_date | Date of event |
| country | Country name |
| iso | Numeric ISO code |
| event_type | Type of conflict event |
| fatalities | Number of deaths |
| actor1, actor2 | Actor names (used for international actor detection) |

**Coverage Timeline**:
| Year | Countries | Regions |
|------|-----------|---------|
| 2015 | 61 | Africa |
| 2016 | 70 | + Middle East |
| 2017 | 72 | + South/East Asia |
| 2018 | 124 | + Europe, Central Asia |
| 2019 | 129 | + Americas |
| 2022+ | 152-162 | Truly global |

### 3.2 GDELT (Global Database of Events, Language, and Tone)

**Source**: Google BigQuery public dataset `gdelt-bq`

**Tables Used**:
- `gdelt-bq.gdeltv2.events_partitioned`
- `gdelt-bq.gdeltv2.eventmentions_partitioned`

**CAMEO Event Codes**:
| Code | Description | Maps to ACLED |
|------|-------------|---------------|
| 14 | PROTEST | (excluded from conflict analysis) |
| 18 | ASSAULT | Violence against civilians |
| 19 | FIGHT | Battles |
| 20 | MASS VIOLENCE | Explosions/Remote violence |

**Fields Used**:
| Field | Description |
|-------|-------------|
| GLOBALEVENTID | Unique event identifier |
| ActionGeo_CountryCode | FIPS country code |
| MonthYear | Year-month (YYYYMM) |
| EventRootCode | CAMEO event category |
| GoldsteinScale | Conflict intensity (-10 to +10) |
| NumArticles | Article count mentioning event |

**BigQuery Cost**: Approximately $5-20 USD for full 2015-2024 extraction

### 3.3 World Bank (Covariates)

**Source**: World Bank Open Data via `wbstats` package

**Indicators**:
- `NY.GDP.PCAP.CD`: GDP per capita (current USD)
- `SP.POP.TOTL`: Total population

**Fallback**: Embedded approximate 2020 values for ~157 countries if API unavailable

### 3.4 UCDP (Robustness Check)

**Source**: Uppsala Conflict Data Program - GED dataset

**Purpose**: Alternative fatality counts for robustness checks

---

## 4. Required R Packages

### Core Packages (Required)
```r
install.packages(c(
  "tidyverse",      # Data manipulation and visualization
  "countrycode",    # ISO code conversions
  "lubridate",      # Date handling
  "scales",         # Axis formatting
  "broom"           # Model tidying
))
```

### Data Access Packages
```r
install.packages("acledR")   # ACLED API access
install.packages("wbstats")  # World Bank data
```

### Optional Packages (Enhanced Features)
```r
install.packages(c(
  "ggrepel",        # Outlier labels on plots
  "sf",             # Spatial data for maps
  "rnaturalearth",  # World map shapefiles
  "lme4",           # Mixed effects models
  "lmtest",         # Coefficient tests
  "sandwich"        # Clustered standard errors
))
```

---

## 5. Pipeline Execution Order

Execute scripts in this order:

```
1. GDELT Data Extraction (BigQuery)
   └── Run SQL queries in gdelt-query.sql
   └── Export to: 02_data/processed/GPI2026/GDELTEventsLevel1Full.csv

2. 03_scripts/01_cleaning/gdelt-cleaning.R
   └── Input: GDELTEventsLevel1Full.csv
   └── Output: gdelt_country_month.csv, gdelt_unmapped_fips.csv

3. 03_scripts/01_cleaning/acled-aggregation.R
   └── Input: ACLED API or cached RDS
   └── Output: acled_monthly_deaths.csv

4. 03_scripts/01_cleaning/ucdp-ged-aggregation.R (optional)
   └── Input: UCDP GED data
   └── Output: ucdp_ged_monthly_deaths.csv

5. 03_scripts/03_analysis/acled-gdelt-join.R
   └── Input: acled_monthly_deaths.csv, gdelt_country_month.csv
   └── Output: acled_gdelt_joined.csv, acled_unmatched.csv, gdelt_unmatched.csv

6. 03_scripts/02_processing/prepare-panel-data.R
   └── Input: acled_gdelt_joined.csv, World Bank data, UCDP data
   └── Output: panel_country_month.rds, panel_country_year.rds

7. 03_scripts/03_analysis/coverage-trends-analysis.R
   └── Input: acled_gdelt_joined.csv
   └── Output: Various trend charts and CSVs

8. 03_scripts/03_analysis/coverage-gap-analysis.R
   └── Input: acled_gdelt_joined.csv
   └── Output: coverage_gap_country_year.csv, coverage_gap_country_summary.csv

9. 03_scripts/03_analysis/coverage-gap-regression.R
   └── Input: panel_country_year.rds
   └── Output: Regression tables, coefficient plots
```

---

## 6. Step-by-Step Script Documentation

### 6.1 gdelt-query.sql

**Purpose**: Extract GDELT data from Google BigQuery

**Key SQL Logic**:
```sql
-- Filter to conflict events only
WHERE EventRootCode IN ('14', '18', '19', '20')
  AND ActionGeo_CountryCode IS NOT NULL

-- Aggregate by country/month/event type
SELECT
  country_code,
  year_month,
  EventRootCode,
  COUNT(DISTINCT GLOBALEVENTID) AS distinct_event_count,
  COUNT(DISTINCT MentionIdentifier) AS total_articles,
  COUNT(DISTINCT source_domain) AS unique_source_count
FROM joined
GROUP BY 1, 2, 3
```

**Output Columns**:
- `country_code`: FIPS country code
- `year_month`: YYYYMM format
- `EventRootCode`: CAMEO category
- `distinct_event_count`: Unique events
- `total_articles`: Article mentions
- `unique_source_count`: Distinct news sources

---

### 6.2 gdelt-cleaning.R

**Purpose**: Convert FIPS codes to ISO3C, aggregate to conflict-only subset

**Key Processing Steps**:

1. **Load pre-aggregated GDELT data**
```r
gdelt_raw <- read_csv("02_data/processed/GPI2026/GDELTEventsLevel1Full.csv")
```

2. **Manual FIPS to ISO3C fixes**
```r
manual_fips_fixes <- tribble(
  ~country_code, ~iso3c_fix,
  "GZ", "PSE",       # Gaza Strip -> Palestine
  "KV", "XKX",       # Kosovo
  "OD", "SSD",       # South Sudan
  "RB", "SRB",       # Serbia
  ...
)
```

3. **Filter to conflict codes (18, 19, 20)**
```r
conflict_codes <- c(18, 19, 20)
gdelt_conflict <- gdelt_processed %>%
  filter(EventRootCode %in% conflict_codes)
```

4. **Output**: `gdelt_country_month.csv`

**Output Columns**:
- `iso3c`: ISO 3-letter country code
- `year`, `month`: Time identifiers
- `distinct_events`: Total GDELT events
- `total_articles`: All article mentions
- `conflict_events`: Conflict-only events (codes 18, 19, 20)
- `conflict_articles`: Conflict-only article mentions
- `conflict_share`: Proportion of conflict coverage

---

### 6.3 acled-aggregation.R

**Purpose**: Fetch ACLED data via API, aggregate to country-month level

**Key Processing Steps**:

1. **Load or fetch ACLED data**
```r
# Option 1: Cached RDS
acled_raw <- readRDS("02_data/raw/GPI2026/ACLED_API_2015_2024.rds")

# Option 2: API call
acled_raw <- acled_api(
  email = ACLED_API_EMAIL,
  password = ACLED_API_PASSWORD,
  start_date = "2015-01-01",
  end_date = "2024-12-31"
)
```

2. **Filter to conflict event types**
```r
event_types_to_include <- c(
  "Battles",
  "Violence against civilians",
  "Explosions/Remote violence"
)
```

3. **International actor detection**
```r
extract_actor_country <- function(actor_string) {
  match <- str_extract(actor_string, "\\(([^)]+)\\)$")
  country <- str_remove_all(match, "[\\(\\)]")
  return(country)
}

# Flag if actor country != event country
is_international = case_when(
  actor1_country != country ~ 1L,
  actor2_country != country ~ 1L,
  TRUE ~ 0L
)
```

4. **Aggregate to country-month**
```r
acled_aggregated <- acled_filtered %>%
  group_by(year, month, country, iso) %>%
  summarise(
    deaths = sum(fatalities, na.rm = TRUE),
    battles_count = sum(event_type == "Battles"),
    violence_civilians_count = sum(event_type == "Violence against civilians"),
    explosions_count = sum(event_type == "Explosions/Remote violence"),
    event_count = n(),
    actors_international = as.integer(any(is_international == 1))
  )
```

5. **Convert numeric ISO to ISO3C**
```r
mutate(iso3c = case_when(
  country == "Kosovo" ~ "XKX",
  TRUE ~ countrycode(iso, origin = "iso3n", destination = "iso3c")
))
```

**Output**: `acled_monthly_deaths.csv`

---

### 6.4 acled-gdelt-join.R

**Purpose**: Join ACLED and GDELT datasets by country-month

**Key Processing Steps**:

1. **Full outer join**
```r
joined <- acled %>%
  full_join(gdelt, by = c("iso3c", "year", "month"))
```

2. **Compute coverage ratios**
```r
joined <- joined %>%
  mutate(
    gdelt_articles_per_acled_event = conflict_articles / event_count,
    gdelt_articles_per_death = conflict_articles / deaths,
    incomplete_gdelt = (year == 2015 & month == 1)  # Jan 2015 incomplete
  )
```

3. **Identify unmatched rows**
- ACLED without GDELT match
- GDELT without ACLED match

**Outputs**:
- `acled_gdelt_joined.csv`: Full joined dataset
- `acled_unmatched.csv`: ACLED-only rows
- `gdelt_unmatched.csv`: GDELT-only rows

---

### 6.5 prepare-panel-data.R

**Purpose**: Add covariates for regression analysis

**Covariates Added**:

| Covariate | Source | Description |
|-----------|--------|-------------|
| continent | countrycode | Geographic continent |
| region | countrycode | Sub-region |
| english_official | Manual list | English as official language (0/1) |
| nato_member | Manual list | NATO membership (0/1) |
| nato_partner | Manual list | NATO Partnership for Peace / Major Non-NATO Ally |
| western_military | Derived | nato_member OR nato_partner |
| dist_dc_km | Calculated | Haversine distance to Washington DC |
| dist_brussels_km | Calculated | Haversine distance to Brussels |
| gdp_pc | World Bank | GDP per capita (USD) |
| population | World Bank | Total population |
| ucdp_deaths | UCDP | Alternative fatality count |

**Haversine Distance Calculation**:
```r
haversine_km <- function(lat1, lon1, lat2, lon2) {
  R <- 6371  # Earth radius in km
  lat1_rad <- lat1 * pi / 180
  lat2_rad <- lat2 * pi / 180
  delta_lat <- (lat2 - lat1) * pi / 180
  delta_lon <- (lon2 - lon1) * pi / 180
  a <- sin(delta_lat/2)^2 + cos(lat1_rad) * cos(lat2_rad) * sin(delta_lon/2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1-a))
  return(R * c)
}
```

**Derived Variables**:
```r
mutate(
  log_deaths = log(deaths + 1),
  log_articles = log(conflict_articles + 1),
  coverage_ratio = conflict_articles / (deaths + 1),
  dominant_event_type = case_when(
    battles_count >= violence_civilians_count & battles_count >= explosions_count ~ "battles",
    violence_civilians_count >= ... ~ "violence_civilians",
    TRUE ~ "explosions"
  )
)
```

**Outputs**:
- `panel_country_month.rds`: 9,895 rows (monthly)
- `panel_country_year.rds`: 1,245 rows (yearly)

---

### 6.6 coverage-gap-analysis.R

**Purpose**: Calculate coverage gap using log-log regression

**Methodology**:

1. **Filter to valid observations**
```r
# Require deaths > 0 and conflict_articles > 0 for log transformation
has_both_yearly <- country_year %>%
  filter(deaths > 0, conflict_articles > 0)
```

2. **Fit log-log regression**
```r
model_yearly <- lm(log_articles ~ log_deaths, data = yearly_data)
```

3. **Extract coverage gap (standardized residual)**
```r
yearly_data <- yearly_data %>%
  mutate(
    residual = resid(model_yearly),
    coverage_gap = (residual - mean(residual)) / sd(residual)
  )
```

4. **Interpretation**:
- **Positive gap**: More coverage than expected given fatalities
- **Negative gap**: Less coverage than expected given fatalities
- Units: Standard deviations from expected

**Outputs**:
- `coverage_gap_country_year.csv`: Full ranked list
- `coverage_gap_country_summary.csv`: Country averages
- `coverage_gap_comparison_pairs.csv`: Striking contrasts

**Visualizations**:
- `coverage_gap_scatter.png`: Log-log plot with extremes highlighted
- `coverage_gap_by_continent.png`: Regional differences
- `coverage_gap_top_bottom.png`: Most over/under-covered countries

---

### 6.7 coverage-gap-regression.R

**Purpose**: OLS regression with predictors to explain coverage gap

**Full Model**:
```r
model_full <- lm(
  coverage_gap ~ continent + log_gdp_pc + log_population +
    english_official + western_military + dominant_event_type +
    log_dist_dc + log_dist_brussels,
  data = reg_data
)
```

**Key Results**:

| Predictor | Effect on Coverage Gap | p-value |
|-----------|------------------------|---------|
| English official language | +0.24 SD | <0.001 |
| NATO/Western military ally | +0.13 SD | 0.038 |
| Europe (vs Africa) | +0.50 SD | <0.001 |
| Asia (vs Africa) | +0.48 SD | <0.001 |
| Log GDP per capita | +0.29 SD per unit | <0.001 |
| Log Distance to DC | -0.19 SD per doubling | 0.007 |

**Statistical Tests**:
```r
# Kruskal-Wallis test for regional differences
kruskal.test(coverage_gap ~ continent, data = panel_year_pos)
# Result: Chi-squared = 291.27, p < 2e-16

# Pairwise Wilcoxon tests (Bonferroni adjusted)
pairwise.wilcox.test(coverage_gap, continent, p.adjust.method = "bonferroni")
```

**Robustness Checks**:
1. UCDP deaths instead of ACLED deaths (R² = 0.17 vs 0.16)
2. Coverage share (relative) instead of raw counts (R² = 0.31)

**Outputs**:
- `04_outputs/tables/regression_coefficients.csv`
- `04_outputs/tables/regional_coverage_stats.csv`
- `04_outputs/tables/model_summary.txt`
- `04_outputs/charts/coefficient_plot.png`

---

### 6.8 coverage-trends-analysis.R

**Purpose**: Investigate GDELT/ACLED ratio trends over time

**Key Analyses**:

1. **ACLED Coverage Expansion Analysis**
   - Countries per year by continent
   - First appearance of each country
   - Africa-only vs global ratio comparison

2. **Independent Trend Analysis**
   - GDELT articles trend (numerator)
   - ACLED events trend (denominator)
   - Indexed trends (2015 = 100)

3. **Regional Analysis by ACLED Coverage Phase**
   - Phase 1: Africa (2015+)
   - Phase 2: Middle East (2016+)
   - Phase 3: South/East Asia (2017+)
   - Phase 4: Europe (2018+)
   - Phase 5: Americas (2019+)

4. **Post-2022 Stability Analysis**
   - Coefficient of variation comparison (pre vs post-2022)
   - Result: Post-2022 is 87% more stable (CV: 0.067 vs 0.509)

**Key Finding**: Africa-only ratio declined MORE than global ratio (91% vs 66%), contradicting the hypothesis that ratio decline is purely an artifact of ACLED expansion.

**Outputs**:
- `coverage_by_region.csv`
- `regional_ratio_change.csv`
- `coverage_post_2022.csv`
- Various trend visualizations

---

## 7. Output Files Reference

### Processed Data Files

| File | Rows | Description |
|------|------|-------------|
| `gdelt_country_month.csv` | ~25,000 | GDELT aggregated by country-month |
| `acled_monthly_deaths.csv` | ~10,000 | ACLED aggregated by country-month |
| `acled_gdelt_joined.csv` | ~28,000 | Full joined dataset |
| `panel_country_month.rds` | 9,895 | Monthly panel with covariates |
| `panel_country_year.rds` | 1,245 | Yearly panel with covariates |
| `coverage_gap_country_year.csv` | ~900 | Coverage gap by country-year |
| `coverage_gap_country_summary.csv` | ~130 | Country-level averages |

### Visualizations

| Chart | Description |
|-------|-------------|
| `coverage_gap_scatter.png` | Log-log plot with regional coloring |
| `coverage_gap_by_continent.png` | Coverage gap by continent (boxplot) |
| `coverage_gap_top_bottom.png` | Top 10 over/under-covered countries |
| `coefficient_plot.png` | OLS regression coefficients |
| `regional_ratio_trends.png` | GDELT/ACLED ratio by region over time |
| `africa_indexed_trends.png` | Africa ACLED vs GDELT growth (indexed) |
| `global_coverage_dual_axis.png` | Dual-axis time series |

### Tables

| Table | Description |
|-------|-------------|
| `regression_coefficients.csv` | OLS model coefficients |
| `regional_coverage_stats.csv` | Regional summary statistics |
| `model_summary.txt` | Full regression output |

---

## 8. Key Methodologies

### 8.1 Coverage Gap Calculation

**Model**:
```
log(conflict_articles) = β₀ + β₁ × log(deaths) + ε
```

**Coverage Gap**:
```
coverage_gap = (residual - mean(residual)) / sd(residual)
```

**Interpretation**:
- Gap > 0: More coverage than expected
- Gap < 0: Less coverage than expected
- Units: Standard deviations

### 8.2 Country Code Harmonization

**FIPS to ISO3C Conversion**:
```r
# Standard conversion
iso3c = countrycode(country_code, origin = "fips", destination = "iso3c")

# Manual fixes for edge cases
"GZ" -> "PSE"  # Gaza Strip
"KV" -> "XKX"  # Kosovo
"OD" -> "SSD"  # South Sudan
"RB" -> "SRB"  # Serbia
```

**Numeric ISO to ISO3C**:
```r
iso3c = countrycode(iso, origin = "iso3n", destination = "iso3c")
# Special case: Kosovo (iso=0) -> "XKX"
```

### 8.3 International Actor Detection

```r
# Extract country from actor string
# Example: "Police Forces of Cuba (1959-)" -> extract "Cuba"
extract_actor_country <- function(actor_string) {
  match <- str_extract(actor_string, "\\(([^)]+)\\)$")
  country <- str_remove_all(match, "[\\(\\)]")
  country <- str_remove(country, "^\\d{4}-?$")  # Remove year patterns
  return(country)
}

# Flag as international if actor country != event country
is_international = (actor_country != event_country)
```

---

## 9. Data Caveats

### Critical Issues

1. **GDELT 2.0 Launch (Feb 18, 2015)**: January 2015 data is incomplete
2. **ACLED Coverage Expansion**: Denominator grew from 61 to 162 countries
3. **Major Events Dominate**: Syria, Yemen, Ukraine, Israel/Palestine may skew statistics

### Recommended Data Slices

1. **Post-2022**: Most reliable for global comparisons (stable ACLED coverage)
2. **Consistent Countries**: 49 countries with data in all 10 years
3. **Excluding Major Events**: Remove SYR, YEM, UKR, ISR, PSE for sensitivity analysis

### Documentation Requirements

When publishing results, document:
- ACLED coverage expansion timeline
- GDELT 2.0 launch date
- Direction of bias (Western/English countries over-represented)
- Major events that may dominate statistics

See `05_documentation/data-caveats-timeline.md` for comprehensive details.

---

## 10. Troubleshooting

### Common Issues

**Issue**: `wbstats` package not installed or API error
```r
# Solution: Script uses embedded fallback data
# Or install: install.packages("wbstats")
```

**Issue**: Missing country coordinates
```r
# Solution: Add coordinates to country_coords tribble in prepare-panel-data.R
# Example:
"BLZ", 17.19, -88.50,   # Belize
```

**Issue**: FIPS code not mapping to ISO3C
```r
# Solution: Add manual fix to manual_fips_fixes in gdelt-cleaning.R
"XX", "YYY",  # Description
```

**Issue**: ACLED API rate limit
```r
# Solution: Use cached RDS file
USE_CACHED_RDS <- TRUE
```

### Package Installation

If optional packages are missing:
```r
# The scripts will run without these (features skipped):
# - ggrepel: Outlier labels on plots
# - rnaturalearth: Choropleth maps
# - lmtest/sandwich: Clustered standard errors
# - lme4: Mixed effects models
```

---

## Appendix A: Country Code Reference

### English Official Language Countries (47)

```r
english_official <- c(
  # Africa
  "BWA", "CMR", "GHA", "GMB", "KEN", "LSO", "LBR", "MWI", "MUS", "NAM",
  "NGA", "RWA", "SYC", "SLE", "ZAF", "SSD", "SWZ", "TZA", "UGA", "ZMB", "ZWE",
  # Americas
  "ATG", "BHS", "BRB", "BLZ", "CAN", "DMA", "GRD", "GUY", "JAM", "KNA",
  "LCA", "VCT", "TTO", "USA",
  # Asia
  "IND", "PAK", "PHL", "SGP", "HKG",
  # Europe
  "GBR", "IRL", "MLT",
  # Oceania
  "AUS", "FJI", "KIR", "MHL", "FSM", "NRU", "NZL", "PLW", "PNG", "WSM",
  "SLB", "TON", "TUV", "VUT"
)
```

### NATO Members (32)

```r
nato_members <- c(
  "ALB", "BEL", "BGR", "CAN", "HRV", "CZE", "DNK", "EST", "FIN", "FRA",
  "DEU", "GRC", "HUN", "ISL", "ITA", "LVA", "LTU", "LUX", "MNE", "NLD",
  "MKD", "NOR", "POL", "PRT", "ROU", "SVK", "SVN", "ESP", "SWE", "TUR",
  "GBR", "USA"
)
```

### Major Non-NATO Allies (20)

```r
major_allies <- c(
  "AFG", "ARG", "AUS", "BHR", "BRA", "COL", "EGY", "ISR", "JPN", "JOR",
  "KWT", "MAR", "NZL", "PAK", "PHL", "QAT", "KOR", "THA", "TUN", "TWN"
)
```

---

## Appendix B: CAMEO Event Code Reference

| Code | Category | Description |
|------|----------|-------------|
| 01 | MAKE PUBLIC STATEMENT | Public announcements |
| 02 | APPEAL | Requests for action |
| 03 | EXPRESS INTENT TO COOPERATE | Cooperative intent |
| 04 | CONSULT | Discussions |
| 05 | ENGAGE IN DIPLOMATIC COOPERATION | Diplomatic actions |
| 06 | ENGAGE IN MATERIAL COOPERATION | Aid, assistance |
| 07 | PROVIDE AID | Humanitarian assistance |
| 08 | YIELD | Concessions |
| 09 | INVESTIGATE | Inquiries |
| 10 | DEMAND | Requirements |
| 11 | DISAPPROVE | Criticism |
| 12 | REJECT | Refusals |
| 13 | THREATEN | Warnings |
| **14** | **PROTEST** | Demonstrations |
| 15 | EXHIBIT FORCE POSTURE | Military displays |
| 16 | REDUCE RELATIONS | Diplomatic downgrade |
| 17 | COERCE | Non-violent force |
| **18** | **ASSAULT** | Physical attacks |
| **19** | **FIGHT** | Armed combat |
| **20** | **USE UNCONVENTIONAL MASS VIOLENCE** | Bombing, terrorism |

**Used in this analysis**: 18, 19, 20 (conflict codes)

---

*Document generated: March 2026*
*Data period: 2015-2024*
*Project: ACLED-GDELT Media Coverage Analysis*
