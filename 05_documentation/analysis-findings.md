# ACLED-GDELT Coverage Analysis: Key Findings

This document summarizes the findings from the analysis of media coverage (GDELT) relative to conflict events (ACLED) for 2015-2024.

---

## Executive Summary

Media coverage of armed conflict is **not proportional to human cost**. Coverage is systematically biased toward wealthy, English-speaking, Western-allied nations. A death in Israel, the US, or UK generates approximately 1,000-100,000x more media attention than a death in the Democratic Republic of Congo, Madagascar, or Guinea-Bissau.

---

## 1. Systematic Coverage Bias

### 1.1 Over-Covered Countries

Western and English-speaking countries receive significantly more coverage than expected based on fatality counts:

| Factor | Effect on Coverage Gap | p-value |
|--------|------------------------|---------|
| English official language | +0.24 SD | <0.001 |
| NATO/Western military ally | +0.13 SD | 0.038 |
| Europe (vs Africa) | +0.50 SD | <0.001 |
| Asia (vs Africa) | +0.48 SD | <0.001 |
| Log GDP per capita | +0.29 SD per unit | <0.001 |
| Log Population | +0.27 SD per unit | <0.001 |

### 1.2 Geographic Proximity Matters

Distance to Washington DC is a significant predictor of coverage:
- **Farther from DC = less coverage**
- A doubling of distance is associated with **-0.19 SD** decrease in coverage (p = 0.007)
- Distance to Brussels shows similar but weaker effect

### 1.3 Consistently Over-Covered Countries

| Country | Mean Coverage Gap | Total Deaths (2015-2024) |
|---------|-------------------|--------------------------|
| United States | +3.10 SD | 324 |
| Israel | +2.61 SD | 1,960 |
| United Kingdom | +2.39 SD | 9 |
| Russia | +2.13 SD | 5,359 |
| China | +2.05 SD | 92 |

### 1.4 Consistently Under-Covered Countries

| Country | Mean Coverage Gap | Total Deaths (2015-2024) |
|---------|-------------------|--------------------------|
| DR Congo | -1.37 SD | **46,260** |
| Madagascar | -1.42 SD | 2,701 |
| Guinea-Bissau | -2.01 SD | 25 |
| Equatorial Guinea | -1.79 SD | 11 |
| Antigua and Barbuda | -2.16 SD | 5 |

---

## 2. Extreme Coverage Disparities

### 2.1 Striking Comparison Pairs

Countries with similar fatality counts but vastly different coverage:

**Pair 1:**
- **Israel 2018**: 7 deaths → 689,058 articles (98,437 articles per death)
- **Sao Tome 2022**: 5 deaths → 20 articles (4 articles per death)
- **Difference**: 24,609x more coverage for Israel

**Pair 2:**
- **Israel 2020**: 1 death → 146,702 articles
- **French Guiana 2024**: 1 death → 2 articles
- **Difference**: 73,351x more coverage for Israel

**Pair 3:**
- **United Kingdom 2023**: 1 death → 64,519 articles
- **French Guiana 2024**: 1 death → 2 articles
- **Difference**: 32,260x more coverage for UK

### 2.2 Regional Coverage Ratios

| Continent | Median Articles per Death | Mean Coverage Gap |
|-----------|---------------------------|-------------------|
| Europe | 2,862 | Highest |
| Asia | 302 | High |
| Americas | 51 | Moderate |
| Africa | 59 | Low |
| Oceania | 33 | Lowest |

---

## 3. Declining Coverage Ratio Over Time

### 3.1 The Trend is Real

The global ratio of GDELT articles to ACLED events declined significantly:

| Year | Global Ratio | Africa-Only Ratio |
|------|--------------|-------------------|
| 2015 | 102 | 124 |
| 2018 | 47 | 55 |
| 2021 | 49 | 17 |
| 2024 | 35 | 11 |

### 3.2 Not Just ACLED Expansion

Initial hypothesis: The declining ratio is an artifact of ACLED expanding coverage from Africa to global.

**Finding**: Africa-only ratio declined **more** (124 → 11, -91%) than global ratio (102 → 35, -66%), contradicting the expansion hypothesis.

### 3.3 Ratio Decomposition

For Africa (2015 → 2024):
- **ACLED events grew**: 9,637 → 28,001 (+191%)
- **GDELT articles declined**: 1.2M → 303K (-75%)
- **ACLED growth explains**: 72% of ratio decline
- **GDELT decline explains**: 82% of ratio decline
- **Combined**: >100% (compounding effect)

### 3.4 Post-2022 Stability

From 2022, ACLED has truly global coverage. This period is **87% more stable**:
- Pre-2022 CV: 0.509
- Post-2022 CV: 0.067

---

## 4. Model Performance

### 4.1 Coverage Gap Model

**Baseline model**: log(articles) ~ log(deaths)
- R² = 0.33 (deaths explain 33% of coverage variance)
- Elasticity = 0.45 (1% more deaths → 0.45% more articles)

**Full model** with predictors:
- R² = 0.54 (predictors explain 54% of coverage gap variance)
- Significant predictors: continent, GDP, population, English, NATO, distance to DC

### 4.2 Statistical Significance

**Kruskal-Wallis test** for regional differences:
- Chi-squared: 291.27
- p-value: <2e-16
- **Conclusion**: Highly significant regional differences in coverage

**Pairwise comparisons** (Bonferroni adjusted):
- Africa vs Asia: p < 2e-16
- Africa vs Europe: p < 2e-16
- Asia vs Europe: p = 9.2e-06

---

## 5. Robustness Checks

### 5.1 UCDP Deaths (Alternative Measure)

Using UCDP deaths instead of ACLED deaths:
- R² = 0.17 (similar to ACLED R² = 0.16 on same sample)
- Coefficient = 0.28 (vs 0.31 for ACLED)
- **Conclusion**: Results robust to death count source

### 5.2 Coverage Share (Relative Measure)

Using coverage share instead of raw article counts:
- Model: log(coverage_share) ~ log(deaths_share)
- R² = 0.31
- Elasticity = 0.47 (1% more of global deaths → 0.47% more of global coverage)
- **Conclusion**: Results hold for relative measures

---

## 6. Data Caveats

### 6.1 ACLED Coverage Expansion

| Year | Countries | New Regions |
|------|-----------|-------------|
| 2015 | 61 | Africa (baseline) |
| 2016 | 70 | Middle East |
| 2017 | 72 | South/East Asia |
| 2018 | 124 | Europe, Central Asia |
| 2019 | 129 | Americas |
| 2022+ | 152-162 | Truly global |

**Implication**: Denominator grew due to coverage expansion, mechanically reducing ratios.

### 6.2 GDELT Data Issues

- **January 2015 incomplete**: GDELT 2.0 launched February 18, 2015
- **Article volume decline**: 14M (2015) → 6.3M (2021) → 8.9M (2024)
- **Source contraction**: 3.4M unique sources (2015) → 2.2M (2024)

### 6.3 Event Type Composition Changes

| Year | Battles | Violence vs Civilians | Explosions |
|------|---------|----------------------|------------|
| 2015 | 37.5% | 23.1% | 39.5% |
| 2020 | 42.8% | 29.6% | 27.5% |
| 2024 | 28.8% | 19.5% | **51.7%** |

**Implication**: Explosions (often remote strikes) now dominate and may receive different coverage patterns.

### 6.4 Major Events Dominate

These conflicts disproportionately influence global statistics:
- Syria civil war (2015-present)
- Yemen conflict (2015-present)
- Ukraine conflict (2022-present)
- Israel-Gaza (2023-present)

When excluding these 5 countries (SYR, YEM, UKR, ISR, PSE):
- Ratios are consistently 5-40 points higher
- Trend direction remains the same (declining)

---

## 7. Recommendations for Analysis

### 7.1 Preferred Data Slices

1. **Post-2022 data**: Most reliable for global comparisons (stable ACLED coverage)
2. **Consistent countries subset**: 49 countries with data in all 10 years
3. **Excluding major events**: Remove Syria, Yemen, Ukraine, Israel, Palestine for sensitivity analysis
4. **By conflict intensity**: Stratify by high vs low event countries

### 7.2 Documentation Requirements

When publishing results, document:
- ACLED coverage expansion timeline
- GDELT 2.0 launch date (Feb 2015)
- Direction of bias (Western/English countries over-represented)
- Major events that may dominate statistics

### 7.3 Interpretation Guidelines

- Coverage gap is **relative to deaths**, not absolute coverage
- Positive gap = more coverage than expected given fatality count
- Negative gap = less coverage than expected given fatality count
- The model explains 54% of variance; 46% remains unexplained

---

## 8. Implications

### 8.1 For Public Awareness

The general public's perception of global conflict is shaped by media coverage that does not reflect actual human cost. Conflicts in wealthy, Western-allied, English-speaking nations receive vastly disproportionate attention.

### 8.2 For Policy Attention

Policy responses may be skewed toward well-covered conflicts. Under-covered crises (e.g., DRC with 46,000+ deaths) may receive insufficient policy attention and humanitarian resources.

### 8.3 For Humanitarian Resource Allocation

Funding and aid may flow toward well-publicized conflicts rather than those with the greatest need. This analysis provides evidence for advocacy to address coverage disparities.

---

## 9. Files and Outputs

### 9.1 Data Files

| File | Description |
|------|-------------|
| `panel_country_month.rds` | Monthly panel with all covariates (9,895 rows) |
| `panel_country_year.rds` | Yearly panel with all covariates (1,245 rows) |
| `coverage_gap_country_year.csv` | Coverage gap scores by country-year |
| `coverage_gap_country_summary.csv` | Country-level average coverage gaps |
| `coverage_by_region.csv` | Regional trends over time |

### 9.2 Visualizations

| Chart | Description |
|-------|-------------|
| `coverage_gap_scatter.png` | Log-log plot with regional coloring |
| `coverage_gap_by_continent.png` | Coverage gap by region |
| `coefficient_plot.png` | Regression coefficients |
| `regional_ratio_trends.png` | GDELT/ACLED ratio by region over time |
| `africa_indexed_trends.png` | ACLED vs GDELT growth (indexed) |

### 9.3 Tables

| Table | Description |
|-------|-------------|
| `regression_coefficients.csv` | Full model coefficients |
| `regional_coverage_stats.csv` | Regional summary statistics |
| `model_summary.txt` | Complete regression output |

---

*Document generated: March 2026*
*Data period: 2015-2024*
*Analysis scripts: coverage-trends-analysis.R, coverage-gap-analysis.R, coverage-gap-regression.R*
