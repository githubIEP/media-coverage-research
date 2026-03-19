# Media Coverage of Armed Conflict: Progress Report

**Project:** ACLED-GDELT Coverage Analysis
**Period:** 2015-2024
**Date:** March 2026
**Status:** Phases 1-3 Complete; Phase 5 In Development

---

## Executive Summary

This project analyzes global media coverage of armed conflict by linking conflict event data (ACLED) with media mentions data (GDELT). The central finding is that **media coverage is not proportional to human cost**. Coverage is systematically biased toward wealthy, English-speaking, Western-allied nations. A death in Israel or the United Kingdom generates approximately 10,000-100,000 times more media attention than a death in the Democratic Republic of Congo.

### Key Statistics at a Glance

| Metric | Value |
|--------|-------|
| Countries analyzed | 162 |
| Time period | 2015-2024 (10 years) |
| Total ACLED conflict events | 1.2 million+ |
| Total GDELT articles analyzed | 100+ million |
| Conflict fatalities covered | 1.5+ million deaths |
| Variance explained by deaths | 33% |
| Variance explained by full model | 54% |

---

## Phase 1-2: Coverage Gap Analysis

### 1. The Core Finding: Systematic Coverage Bias

Deaths explain only **33% of variance** in media coverage. The remaining 67% is explained by non-fatality factors including:

| Factor | Effect on Coverage | Statistical Significance |
|--------|-------------------|-------------------------|
| **English official language** | +0.24 standard deviations | p < 0.001 |
| **NATO/Western military ally** | +0.13 standard deviations | p = 0.038 |
| **Europe (vs Africa baseline)** | +0.50 standard deviations | p < 0.001 |
| **Asia (vs Africa baseline)** | +0.48 standard deviations | p < 0.001 |
| **Log GDP per capita** | +0.29 SD per unit | p < 0.001 |
| **Log Population** | +0.27 SD per unit | p < 0.001 |
| **Distance from Washington DC** | -0.19 SD per doubling | p = 0.007 |

**Interpretation:** English-speaking, wealthy, Western-allied countries closer to major power centers receive significantly more coverage than expected given their fatality counts.

**Associated Chart:** [coefficient_plot.png](../04_outputs/charts/coefficient_plot.png)

---

### 2. Extreme Coverage Disparities: Case Studies

The most striking finding emerges from comparing countries with similar death tolls:

#### Comparison 1: Israel vs Sao Tome (2018)
- **Israel 2018**: 7 deaths → 689,058 articles = **98,437 articles per death**
- **Sao Tome 2022**: 5 deaths → 20 articles = **4 articles per death**
- **Coverage differential**: 24,609x

#### Comparison 2: Israel vs French Guiana (Single-Death Events)
- **Israel 2020**: 1 death → 146,702 articles
- **French Guiana 2024**: 1 death → 2 articles
- **Coverage differential**: 73,351x

#### Comparison 3: United Kingdom vs French Guiana
- **UK 2023**: 1 death → 64,519 articles
- **French Guiana 2024**: 1 death → 2 articles
- **Coverage differential**: 32,260x

**Chart:** [coverage_gap_top_bottom.png](../04_outputs/charts/coverage_gap_top_bottom.png)

---

### 3. Consistently Over-Covered and Under-Covered Countries

#### Most Over-Covered (relative to fatalities)

| Rank | Country | Mean Coverage Gap | Total Deaths (2015-2024) |
|------|---------|-------------------|--------------------------|
| 1 | United States | +3.10 SD | 324 |
| 2 | Israel | +2.61 SD | 1,960 |
| 3 | United Kingdom | +2.39 SD | 9 |
| 4 | Russia | +2.13 SD | 5,359 |
| 5 | China | +2.05 SD | 92 |

#### Most Under-Covered (relative to fatalities)

| Rank | Country | Mean Coverage Gap | Total Deaths (2015-2024) |
|------|---------|-------------------|--------------------------|
| 1 | Antigua and Barbuda | -2.16 SD | 5 |
| 2 | Guinea-Bissau | -2.01 SD | 25 |
| 3 | Equatorial Guinea | -1.79 SD | 11 |
| 4 | Madagascar | -1.42 SD | 2,701 |
| 5 | **DR Congo** | **-1.37 SD** | **46,260** |

**Note:** The Democratic Republic of Congo had 46,260 conflict deaths over the study period and remains one of the most under-covered conflicts globally.

---

### 4. Regional Coverage Ratios

| Continent | Median Articles per Death | Relative to Africa |
|-----------|---------------------------|-------------------|
| Europe | 2,862 | 48.5x higher |
| Asia | 302 | 5.1x higher |
| Africa | 59 | Baseline |
| Americas | 51 | 0.86x (similar) |
| Oceania | 33 | 0.56x (lower) |

**Statistical Significance:** Kruskal-Wallis test confirms highly significant regional differences (χ² = 291.27, p < 2e-16).

**Charts:**
- [coverage_gap_by_continent.png](../04_outputs/charts/coverage_gap_by_continent.png)
- [coverage_ratio_by_continent.png](../04_outputs/charts/coverage_ratio_by_continent.png)

---

### 5. Temporal Trends in Coverage Ratio

The global ratio of GDELT articles to ACLED events has **declined significantly** over the study period:

| Year | Global Ratio | Africa-Only Ratio |
|------|--------------|-------------------|
| 2015 | 102 | 124 |
| 2016 | 132 (peak) | 104 |
| 2018 | 47 | 55 |
| 2021 | 49 | 17 |
| 2024 | 35 | 11 |

**Key Insight:** The Africa-only ratio declined **more** (-91%) than the global ratio (-66%). This contradicts the initial hypothesis that declining ratios were purely an artifact of ACLED expanding coverage from Africa to global.

**Decomposition of Africa's Ratio Decline (2015→2024):**
- ACLED events grew: 9,637 → 28,001 (+191%)
- GDELT articles declined: 1.2M → 303K (-75%)
- ACLED growth explains 72% of ratio decline
- GDELT decline explains 82% of ratio decline
- Combined effect exceeds 100% (compounding)

**Charts:**
- [coverage_ratio_trend.png](../04_outputs/charts/coverage_ratio_trend.png)
- [regional_ratio_trends.png](../04_outputs/charts/regional_ratio_trends.png)
- [africa_indexed_trends.png](../04_outputs/charts/africa_indexed_trends.png)
- [global_indexed_trends.png](../04_outputs/charts/global_indexed_trends.png)

---

### 6. Log-Log Relationship: Coverage vs Deaths

**Model:** log(articles) ~ log(deaths)

- **R² = 0.33** (deaths explain 33% of coverage variance)
- **Elasticity = 0.45** (1% increase in deaths → 0.45% increase in articles)
- **Interpretation:** Coverage scales sub-linearly with deaths—doubling fatalities does not double coverage

**Chart:** [coverage_gap_scatter.png](../04_outputs/charts/coverage_gap_scatter.png) — Log-log scatter plot with regional coloring showing clear clustering by continent.

---

## Phase 3: Temporal Dynamics Analysis

Phase 3 examined how media attention evolves over the lifecycle of conflicts, focusing on 20 focal conflicts with the highest fatality counts.

### Focal Conflicts Analyzed

| Country | Continent | Total Deaths | Total Articles |
|---------|-----------|--------------|----------------|
| Afghanistan | Asia | 200,686 | 1,083,025 |
| Yemen | Asia | 163,062 | 940,083 |
| Ukraine | Europe | 155,430 | 2,715,554 |
| Syria | Asia | 133,837 | 1,853,930 |
| Iraq | Asia | 105,768 | 1,511,847 |
| Myanmar | Asia | 83,184 | 204,550 |
| Nigeria | Africa | 80,010 | 932,876 |
| Mexico | Americas | 58,411 | 757,381 |
| Somalia | Africa | 54,995 | 395,060 |
| Palestine | Asia | 54,186 | 784,719 |
| Sudan | Africa | 48,665 | 284,558 |
| Brazil | Americas | 48,477 | 438,933 |
| DR Congo | Africa | 46,260 | 45,848 |
| Ethiopia | Africa | 35,693 | 132,644 |
| South Sudan | Africa | 30,797 | 99,374 |
| Burkina Faso | Africa | 27,548 | 111,285 |
| Mali | Africa | 23,178 | 254,012 |
| Pakistan | Asia | 19,680 | 1,379,827 |
| Philippines | Asia | 17,797 | 436,194 |
| Cameroon | Africa | 14,993 | 103,524 |

**Striking Observation:** DR Congo (46,260 deaths) received only 45,848 articles—**less than 1 article per death**. Compare to Pakistan (19,680 deaths) which received 1,379,827 articles—**70 articles per death**.

---

### 1. Attention Decay Analysis (Half-Life)

**Question:** After a peak in coverage, how quickly does media attention decay?

| Half-Life (Months) | Count | Countries |
|--------------------|-------|-----------|
| 1 month | 10 (50%) | Afghanistan, Burkina Faso, Mali, Myanmar, Mexico, Philippines, Sudan, Somalia, South Sudan, Syria |
| 2 months | 5 (25%) | Brazil, Cameroon, Ethiopia, Iraq, Ukraine |
| 3 months | 1 (5%) | Palestine |
| 4 months | 1 (5%) | Pakistan |
| 5 months | 1 (5%) | Nigeria |
| 6 months | 2 (10%) | Yemen |

**Key Finding:**
- **Median half-life: 1 month** — Media attention to most conflicts decays by 50% within one month of peak coverage
- **75% of conflicts** have attention half-life of 2 months or less
- **Longer half-lives** observed for Yemen (6 months) and Nigeria (5 months) may reflect sustained Western policy interest

**Charts:**
- [attention_decay_curves.png](../04_outputs/charts/attention_decay_curves.png)
- [half_life_distribution.png](../04_outputs/charts/half_life_distribution.png)
- [attention_decay_by_region.png](../04_outputs/charts/attention_decay_by_region.png)

---

### 2. Lead-Lag Analysis (Cross-Correlation)

**Question:** Does media coverage lead or lag fatalities?

| Pattern | Count | Percentage | Interpretation |
|---------|-------|------------|----------------|
| Simultaneous (lag = 0) | 8 | 40% | Coverage and fatalities move together |
| Coverage leads fatalities | 7 | 35% | Media anticipates or triggers events |
| Coverage lags fatalities | 5 | 25% | Media reacts to events |

**Strongest Correlations by Country:**

| Country | Optimal Lag | Correlation | Pattern |
|---------|-------------|-------------|---------|
| Iraq | 0 | 0.83 | Simultaneous |
| Palestine | 0 | 0.75 | Simultaneous |
| Philippines | 0 | 0.74 | Simultaneous |
| Syria | 0 | 0.71 | Simultaneous |
| Afghanistan | -1 | 0.68 | Coverage leads by 1 month |
| Ukraine | +1 | 0.66 | Coverage lags by 1 month |
| Ethiopia | 0 | 0.40 | Simultaneous (weaker) |

**Negative Correlations (Inverse Relationship):**
- Brazil (lag +6, r = -0.45)
- DR Congo (lag -2, r = -0.42)
- Mali (lag -2, r = -0.40)
- Nigeria (lag +6, r = -0.36)
- Cameroon (lag +1, r = -0.35)

**Interpretation:** Negative correlations may indicate coverage saturation (media moves to other stories) or coverage displacement (other events dominate).

**Charts:**
- [lead_lag_distribution.png](../04_outputs/charts/lead_lag_distribution.png)
- [lead_lag_summary.png](../04_outputs/charts/lead_lag_summary.png)

---

### 3. Phase-Specific Coverage Analysis

Conflicts were classified into 5 phases based on fatality trajectories:

| Phase | Description | Months | Total Deaths | Total Articles | Median Coverage Ratio |
|-------|-------------|--------|--------------|----------------|----------------------|
| **Onset** | First 10% of timeline, active conflict | 182 | 146,029 | 2,165,640 | **14.9** |
| **Escalation** | Rising fatalities before peak | 418 | 289,300 | 2,765,743 | 9.2 |
| **Peak** | Within 90% of maximum fatalities | 49 | 142,394 | 809,278 | **5.2** |
| **Sustained** | High but not peak-level, post-peak | 930 | 508,994 | 5,249,367 | 10.6 |
| **De-escalation** | Declining fatalities | 611 | 315,940 | 3,472,539 | 9.4 |

**Key Finding:**
- **Onset phase receives highest coverage per death** (14.9 articles/death) — Media attention is strongest when conflicts are "new"
- **Peak phase receives lowest coverage per death** (5.2 articles/death) — Despite highest fatalities, coverage doesn't scale proportionally
- **Pattern suggests news fatigue** — The longer a conflict continues, the less incremental coverage each death receives

**Charts:**
- [phase_coverage_bar.png](../04_outputs/charts/phase_coverage_bar.png)
- [phase_coverage_by_region.png](../04_outputs/charts/phase_coverage_by_region.png)
- [phase_trajectory.png](../04_outputs/charts/phase_trajectory.png)

---

## Data Quality and Caveats

### ACLED Coverage Expansion Timeline

A critical caveat for interpreting temporal trends:

| Year | Countries Covered | New Regions |
|------|-------------------|-------------|
| 2015 | 61 | Africa only |
| 2016 | 70 | + Middle East |
| 2017 | 72 | + South/East Asia |
| 2018 | 124 | + Europe, Central Asia |
| 2019 | 129 | + Americas |
| 2022+ | 152-162 | Truly global |

**Implication:** The declining GDELT/ACLED ratio is partially an artifact of ACLED expanding its coverage (more events recorded = lower ratio). However, the Africa-only analysis confirms the trend is real even in regions with consistent coverage.

---

### GDELT Data Quality Issues

1. **January 2015 Incomplete:** GDELT 2.0 launched February 18, 2015
2. **Article Volume Decline:** 14M (2015) → 6.3M (2021) → 8.9M (2024)
3. **Source Contraction:** 3.4M unique sources (2015) → 2.2M (2024)
4. **FIPS Code Mapping:** Some territories (Neutral Zone, Open Sea, disputed islands) excluded

---

### Event Type Composition Changes

| Year | Battles | Violence vs Civilians | Explosions |
|------|---------|----------------------|------------|
| 2015 | 37.5% | 23.1% | 39.5% |
| 2020 | 42.8% | 29.6% | 27.5% |
| 2024 | 28.8% | 19.5% | **51.7%** |

**Implication:** Explosions (often remote strikes, artillery, drones) now dominate ACLED data. These events may receive different media coverage patterns than traditional battles.

---

### Major Events Dominating Statistics

These conflicts disproportionately influence global statistics:
- **Syria civil war** (2015-present) — High Western media interest
- **Yemen conflict** (2015-present) — Variable coverage
- **Ukraine conflict** (2022-present) — Intense European/US coverage
- **Israel-Gaza** (2023-present) — Extremely high coverage

When excluding these 5 countries (SYR, YEM, UKR, ISR, PSE):
- Coverage ratios are 5-40 points higher
- Trend direction remains the same (declining)

---

## Recommended Data Slices for Analysis

1. **Post-2022 data:** Most reliable for global comparisons (stable ACLED coverage)
2. **Consistent countries subset:** 49 countries with data in all 10 years
3. **Excluding major events:** Sensitivity analysis without Syria, Yemen, Ukraine, Israel, Palestine
4. **By conflict intensity:** Stratify by high vs low event countries

---

## Charts Reference

### Coverage Gap Analysis (Phase 1-2)

| Chart | Description | Key Finding |
|-------|-------------|-------------|
| [coverage_gap_scatter.png](../04_outputs/charts/coverage_gap_scatter.png) | Log-log scatter: articles vs deaths | Clear regional clustering |
| [coverage_gap_by_continent.png](../04_outputs/charts/coverage_gap_by_continent.png) | Box plots by region | Europe/Asia significantly higher than Africa |
| [coverage_gap_top_bottom.png](../04_outputs/charts/coverage_gap_top_bottom.png) | Most over/under-covered countries | 24,000x coverage differential |
| [coverage_gap_over_time.png](../04_outputs/charts/coverage_gap_over_time.png) | Coverage gap trends | Gap widening over time |
| [coefficient_plot.png](../04_outputs/charts/coefficient_plot.png) | Regression coefficients | Language, alliance, distance matter |
| [coverage_ratio_trend.png](../04_outputs/charts/coverage_ratio_trend.png) | Global ratio decline | 102 → 35 articles/event |
| [regional_ratio_trends.png](../04_outputs/charts/regional_ratio_trends.png) | Ratio by region over time | All regions declining |
| [africa_indexed_trends.png](../04_outputs/charts/africa_indexed_trends.png) | ACLED vs GDELT indexed | Diverging trends |
| [global_indexed_trends.png](../04_outputs/charts/global_indexed_trends.png) | Global indexed comparison | GDELT declining, ACLED growing |
| [events_by_continent.png](../04_outputs/charts/events_by_continent.png) | Event counts by region | Africa dominates |
| [yearly_totals_bar.png](../04_outputs/charts/yearly_totals_bar.png) | Annual totals | Trend visualization |

### Temporal Dynamics (Phase 3)

| Chart | Description | Key Finding |
|-------|-------------|-------------|
| [attention_decay_curves.png](../04_outputs/charts/attention_decay_curves.png) | Coverage decay after peak | 1-month median half-life |
| [half_life_distribution.png](../04_outputs/charts/half_life_distribution.png) | Half-life histogram | 50% of conflicts: 1-month half-life |
| [attention_decay_by_region.png](../04_outputs/charts/attention_decay_by_region.png) | Regional decay patterns | Variation by continent |
| [lead_lag_distribution.png](../04_outputs/charts/lead_lag_distribution.png) | CCF distribution | 40% simultaneous |
| [lead_lag_summary.png](../04_outputs/charts/lead_lag_summary.png) | Lead/lag summary | Mixed patterns |
| [phase_coverage_bar.png](../04_outputs/charts/phase_coverage_bar.png) | Coverage by conflict phase | Onset phase highest |
| [phase_coverage_by_region.png](../04_outputs/charts/phase_coverage_by_region.png) | Phase patterns by region | Regional variation |
| [phase_trajectory.png](../04_outputs/charts/phase_trajectory.png) | Phase progression | Trajectory visualization |

---

## Next Steps

### Phase 5: Source-Tier Analysis (In Development)

The next phase will analyze how different media types cover conflicts:

1. **Source Classification:** Categorize news sources into tiers (wire services, major international, regional/national, local/niche, digital-native)
2. **Tier-Specific Coverage:** Compare coverage volumes and patterns by media tier
3. **Coverage Gap by Tier:** Do wire services vs local media show different bias patterns?
4. **Source Diversity:** Measure concentration of coverage sources by country
5. **Temporal Patterns by Tier:** Which media types respond first to escalation?

**Data Available:** 28 million GDELT mention records with source domain information already extracted.

---

## Implications

### For Public Awareness
The general public's perception of global conflict is shaped by media coverage that does not reflect actual human cost. Conflicts in wealthy, Western-allied, English-speaking nations receive vastly disproportionate attention.

### For Policy Attention
Policy responses may be skewed toward well-covered conflicts. Under-covered crises like the DRC (46,000+ deaths, among the lowest coverage ratios) may receive insufficient policy attention and humanitarian resources.

### For Humanitarian Resource Allocation
Funding and aid may flow toward well-publicized conflicts rather than those with the greatest need. This analysis provides evidence for advocacy to address coverage disparities.

---

*Report generated: March 2026*
*Data period: 2015-2024*
*Analysis scripts: coverage-trends-analysis.R, coverage-gap-analysis.R, coverage-gap-regression.R, temporal-dynamics-analysis.R*
