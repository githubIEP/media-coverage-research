# ACLED-GDELT Data Caveats: 2015-2024

This document outlines known data quality issues, coverage changes, and methodological caveats for the ACLED-GDELT joined dataset. These should be considered when interpreting analysis results.

---

## Chronological Timeline of Data Caveats

### 2015

#### GDELT
- **GDELT 2.0 Launch (Feb 18, 2015)**: January 2015 data is incomplete. The new system was not fully operational until mid-February.
- **Recommendation**: Exclude January 2015 from trend analysis, or flag it as incomplete.

#### ACLED
- **Coverage**: Africa only (49 countries) plus limited Middle East exceptions (Yemen, Syria, Iraq).
- **Implication**: Global totals for 2015 represent primarily African conflicts.

#### Combined
- **Baseline Ratio Inflated**: Starting ratio of 102-124 GDELT articles per ACLED event reflects Africa-only coverage where ACLED had mature data collection but relatively fewer recorded events compared to later global expansion.

---

### 2016

#### ACLED
- **Middle East Expansion**: Proper coverage of Middle East region begins.
- **Country Count**: Increases to 70 countries.

#### Combined
- **Peak Ratio**: Global ratio reaches 132 articles per ACLED event (highest in dataset).
- **Caution**: This peak may reflect incomplete ACLED event capture in newly covered regions.

---

### 2017

#### ACLED
- **South/East Asia Expansion**: Coverage extends to South and East Asia.
- **Country Count**: Increases to 72 countries.

#### GDELT
- **Article Volume Drop**: Total conflict articles drop ~25% (18M to 15M) year-over-year.

#### Combined
- **Ratio Decline Begins**: Sharp drop from 132 to 60 articles per event.
- **Caution**: This may reflect ACLED catching up in newly covered regions rather than actual media coverage decline.

---

### 2018

#### ACLED
- **Europe Expansion Begins**: Eastern Europe and Central Asia added.
- **Country Count**: Jumps to 124 countries (largest single-year increase).

#### Event Composition
- **Battles Peak**: Battles reach 47% of all events (highest share).
- **Explosions Decline**: Drop to 30% of events.

#### Combined
- **Ratio**: Continues declining to 47 articles per event.

---

### 2019

#### ACLED
- **Americas Expansion**: Latin America and Caribbean added.
- **Country Count**: Increases to 129 countries.

#### GDELT
- **Continued Decline**: Total articles drop to 10.6M.
- **Source Contraction**: Unique sources decline to 2.9M (from 3.4M in 2015).

---

### 2020

#### GDELT
- **COVID-19 Impact**: Total articles reach lowest point (7.1M).
- **Possible Causes**:
  - Reduced media production during pandemic
  - Shift in coverage priorities to health/economic news
  - News source financial pressures

#### ACLED
- **Continued Expansion**: 159 countries covered.
- **Event Composition**: Violence against civilians reaches 30% (highest share).

#### Regional Anomaly
- **Americas Spike**: Ratio jumps to 100 articles per event.


---

### 2021

#### GDELT
- **Low Point**: Total articles at 6.3M (lowest in dataset).
- **Source Diversity**: Unique sources at 1.8M (lowest in dataset).

#### Combined
- **Ratio**: Stabilizes around 49 articles per event.

---

### 2022

#### ACLED
- **Truly Global Coverage**: ACLED achieves comprehensive worldwide coverage.
- **Country Count**: 152 countries with consistent data.

#### Major Events
- **Ukraine Conflict**: Begins February 2022. Dominates European coverage and event counts.
- **Europe Events Surge**: European ACLED events jump from 7,632 (2021) to 40,461 (2022).

#### Event Composition
- **Explosions Surge**: Jump to 42% of events (driven by Ukraine).

#### Combined
- **Stability Improves**: Post-2022 coefficient of variation is 86.8% lower than pre-2022.
- **Recommendation**: 2022-2024 period is most suitable for consistent global analysis.

---

### 2023

#### Major Events
- **Israel-Gaza Conflict**: Begins October 2023. Significantly increases Middle East coverage and event counts.

#### GDELT
- **Recovery**: Articles recover to 8.5M as media landscape stabilizes.

#### Event Composition
- **Explosions**: Continue rising to 46% of events.

---

### 2024

#### Event Composition
- **Explosions Dominant**: Reach 51.7% of all ACLED events.
- **Battles Decline**: Drop to 29% (from 37.5% in 2015).
- **Violence Against Civilians**: Drop to 19.5% (from 23% in 2015).

#### Combined
- **Lowest Ratio**: 35 articles per ACLED event (global).
- **Country Count**: 162 countries.

---

## Structural Data Issues

### ACLED Coverage Expansion

| Year | Countries | New Regions Added |
|------|-----------|-------------------|
| 2015 | 61 | Africa (baseline) |
| 2016 | 70 | Middle East |
| 2017 | 72 | South/East Asia |
| 2018 | 124 | Europe, Central Asia |
| 2019 | 129 | Americas |
| 2020 | 159 | Continued expansion |
| 2021 | 164 | Near-global |
| 2022+ | 152-162 | Truly global (stable) |

**Implication**: The denominator (ACLED events) grew due to coverage expansion, not just actual conflict increases. This mechanically reduces the GDELT/ACLED ratio.

---

### GDELT Data Quality Issues

#### FIPS Code Mapping
Some GDELT country codes could not be mapped to ISO3C:
- **NT**: Neutral Zone (Saudi-Iraq) - no longer exists
- **OC**: Open Sea - no sovereign territory
- **PF**: Paracel Islands - disputed
- **PG**: Spratly Islands - disputed

These are excluded from the joined dataset but retained in `gdelt_unmapped_fips.csv`.

#### Source Diversity Decline

| Year | Total Articles | Unique Sources | Articles/Source |
|------|----------------|----------------|-----------------|
| 2015 | 14.0M | 3.4M | 4.07 |
| 2020 | 7.1M | 2.0M | 3.52 |
| 2024 | 8.9M | 2.2M | 4.04 |

**Implication**: Fewer unique sources may indicate media consolidation or GDELT collection changes.

---

### Event Type Composition Changes

| Year | Battles | Violence vs Civilians | Explosions |
|------|---------|----------------------|------------|
| 2015 | 37.5% | 23.1% | 39.5% |
| 2018 | 47.2% | 22.6% | 30.2% |
| 2022 | 29.8% | 28.2% | 42.0% |
| 2024 | 28.8% | 19.5% | 51.7% |

**Implication**: The increasing share of explosions (often remote/drone strikes, artillery) may receive different media coverage patterns than battles or violence against civilians.

---

### Major Events Dominating Coverage

These country-conflicts may disproportionately influence global statistics:

| Country | Conflict | Period | Impact |
|---------|----------|--------|--------|
| Syria | Civil War | 2015-present | High Western media attention |
| Yemen | Civil War | 2015-present | Variable coverage |
| Ukraine | Russia-Ukraine War | 2022-present | Intense European/US coverage |
| Israel/Palestine | Gaza Conflicts | 2023-present | Extremely high coverage |

**Recommendation**: Run analyses both including and excluding these countries to understand their influence.

When excluding SYR, YEM, UKR, ISR, PSE:
- Ratios are consistently 5-40 points higher
- Trend direction remains the same (declining)

---

### Consistent Countries Subset

Only **49 countries** have data in all 10 years (2015-2024). These are primarily:
- African countries (majority)
- Middle East conflict zones
- South Asian countries

**Recommendation**: For longitudinal analysis, consider using this consistent subset to avoid composition effects.

---

## Analytical Recommendations

### For Trend Analysis
1. **Exclude January 2015** (incomplete GDELT data)
2. **Use 2022-2024** for most reliable global comparisons
3. **Consider consistent countries subset** (49 countries) for longitudinal trends

### For Cross-Country Comparisons
1. **Stratify by conflict intensity** (high vs low event countries behave differently)
2. **Account for major events** by running sensitivity analyses excluding outlier countries
3. **Consider regional norms** - Americas shows opposite trend to other regions

### For Event-Level Analysis
1. **Document event type composition changes** - explosions now dominate
2. **Consider that GDELT conflict codes (18, 19, 20) may not perfectly align** with ACLED event types

### For Publication
1. Always note ACLED coverage expansion timeline
2. Report results for multiple slices (global, Africa-only, post-2022, consistent countries)
3. Document the direction of bias (ACLED expansion likely overstates ratio decline)

---

## Data Files Reference

| File | Description |
|------|-------------|
| `acled_gdelt_joined.csv` | Full joined dataset |
| `acled_unmatched.csv` | ACLED rows without GDELT match |
| `gdelt_unmatched.csv` | GDELT rows without ACLED match |
| `gdelt_unmapped_fips.csv` | GDELT data with unmappable country codes |
| `coverage_by_region.csv` | Regional trends over time |
| `coverage_post_2022.csv` | Post-2022 global period summary |
| `coverage_by_country.csv` | Country-level statistics |

---

*Document generated: 2026-03-17*
*Data period: 2015-2024*
*ACLED event types included: Battles, Violence against civilians, Explosions/Remote violence*
*GDELT event codes included: 18 (Assault), 19 (Fight), 20 (Mass Violence)*
