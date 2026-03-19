# BigQuery GDELT Data Pull
# Infrastructure for querying GDELT data from Google BigQuery
#
# SETUP INSTRUCTIONS:
# 1. Install packages: install.packages(c("bigrquery", "DBI"))
# 2. First run will open browser for Google OAuth authentication
# 3. Set your project ID and billing project below
#
# COST WARNING:
# - GDELT tables are large (hundreds of GB)
# - Always use LIMIT during testing
# - Use partitioned tables (_partitioned suffix) to reduce scanned data
# - Estimated cost: ~$5/TB scanned

library(bigrquery)
library(DBI)
library(tidyverse)

# =============================================================================
# CONFIGURATION - EDIT THESE VALUES
# =============================================================================

# Your Google Cloud project ID (found in GCP Console)
PROJECT_ID <- "gdelt-proj-489101"

# Dataset where you save intermediate tables (optional)
MY_DATASET <- "1"

# Billing project (usually same as PROJECT_ID)
BILLING_PROJECT <- PROJECT_ID

# Output directory for downloaded data
OUTPUT_DIR <- "02_data/raw/GPI2026"

# =============================================================================
# CONNECTION SETUP
# =============================================================================

#' Establish BigQuery connection
#'
#' @param project Your GCP project ID
#' @param dataset Dataset name (can be NULL for cross-dataset queries)
#' @param billing Billing project ID
#' @return DBI connection object
connect_bigquery <- function(project = PROJECT_ID,
                              dataset = NULL,
                              billing = BILLING_PROJECT) {

  cat("Connecting to BigQuery...\n")
  cat("  Project:", project, "\n")
  cat("  Billing:", billing, "\n")

  con <- dbConnect(
    bigquery(),
    project = project,
    dataset = dataset,
    billing = billing
  )

  cat("  Status: Connected\n\n")
  return(con)
}

#' Disconnect from BigQuery
#'
#' @param con DBI connection object
disconnect_bigquery <- function(con) {
  dbDisconnect(con)
  cat("Disconnected from BigQuery\n")
}

# =============================================================================
# QUERY HELPERS
# =============================================================================

#' Estimate query cost before running
#'
#' @param con DBI connection
#' @param sql SQL query string
#' @return Estimated bytes to be scanned
estimate_query_cost <- function(con, sql) {
  # Use dry run to estimate cost
  # BigQuery charges ~$5 per TB scanned

  cat("Estimating query cost...\n")

  # bigrquery doesn't have direct dry_run support in dbGetQuery

  # Use bq_project_query with dry_run parameter instead
  job <- bq_project_query(
    BILLING_PROJECT,
    sql,
    dry_run = TRUE
  )

  bytes <- job$totalBytesProcessed
  gb <- as.numeric(bytes) / 1e9
  cost_usd <- gb * 0.005  # $5 per TB = $0.005 per GB

  cat("  Bytes to scan:", format(bytes, big.mark = ","), "\n")
  cat("  GB to scan:", round(gb, 2), "\n")
  cat("  Estimated cost: $", round(cost_usd, 4), "\n\n")

  return(list(bytes = bytes, gb = gb, cost_usd = cost_usd))
}

#' Execute query with progress feedback
#'
#' @param con DBI connection
#' @param sql SQL query string
#' @param estimate_first If TRUE, show cost estimate before running
#' @return Data frame with query results
run_query <- function(con, sql, estimate_first = TRUE) {

  if (estimate_first) {
    cost <- estimate_query_cost(con, sql)

    # Warn if query is expensive (> $1)
    if (cost$cost_usd > 1) {
      cat("WARNING: Query will cost approximately $", round(cost$cost_usd, 2), "\n")
      cat("Press Enter to continue or Ctrl+C to cancel...\n")
      readline()
    }
  }

  cat("Executing query...\n")
  start_time <- Sys.time()

  result <- dbGetQuery(con, sql)

  elapsed <- difftime(Sys.time(), start_time, units = "secs")
  cat("  Rows returned:", nrow(result), "\n")
  cat("  Time elapsed:", round(elapsed, 1), "seconds\n\n")

  return(result)
}

# =============================================================================
# GDELT QUERIES - LEVEL 1 (Country/Month/CAMEO Aggregate)
# =============================================================================

#' Build GDELT Level 1 query (country/month/event type aggregate)
#'
#' @param start_date Start date (YYYYMMDD format)
#' @param end_date End date (YYYYMMDD format)
#' @param event_codes CAMEO root codes to include (default: 14, 18, 19, 20)
#' @return SQL query string
build_gdelt_level1_query <- function(start_date = "20150101",
                                      end_date = "20241231",
                                      event_codes = c("14", "18", "19", "20")) {

  # Format event codes for SQL IN clause
  codes_sql <- paste0("'", event_codes, "'", collapse = ", ")

  # Parse dates for partition filter
  start_year <- substr(start_date, 1, 4)
  end_year <- substr(end_date, 1, 4)

  sql <- glue::glue("
WITH conflict_events AS (
  SELECT
    GLOBALEVENTID,
    ActionGeo_CountryCode             AS country_code,
    CAST(MonthYear AS STRING)         AS year_month,
    EventRootCode,
    GoldsteinScale,
    QuadClass
  FROM `gdelt-bq.gdeltv2.events_partitioned`
  WHERE
    _PARTITIONTIME BETWEEN TIMESTAMP('{start_year}-01-01') AND TIMESTAMP('{end_year}-12-31')
    AND SQLDATE BETWEEN {start_date} AND {end_date}
    AND EventRootCode IN ({codes_sql})
    AND ActionGeo_CountryCode IS NOT NULL
    AND ActionGeo_CountryCode != ''
),

event_mentions AS (
  SELECT
    GLOBALEVENTID,
    MentionIdentifier,
    Confidence,
    MentionDocTone,
    REGEXP_EXTRACT(MentionIdentifier, r'https?://(?:www\\.)?([^/]+)') AS source_domain
  FROM `gdelt-bq.gdeltv2.eventmentions_partitioned`
  WHERE
    _PARTITIONTIME BETWEEN TIMESTAMP('{start_year}-01-01') AND TIMESTAMP('{end_year}-12-31')
    AND EventTimeDate BETWEEN {start_date}000000 AND {end_date}235959
),

joined AS (
  SELECT
    e.country_code,
    e.year_month,
    e.EventRootCode,
    e.GoldsteinScale,
    e.GLOBALEVENTID,
    m.source_domain,
    m.MentionIdentifier,
    m.Confidence,
    m.MentionDocTone
  FROM conflict_events e
  LEFT JOIN event_mentions m ON e.GLOBALEVENTID = m.GLOBALEVENTID
)

SELECT
  country_code,
  year_month,
  EventRootCode,
  COUNT(DISTINCT GLOBALEVENTID)           AS distinct_event_count,
  COUNT(DISTINCT MentionIdentifier)       AS total_articles,
  COUNT(DISTINCT source_domain)           AS unique_source_count,
  AVG(GoldsteinScale)                     AS avg_goldstein,
  AVG(MentionDocTone)                     AS avg_tone
FROM joined
GROUP BY 1, 2, 3
ORDER BY country_code, year_month
")

  return(sql)
}

#' Build GDELT query for a specific time window (cost-efficient)
#'
#' @param year Year (e.g., 2023)
#' @param month Month (1-12), or NULL for full year
#' @param event_codes CAMEO root codes
#' @return SQL query string
build_gdelt_monthly_query <- function(year, month = NULL,
                                       event_codes = c("18", "19", "20")) {

  codes_sql <- paste0("'", event_codes, "'", collapse = ", ")

  if (is.null(month)) {
    # Full year
    start_date <- paste0(year, "0101")
    end_date <- paste0(year, "1231")
    partition_start <- paste0(year, "-01-01")
    partition_end <- paste0(year, "-12-31")
  } else {
    # Specific month
    month_padded <- sprintf("%02d", month)
    days_in_month <- lubridate::days_in_month(as.Date(paste0(year, "-", month_padded, "-01")))
    start_date <- paste0(year, month_padded, "01")
    end_date <- paste0(year, month_padded, sprintf("%02d", days_in_month))
    partition_start <- paste0(year, "-", month_padded, "-01")
    partition_end <- paste0(year, "-", month_padded, "-", sprintf("%02d", days_in_month))
  }

  sql <- glue::glue("
SELECT
  ActionGeo_CountryCode             AS country_code,
  CAST(MonthYear AS STRING)         AS year_month,
  EventRootCode,
  COUNT(DISTINCT GLOBALEVENTID)     AS distinct_event_count,
  SUM(NumArticles)                  AS total_articles,
  AVG(GoldsteinScale)               AS avg_goldstein
FROM `gdelt-bq.gdeltv2.events_partitioned`
WHERE
  _PARTITIONTIME BETWEEN TIMESTAMP('{partition_start}') AND TIMESTAMP('{partition_end}')
  AND SQLDATE BETWEEN {start_date} AND {end_date}
  AND EventRootCode IN ({codes_sql})
  AND ActionGeo_CountryCode IS NOT NULL
  AND ActionGeo_CountryCode != ''
GROUP BY 1, 2, 3
ORDER BY country_code, year_month
")

  return(sql)
}

# =============================================================================
# QUERY YOUR SAVED TABLES
# =============================================================================

#' Query a table you've saved to your own BigQuery dataset
#'
#' @param con DBI connection
#' @param table_name Name of your saved table
#' @param dataset Your dataset name (defaults to MY_DATASET)
#' @param limit Optional row limit for testing
#' @return Data frame
query_my_table <- function(con, table_name, dataset = MY_DATASET, limit = NULL) {

  sql <- glue::glue("SELECT * FROM `{PROJECT_ID}.{dataset}.{table_name}`")

  if (!is.null(limit)) {
    sql <- paste(sql, "LIMIT", limit)
  }

  cat("Querying:", table_name, "\n")
  result <- run_query(con, sql, estimate_first = TRUE)

  return(result)
}

#' List tables in your dataset
#'
#' @param dataset Dataset name
#' @return Character vector of table names
list_my_tables <- function(dataset = MY_DATASET) {
  tables <- bq_dataset_tables(bq_dataset(PROJECT_ID, dataset))
  table_names <- sapply(tables, function(x) x$table)
  cat("Tables in", dataset, ":\n")
  print(table_names)
  return(table_names)
}

# =============================================================================
# DATA EXPORT FUNCTIONS
# =============================================================================

#' Download query results and save to CSV
#'
#' @param con DBI connection
#' @param sql SQL query string
#' @param filename Output filename (will be saved to OUTPUT_DIR)
#' @param estimate_first Show cost estimate before running
#' @return Data frame (invisibly)
download_to_csv <- function(con, sql, filename, estimate_first = TRUE) {

  result <- run_query(con, sql, estimate_first = estimate_first)

  filepath <- file.path(OUTPUT_DIR, filename)
  write_csv(result, filepath)
  cat("Saved to:", filepath, "\n")
  cat("Rows:", nrow(result), "\n\n")

  invisible(result)
}

#' Download a saved BigQuery table to CSV
#'
#' @param table_name Name of your saved table
#' @param filename Output filename
#' @param dataset Your dataset name
#' @return Data frame (invisibly)
download_my_table <- function(table_name, filename = NULL, dataset = MY_DATASET) {

  con <- connect_bigquery(dataset = dataset)

  if (is.null(filename)) {
    filename <- paste0(table_name, ".csv")
  }

  result <- query_my_table(con, table_name, dataset = dataset)

  filepath <- file.path(OUTPUT_DIR, filename)
  write_csv(result, filepath)
  cat("Saved to:", filepath, "\n")

  disconnect_bigquery(con)

  invisible(result)
}

# =============================================================================
# EXAMPLE USAGE (DO NOT RUN WITHOUT EDITING)
# =============================================================================

# --- STEP 1: Edit configuration at top of script ---
# PROJECT_ID <- "your-actual-project-id"
# MY_DATASET <- "your_dataset_name"

# --- STEP 2: Test connection ---
# con <- connect_bigquery()
# disconnect_bigquery(con)

# --- STEP 3: List your saved tables ---
# list_my_tables()

# --- STEP 4: Query a saved table (low cost - your own data) ---
# con <- connect_bigquery(dataset = MY_DATASET)
# my_data <- query_my_table(con, "your_table_name", limit = 100)  # Test with limit
# disconnect_bigquery(con)

# --- STEP 5: Download full table ---
# download_my_table("GDELTEventsLevel1Full", "gdelt_from_bigquery.csv")

# --- STEP 6: Run GDELT query (EXPENSIVE - use with caution) ---
# con <- connect_bigquery()
#
# # First, estimate cost
# sql <- build_gdelt_monthly_query(year = 2024, month = 1)
# estimate_query_cost(con, sql)
#
# # If cost is acceptable, run query
# data <- run_query(con, sql)
#
# disconnect_bigquery(con)

# =============================================================================
# WORKFLOW: Pull GDELT data year by year (cost-efficient approach)
# =============================================================================

#' Pull GDELT data for a specific year
#'
#' @param year Year to pull
#' @param event_codes CAMEO codes (default: conflict codes 18, 19, 20)
#' @param save_to_csv Save results to CSV
#' @return Data frame
pull_gdelt_year <- function(year, event_codes = c("18", "19", "20"), save_to_csv = TRUE) {

  cat("=" %>% rep(60) %>% paste(collapse = ""), "\n")
  cat("Pulling GDELT data for", year, "\n")
  cat("=" %>% rep(60) %>% paste(collapse = ""), "\n\n")

  con <- connect_bigquery()

  sql <- build_gdelt_monthly_query(year = year, event_codes = event_codes)

  # Estimate cost first
  cost <- estimate_query_cost(con, sql)

  if (cost$cost_usd > 5) {
    cat("WARNING: Query will cost > $5. Consider using the BigQuery console instead.\n")
    disconnect_bigquery(con)
    return(NULL)
  }

  result <- run_query(con, sql, estimate_first = FALSE)

  if (save_to_csv) {
    filename <- paste0("gdelt_", year, ".csv")
    filepath <- file.path(OUTPUT_DIR, filename)
    write_csv(result, filepath)
    cat("Saved to:", filepath, "\n")
  }

  disconnect_bigquery(con)

  return(result)
}

# =============================================================================
# AUTHENTICATION NOTES
# =============================================================================

# bigrquery uses OAuth for authentication. On first use:
# 1. A browser window will open asking you to sign in to Google
# 2. Grant access to "Tidyverse API Packages"
# 3. Token is cached locally (~/.R/gargle/gargle-oauth/)
#
# For service account authentication (headless/server):
# bq_auth(path = "path/to/service-account-key.json")
#
# To clear cached credentials:
# bq_deauth()

cat("BigQuery GDELT infrastructure loaded.\n")
cat("Edit PROJECT_ID and MY_DATASET at top of script before use.\n")
cat("\nQuick start:\n")
cat("  1. con <- connect_bigquery()\n")
cat("  2. list_my_tables()\n")
cat("  3. data <- query_my_table(con, 'your_table')\n")
cat("  4. disconnect_bigquery(con)\n")
