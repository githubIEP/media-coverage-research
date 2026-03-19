# Pull GDELT Mentions Table from BigQuery
# Downloads the full GDELTMentions table to local CSV

library(bigrquery)
library(DBI)
library(tidyverse)

# =============================================================================
# CONFIGURATION
# =============================================================================

PROJECT_ID <- "gdelt-proj-489101"
MY_DATASET <- "1"
TABLE_NAME <- "GDELTMentions"
BILLING_PROJECT <- PROJECT_ID

OUTPUT_FILE <- "02_data/raw/GPI2026/GDELTMentions.csv"

# =============================================================================
# STEP 1: TEST CONNECTION
# =============================================================================

cat("=" %>% rep(60) %>% paste(collapse = ""), "\n")
cat("STEP 1: Testing BigQuery Connection\n")
cat("=" %>% rep(60) %>% paste(collapse = ""), "\n\n")

cat("Project:", PROJECT_ID, "\n")
cat("Dataset:", MY_DATASET, "\n")
cat("Table:", TABLE_NAME, "\n\n")

# Authenticate (will open browser on first run)
bq_auth()

cat("Authentication successful!\n\n")

# =============================================================================
# STEP 2: CHECK TABLE SIZE
# =============================================================================

cat("=" %>% rep(60) %>% paste(collapse = ""), "\n")
cat("STEP 2: Checking Table Size\n")
cat("=" %>% rep(60) %>% paste(collapse = ""), "\n\n")

# Get table metadata
table_ref <- bq_table(PROJECT_ID, MY_DATASET, TABLE_NAME)
table_meta <- bq_table_meta(table_ref)

num_rows <- as.numeric(table_meta$numRows)
size_bytes <- as.numeric(table_meta$numBytes)
size_gb <- size_bytes / 1e9

cat("Table:", paste0(PROJECT_ID, ".", MY_DATASET, ".", TABLE_NAME), "\n")
cat("Rows:", format(num_rows, big.mark = ","), "\n")
cat("Size:", round(size_gb, 2), "GB\n\n")

# Estimate download time (rough: ~1M rows per minute on good connection)
est_minutes <- num_rows / 1e6
cat("Estimated download time:", round(est_minutes, 1), "minutes\n\n")

# =============================================================================
# STEP 3: TEST QUERY (SMALL SAMPLE)
# =============================================================================

cat("=" %>% rep(60) %>% paste(collapse = ""), "\n")
cat("STEP 3: Test Query (100 rows)\n")
cat("=" %>% rep(60) %>% paste(collapse = ""), "\n\n")

test_sql <- glue::glue("SELECT * FROM `{PROJECT_ID}.{MY_DATASET}.{TABLE_NAME}` LIMIT 100")

cat("Running test query...\n")
test_result <- bq_project_query(BILLING_PROJECT, test_sql)
test_data <- bq_table_download(test_result)

cat("Test successful!\n")
cat("Columns:", ncol(test_data), "\n")
cat("Column names:\n")
print(names(test_data))
cat("\n")

# =============================================================================
# STEP 4: DOWNLOAD FULL TABLE
# =============================================================================

cat("=" %>% rep(60) %>% paste(collapse = ""), "\n")
cat("STEP 4: Download Full Table\n")
cat("=" %>% rep(60) %>% paste(collapse = ""), "\n\n")

cat("WARNING: This will download", format(num_rows, big.mark = ","), "rows\n")
cat("Estimated time:", round(est_minutes, 1), "minutes\n")
cat("Output file:", OUTPUT_FILE, "\n\n")

cat("Starting download at", format(Sys.time(), "%H:%M:%S"), "...\n\n")

start_time <- Sys.time()

# Full query
full_sql <- glue::glue("SELECT * FROM `{PROJECT_ID}.{MY_DATASET}.{TABLE_NAME}`")

# Execute query
query_job <- bq_project_query(BILLING_PROJECT, full_sql)

# Download results
# For large tables, bq_table_download handles pagination automatically
cat("Query complete. Downloading results...\n")

full_data <- bq_table_download(
  query_job,
  n_max = Inf,           # Download all rows
  page_size = 10000      # Rows per page (adjust if memory issues)
)

elapsed <- difftime(Sys.time(), start_time, units = "mins")

cat("\nDownload complete!\n")
cat("Rows downloaded:", format(nrow(full_data), big.mark = ","), "\n")
cat("Time elapsed:", round(elapsed, 1), "minutes\n\n")

# =============================================================================
# STEP 5: SAVE TO CSV
# =============================================================================

cat("=" %>% rep(60) %>% paste(collapse = ""), "\n")
cat("STEP 5: Saving to CSV\n")
cat("=" %>% rep(60) %>% paste(collapse = ""), "\n\n")

# Ensure output directory exists
output_dir <- dirname(OUTPUT_FILE)
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

cat("Writing to:", OUTPUT_FILE, "\n")

write_csv(full_data, OUTPUT_FILE)

file_size_mb <- file.info(OUTPUT_FILE)$size / 1e6

cat("File saved successfully!\n")
cat("File size:", round(file_size_mb, 1), "MB\n\n")

# =============================================================================
# SUMMARY
# =============================================================================

cat("=" %>% rep(60) %>% paste(collapse = ""), "\n")
cat("SUMMARY\n")
cat("=" %>% rep(60) %>% paste(collapse = ""), "\n\n")

cat("Table:", paste0(PROJECT_ID, ".", MY_DATASET, ".", TABLE_NAME), "\n")
cat("Rows:", format(nrow(full_data), big.mark = ","), "\n")
cat("Columns:", ncol(full_data), "\n")
cat("Output:", OUTPUT_FILE, "\n")
cat("File size:", round(file_size_mb, 1), "MB\n")
cat("Total time:", round(elapsed, 1), "minutes\n")
