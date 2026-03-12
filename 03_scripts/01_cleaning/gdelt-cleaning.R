# 61-column GDELT 2.0 Events header
gdelt_headers <- c(
  "GLOBALEVENTID","SQLDATE","MonthYear","Year","FractionDate",
  "Actor1Code","Actor1Name","Actor1CountryCode","Actor1KnownGroupCode",
  "Actor1EthnicCode","Actor1Religion1Code","Actor1Religion2Code",
  "Actor1Type1Code","Actor1Type2Code","Actor1Type3Code",
  "Actor2Code","Actor2Name","Actor2CountryCode","Actor2KnownGroupCode",
  "Actor2EthnicCode","Actor2Religion1Code","Actor2Religion2Code",
  "Actor2Type1Code","Actor2Type2Code","Actor2Type3Code",
  "IsRootEvent","EventCode","EventBaseCode","EventRootCode",
  "QuadClass","GoldsteinScale","NumMentions","NumSources","NumArticles",
  "AvgTone","Actor1Geo_Type","Actor1Geo_FullName","Actor1Geo_CountryCode",
  "Actor1Geo_ADM1Code","Actor1Geo_ADM2Code","Actor1Geo_Lat",
  "Actor1Geo_Long","Actor1Geo_FeatureID","Actor2Geo_Type",
  "Actor2Geo_FullName","Actor2Geo_CountryCode","Actor2Geo_ADM1Code",
  "Actor2Geo_ADM2Code","Actor2Geo_Lat","Actor2Geo_Long",
  "Actor2Geo_FeatureID","ActionGeo_Type","ActionGeo_FullName",
  "ActionGeo_CountryCode","ActionGeo_ADM1Code","ActionGeo_ADM2Code",
  "ActionGeo_Lat","ActionGeo_Long","ActionGeo_FeatureID",
  "DATEADDED","SOURCEURL"
)

# Read the tab-delimited file
df <- read.delim("02_data/raw/GDELT2026/Events.CSV", header = FALSE, sep = "\t", quote = "", stringsAsFactors = FALSE)

# Assign headers
colnames(df) <- gdelt_headers

# Write to CSV
write.csv(df, "02_data/processed/gdelt_sample_clean.csv", row.names = FALSE)

mentions_headers <- c(
  "GLOBALEVENTID","EventTimeDate","MentionTimeDate","MentionType",
  "MentionSourceName","MentionIdentifier","SentenceID",
  "Actor1CharOffset","Actor2CharOffset","ActionCharOffset",
  "InRawText","Confidence","MentionDocLen","MentionDocTone",
  "MentionDocTranslationInfo","Extras"
)

df <- read.delim("02_data/raw/GDELT2026/Mentions.CSV",
                 sep = "\t",
                 header = FALSE,
                 quote = "",
                 stringsAsFactors = FALSE)

colnames(df) <- mentions_headers

write.csv(df, "02_data/processed/GDELT_Sample_Mentions_Clean.csv", row.names = FALSE)


### GDELT Checking Country Codes
library(countrycode)
library(tidyverse)

# Load your export
data <- read_csv("02_data/processed/GPI2026/gdelt_country_month.csv")
acled <- read_csv("02_data/processed/GPI2026/acled_monthly_deaths.csv")
colnames(acled)
head(acled)

library(countrycode)
manual_fixes <- tribble(
  ~fips,  ~iso3c,        ~entity_name,
  "GZ",   "PSE",         "Gaza Strip",
  "KV",   "XKX",         "Kosovo",
  "OD",   "SSD",         "South Sudan",
  "RB",   "SRB",         "Serbia",
  "RN",   "MAF",         "Saint Martin",
  "YI",   "YEM",         "Yemen",
  "OS",   "AUS",         "Coral Sea Islands",   # Australian territory
  "WQ",   "UMI",         "Wake Island",         # US minor outlying islands
  "DQ",   "UMI",         "Jarvis Island",       # US minor outlying islands
  "JQ",   "UMI",         "Johnston Atoll",      # US minor outlying islands
  "OC",   "OPEN_SEA",    "Open Sea",            # no sovereign territory
  "PF",   "PARACEL",     "Paracel Islands",     # disputed, no ISO
  "PG",   "SPRATLY",     "Spratly Islands"      # disputed, no ISO
)

data <- data %>%
  left_join(manual_fixes, by = "fips", suffix = c("", "_manual")) %>%
  mutate(
    iso3c = coalesce(iso3c, iso3c_manual),
    entity_name = coalesce(entity_name, country_name)
  ) %>%
  select(-iso3c_manual, -entity_name_manual)

# Verify nothing is silently unmatched
still_missing <- data %>% filter(is.na(iso3c)) %>% count(fips, sort = TRUE)
print(still_missing)

head(data)
options(width = 100)

manual_fixes <- tribble(
  ~fips,  ~iso3c_fix,    ~entity_name,
  "GZ",   "PSE",         "Gaza Strip",
  "KV",   "XKX",         "Kosovo",
  "OD",   "SSD",         "South Sudan",
  "RB",   "SRB",         "Serbia",
  "RN",   "MAF",         "Saint Martin",
  "YI",   "YEM",         "Yemen",
  "OS",   "AUS",         "Coral Sea Islands",
  "WQ",   "UMI",         "Wake Island",
  "DQ",   "UMI",         "Jarvis Island",
  "JQ",   "UMI",         "Johnston Atoll",
  "OC",   "OPEN_SEA",    "Open Sea",
  "PF",   "PARACEL",     "Paracel Islands",
  "PG",   "SPRATLY",     "Spratly Islands"
)

data <- data %>%
  left_join(manual_fixes, by = "fips") %>%
  mutate(iso3c = coalesce(iso3c, iso3c_fix)) %>%
  select(-iso3c_fix, -entity_name)

# Verify
data %>% filter(fips %in% c("GZ", "KV", "OD")) %>% select(fips, iso3c) %>% head(10)

data %>% filter(is.na(iso3c)) %>% count(fips, sort = TRUE)
head(data)