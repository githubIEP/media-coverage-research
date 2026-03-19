--------------------
--- Queries for Google BigQuery Platform to retrieve GDELT data. Available for Events, Mentions, and GKG Data sets.
--- SAMPLE QUERIES, that is, queries to get SAMPLES of the GDELT data (three month periods)


--- Level 1 (country/month/CAMEO aggregate)

WITH conflict_events AS (
  SELECT
    GLOBALEVENTID,
    ActionGeo_CountryCode             AS country_code,
    CAST(MonthYear AS STRING)         AS year_month,
    EventRootCode,
    GoldsteinScale,
    QuadClass
  FROM `gdelt-bq.gdeltv2.events_partitioned`
  WHERE (
      (_PARTITIONTIME BETWEEN TIMESTAMP('2016-06-01') AND TIMESTAMP('2016-07-01')
        AND SQLDATE BETWEEN 20160601 AND 20160630)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2019-06-01') AND TIMESTAMP('2019-07-01')
        AND SQLDATE BETWEEN 20190601 AND 20190630)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2022-06-01') AND TIMESTAMP('2022-07-01')
        AND SQLDATE BETWEEN 20220601 AND 20220630)
    )
    AND EventRootCode IN ('14', '18', '19', '20')
    AND ActionGeo_CountryCode IS NOT NULL
    AND ActionGeo_CountryCode != ''
),

event_mentions AS (
  SELECT
    GLOBALEVENTID,
    MentionIdentifier,
    Confidence,
    MentionDocTone,
    REGEXP_EXTRACT(MentionIdentifier, r'https?://(?:www\.)?([^/]+)') AS source_domain
  FROM `gdelt-bq.gdeltv2.eventmentions_partitioned`
  WHERE (
      (_PARTITIONTIME BETWEEN TIMESTAMP('2016-06-01') AND TIMESTAMP('2016-07-01')
        AND EventTimeDate BETWEEN 20160601000000 AND 20160630235959)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2019-06-01') AND TIMESTAMP('2019-07-01')
        AND EventTimeDate BETWEEN 20190601000000 AND 20190630235959)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2022-06-01') AND TIMESTAMP('2022-07-01')
        AND EventTimeDate BETWEEN 20220601000000 AND 20220630235959)
    )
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
  COUNT(DISTINCT GLOBALEVENTID)         AS distinct_event_count,
  COUNT(DISTINCT MentionIdentifier)     AS total_articles,
  COUNT(DISTINCT source_domain)         AS unique_source_count,
  AVG(GoldsteinScale)                   AS avg_goldstein,
  AVG(MentionDocTone)                   AS avg_tone
FROM joined
GROUP BY 1, 2, 3
ORDER BY country_code, year_month;
---------------------------
--- Level 2 (Same CTE as Level 1, but with different select statement.)
--- If you can manage to save your tables (CTEs) in BigQuery, try to do so to avoid rerunning.
WITH conflict_events AS (
  SELECT
    GLOBALEVENTID,
    ActionGeo_CountryCode             AS country_code,
    CAST(MonthYear AS STRING)         AS year_month,
    EventRootCode,
    GoldsteinScale,
    QuadClass
  FROM `gdelt-bq.gdeltv2.events_partitioned`
  WHERE (
      (_PARTITIONTIME BETWEEN TIMESTAMP('2016-06-01') AND TIMESTAMP('2016-07-01')
        AND SQLDATE BETWEEN 20160601 AND 20160630)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2019-06-01') AND TIMESTAMP('2019-07-01')
        AND SQLDATE BETWEEN 20190601 AND 20190630)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2022-06-01') AND TIMESTAMP('2022-07-01')
        AND SQLDATE BETWEEN 20220601 AND 20220630)
    )
    AND EventRootCode IN ('14', '18', '19', '20')
    AND ActionGeo_CountryCode IS NOT NULL
    AND ActionGeo_CountryCode != ''
),

event_mentions AS (
  SELECT
    GLOBALEVENTID,
    MentionIdentifier,
    Confidence,
    MentionDocTone,
    REGEXP_EXTRACT(MentionIdentifier, r'https?://(?:www\.)?([^/]+)') AS source_domain
  FROM `gdelt-bq.gdeltv2.eventmentions_partitioned`
  WHERE (
      (_PARTITIONTIME BETWEEN TIMESTAMP('2016-06-01') AND TIMESTAMP('2016-07-01')
        AND EventTimeDate BETWEEN 20160601000000 AND 20160630235959)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2019-06-01') AND TIMESTAMP('2019-07-01')
        AND EventTimeDate BETWEEN 20190601000000 AND 20190630235959)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2022-06-01') AND TIMESTAMP('2022-07-01')
        AND EventTimeDate BETWEEN 20220601000000 AND 20220630235959)
    )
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
  source_domain,
  COUNT(DISTINCT MentionIdentifier)     AS articles_by_domain,
  COUNT(DISTINCT GLOBALEVENTID)         AS events_covered_by_domain,
  AVG(Confidence)                       AS avg_confidence,
  AVG(MentionDocTone)                   AS avg_tone
FROM joined
GROUP BY 1, 2, 3, 4
ORDER BY country_code, year_month, articles_by_domain DESC;

------------------------
--- GKG Query
SELECT
  REGEXP_EXTRACT(
    SPLIT(V2Locations, ';')[OFFSET(0)],
    r'[^#]+#[^#]+#([A-Z]{2})#'
  )                                     AS country_code,
  SUBSTR(CAST(DATE AS STRING), 1, 6)    AS year_month,
  COUNT(DISTINCT GKGRECORDID)           AS articles_conflict_gkg,
  COUNTIF(V2Themes LIKE '%ARMED_CONFLICT%') AS n_armed_conflict,
  COUNTIF(V2Themes LIKE '%KILL%')           AS n_kill,
  COUNTIF(V2Themes LIKE '%MILITARY%')       AS n_military,
  COUNTIF(V2Themes LIKE '%TERROR%')         AS n_terror
FROM `gdelt-bq.gdeltv2.gkg`
WHERE (
    (DATE BETWEEN 20160601000000 AND 20160630235959)
    OR (DATE BETWEEN 20190601000000 AND 20190630235959)
    OR (DATE BETWEEN 20220601000000 AND 20220630235959)
  )
  AND (
    V2Themes LIKE '%ARMED_CONFLICT%'
    OR V2Themes LIKE '%KILL%'
    OR V2Themes LIKE '%MILITARY%'
    OR V2Themes LIKE '%TERROR%'
  )
  AND V2Locations IS NOT NULL
GROUP BY 1, 2
HAVING country_code IS NOT NULL
ORDER BY country_code, year_month;

----------------
--- SAMPLE QUERIES FOR 'articles_total'

--- EVENTS
-- articles_total using NumArticles — no mentions join needed
-- Much cheaper: events table only, no join
SELECT
  ActionGeo_CountryCode                   AS country_code,
  CAST(MonthYear AS STRING)               AS year_month,
  SUM(NumArticles)                        AS articles_total
FROM `gdelt-bq.gdeltv2.events_partitioned`
WHERE (
    (_PARTITIONTIME BETWEEN TIMESTAMP('2016-06-01') AND TIMESTAMP('2016-07-01')
      AND SQLDATE BETWEEN 20160601 AND 20160630)
    OR
    (_PARTITIONTIME BETWEEN TIMESTAMP('2019-06-01') AND TIMESTAMP('2019-07-01')
      AND SQLDATE BETWEEN 20190601 AND 20190630)
    OR
    (_PARTITIONTIME BETWEEN TIMESTAMP('2022-06-01') AND TIMESTAMP('2022-07-01')
      AND SQLDATE BETWEEN 20220601 AND 20220630)
  )
  AND ActionGeo_CountryCode IS NOT NULL
  AND ActionGeo_CountryCode != ''
  -- NO EventRootCode filter — all events all topics
GROUP BY 1, 2
ORDER BY country_code, year_month;

------ GKG
SELECT
  country_code,
  year_month,
  COUNT(DISTINCT GKGRECORDID)               AS articles_total
FROM (
  SELECT
    GKGRECORDID,
    REGEXP_EXTRACT(
      SPLIT(V2Locations, ';')[OFFSET(0)],
      r'[^#]+#[^#]+#([A-Z]{2})#'
    )                                       AS country_code,
    SUBSTR(CAST(DATE AS STRING), 1, 6)      AS year_month
  FROM `gdelt-bq.gdeltv2.gkg_partitioned`
  WHERE (
      (_PARTITIONTIME BETWEEN TIMESTAMP('2016-06-01') AND TIMESTAMP('2016-07-01')
        AND DATE BETWEEN 20160601000000 AND 20160630235959)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2019-06-01') AND TIMESTAMP('2019-07-01')
        AND DATE BETWEEN 20190601000000 AND 20190630235959)
      OR
      (_PARTITIONTIME BETWEEN TIMESTAMP('2022-06-01') AND TIMESTAMP('2022-07-01')
        AND DATE BETWEEN 20220601000000 AND 20220630235959)
    )
    AND V2Locations IS NOT NULL
)
WHERE country_code IS NOT NULL              -- filters BEFORE grouping
GROUP BY 1, 2
ORDER BY country_code, year_month;


-- COMPLETE QUERY

WITH conflict_events AS (
  SELECT
    GLOBALEVENTID,
    ActionGeo_CountryCode                         AS country_code,
    CAST(MonthYear AS STRING)                     AS year_month,
    EventRootCode,
    GoldsteinScale,
    QuadClass
  FROM `gdelt-bq.gdeltv2.events_partitioned`
  WHERE
    _PARTITIONTIME BETWEEN TIMESTAMP('2015-01-01') AND TIMESTAMP('2024-12-31')
    AND SQLDATE BETWEEN 20150101 AND 20241231
    AND EventRootCode IN ('14', '18', '19', '20')
    AND ActionGeo_CountryCode IS NOT NULL
    AND ActionGeo_CountryCode != ''
),

event_mentions AS (
  SELECT
    GLOBALEVENTID,
    MentionIdentifier,
    Confidence,
    MentionDocTone,
    REGEXP_EXTRACT(MentionIdentifier, r'https?://(?:www\.)?([^/]+)') AS source_domain
  FROM `gdelt-bq.gdeltv2.eventmentions_partitioned`
  WHERE
    _PARTITIONTIME BETWEEN TIMESTAMP('2015-01-01') AND TIMESTAMP('2024-12-31')
    AND EventTimeDate BETWEEN 20150101000000 AND 20241231235959
),

joined AS (
  SELECT
    e.country_code,
    e.year_month,
    e.EventRootCode,
    e.GoldsteinScale,
    e.QuadClass,
    e.GLOBALEVENTID,
    m.source_domain,
    m.MentionIdentifier,
    m.Confidence,
    m.MentionDocTone
  FROM conflict_events e
  LEFT JOIN event_mentions m ON e.GLOBALEVENTID = m.GLOBALEVENTID
)

-- Level 1: country/month/CAMEO aggregate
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
ORDER BY country_code, year_month;