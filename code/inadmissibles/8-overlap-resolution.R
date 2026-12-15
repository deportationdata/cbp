# use UTC for source clock times, source time zone is unspecified
Sys.setenv(TZ = "UTC")

# load packages
library(tidyverse)
library(arrow)
library(fs)
library(DBI)
library(duckdb)


# paths
dataset_dir <- "data/inadmissibles"
processed_dir <- file.path(dataset_dir, "processed")
intermediate_dir <- file.path(processed_dir, "intermediate")
metadata_dir <- file.path(dataset_dir, "metadata")

collapsed_dir <- file.path(
  intermediate_dir,
  "ofo-inadmissibles-collapsed"
)

collapsed_parts_dir <- file.path(collapsed_dir, "parts")
release_parts_path <- file.path(collapsed_dir, "release-parts.parquet")

inadmissibles_all_cols_path <- file.path(
  intermediate_dir,
  "ofo-inadmissibles-final-all-cols.parquet"
)

resolution_audit_path <- file.path(
  metadata_dir,
  "ofo-inadmissibles-overlap-resolution.parquet"
)

# check inputs
if (!dir_exists(collapsed_parts_dir) || !file_exists(release_parts_path)) {
  stop("Collapsed inadmissibles dataset is missing. Run step 7 first.")
}

#### Manual overlap decisions ####
include_parts <- character()
fallback_parts <- character()

#### Rank metadata ####

parts_metadata <- read_parquet(release_parts_path)

# remove paths, extensions, and the inventory position prefix
normalize_part <- function(x) {
  x |>
    basename() |>
    str_remove(regex("\\.parquet$", ignore_case = TRUE)) |>
    str_replace_all("[\u2212\u2013\u2014]", "-") |>
    str_remove("^[0-9]+-") |>
    str_to_lower()
}

# add cols to parts_metadata
parts_metadata <- parts_metadata |>
  mutate(
    part_key = normalize_part(part_file),
    date_span_days = as.integer(
      as.Date(max_date) - as.Date(min_date)
    ) + 1L
  )

# confirm all specified parts were found
manual_parts <- c(include_parts, fallback_parts)
manual_keys <- normalize_part(manual_parts)

missing_parts <- setdiff(
  manual_keys,
  parts_metadata$part_key
)

if (length(missing_parts) > 0) {
  print(missing_parts)
  stop("Some manually specified part names were not found.")
}

ambiguous_parts <- parts_metadata |>
  filter(part_key %in% manual_keys) |>
  group_by(part_key) |>
  filter(n() > 1) |>
  ungroup() |>
  select(part_file, source_file, source_sheet)

if (nrow(ambiguous_parts) > 0) {
  print(ambiguous_parts, n = Inf)
  stop("Some manually specified part names matched multiple sources.")
}

# rank priority
parts_metadata <- parts_metadata |>
  mutate(
    priority = case_when(
      part_key %in% normalize_part(include_parts) ~ 1L,
      part_key %in% normalize_part(fallback_parts) ~ 2L,
      TRUE ~ 3L
    )
  )

# priority override on a part applies to entire linked release
ranked_releases <- parts_metadata |>
  group_by(release_id) |>
  summarize(
    min_date = min(min_date),
    max_date = max(max_date),
    date_span_days = as.integer(max_date - min_date) + 1L,
    priority = min(priority),
    .groups = "drop"
  )

con <- dbConnect(duckdb())

dbExecute(con, "SET TimeZone = 'UTC'")
dbExecute(con, "SET threads = 2")
dbExecute(con, "SET preserve_insertion_order = false")

collapsed_sql <- as.character(
  dbQuoteString(con, file.path(collapsed_parts_dir, "*.parquet"))
)

final_sql <- as.character(
  dbQuoteString(con, inadmissibles_all_cols_path)
)

# convert ISO timestamps and Excel serials for final sorting
dbExecute(
  con,
  paste0(
    "CREATE TEMP VIEW inadmissibles_dated AS ",
    "SELECT *, CAST(_event_datetime AS DATE) AS _event_date FROM (",
    "SELECT *, COALESCE(",
    "TRY_CAST(event_datetime AS TIMESTAMPTZ), ",
    "CAST(TRY_STRPTIME(CAST(event_datetime AS VARCHAR), ",
    "['%m/%d/%Y %H:%M:%S', '%m/%d/%Y', '%m/%d/%y']) AS TIMESTAMPTZ), ",
    "TIMESTAMPTZ '1899-12-30 00:00:00+00' + ",
    "to_microseconds(TRY_CAST(TRY_CAST(event_datetime AS DOUBLE) * 86400000000 AS BIGINT))",
    ") AS _event_datetime ",
    "FROM read_parquet(", collapsed_sql, ")",
    ")"
  )
)

dbWriteTable(con, "ranked_releases", ranked_releases, temporary = TRUE)
dbWriteTable(con, "ranked_parts", parts_metadata |>
  select(part_file, source_file, source_sheet, release_id, min_date, max_date, date_span_days),
  temporary = TRUE
)

#### Select sources ####
# count observed dates
dbExecute(
  con,
  "
  CREATE TEMP TABLE source_dates AS
  SELECT DISTINCT
    source_file,
    source_sheet,
    _event_date AS event_date
  FROM inadmissibles_dated
  WHERE _event_date IS NOT NULL
  "
)

# assign coverage based on part date range and assigned priorities
dbExecute(
  con,
  "
  CREATE TEMP TABLE selected_part_intervals AS

  WITH boundaries AS (
    SELECT min_date AS start_date FROM ranked_releases
    UNION
    SELECT max_date + 1 AS start_date FROM ranked_releases
  ),

  intervals AS (
    SELECT
      start_date,
      LEAD(start_date) OVER (ORDER BY start_date) AS end_date
    FROM boundaries
  )

  SELECT p.release_id, i.start_date, i.end_date
  FROM intervals AS i
  INNER JOIN ranked_releases AS p
    ON i.start_date BETWEEN p.min_date AND p.max_date
  WHERE i.end_date IS NOT NULL
  QUALIFY ROW_NUMBER() OVER (
    PARTITION BY i.start_date
    ORDER BY p.priority ASC, p.date_span_days DESC, p.release_id ASC
  ) = 1
  "
)

#### Resolve overlaps ####

original_rows <- dbGetQuery(
  con,
  "SELECT COUNT(*) AS n FROM inadmissibles_dated"
) |>
  pull(n)

missing_event_dates <- dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM inadmissibles_dated
  WHERE _event_date IS NULL
  "
) |>
  pull(n)

if (missing_event_dates > 0) {
  warning(
    missing_event_dates,
    " rows without event dates will be excluded."
  )
}

# keep rows from source assigned to each interval
resolution_query <- paste0(
  "COPY (",
  "\n SELECT data.* EXCLUDE (_event_date, _event_datetime, release_id)",
  "\n FROM inadmissibles_dated AS data",
  "\n INNER JOIN selected_part_intervals AS selected",
  "\n   ON data.release_id = selected.release_id",
  "\n   AND data._event_date >= selected.start_date",
  "\n   AND data._event_date < selected.end_date",
  "\n ORDER BY data._event_datetime ASC NULLS LAST",
  "\n)",
  "\nTO ",
  final_sql,
  " (",
  "\n FORMAT parquet,",
  "\n COMPRESSION snappy,",
  "\n USE_TMP_FILE true",
  "\n)"
)

dbExecute(con, resolution_query)

final_rows <- dbGetQuery(
  con,
  paste0(
    "SELECT COUNT(*) AS n FROM read_parquet(",
    final_sql,
    ")"
  )
) |>
  pull(n)

#### Create resolution audit ####

resolution_audit <- dbGetQuery(
  con,
  "
  SELECT
    p.part_file,
    p.source_file,
    p.source_sheet,
    p.min_date,
    p.max_date,
    p.date_span_days,
    p.release_id,
    r.priority,

    COUNT(d.event_date) AS available_dates,
    COUNT(s.start_date) AS selected_dates

  FROM ranked_parts AS p
  INNER JOIN ranked_releases AS r ON p.release_id = r.release_id

  LEFT JOIN source_dates AS d
    ON p.source_file IS NOT DISTINCT FROM d.source_file
    AND p.source_sheet IS NOT DISTINCT FROM d.source_sheet

  LEFT JOIN selected_part_intervals AS s
    ON p.release_id = s.release_id
    AND d.event_date >= s.start_date
    AND d.event_date < s.end_date

  GROUP BY
    p.part_file,
    p.source_file,
    p.source_sheet,
    p.min_date,
    p.max_date,
    p.date_span_days,
    p.release_id,
    r.priority

  ORDER BY
    p.min_date,
    p.part_file
  "
) |>
  as_tibble() |>
  mutate(
    excluded_dates = available_dates - selected_dates,
    retained = selected_dates > 0
  )

write_parquet(
  resolution_audit,
  resolution_audit_path
)

# results
cat(
  "\nParts examined:", nrow(parts_metadata),
  "\nReleases ranked:", nrow(ranked_releases),
  "\nParts contributing records:", sum(resolution_audit$retained),
  "\nRows before overlap resolution:", original_rows,
  "\nRows after resolution:", final_rows,
  "\nRows excluded:", original_rows - final_rows,
  "\nRows without event dates:", missing_event_dates,
  "\nFinal dataset:", inadmissibles_all_cols_path,
  "\nResolution audit:", resolution_audit_path,
  "\n"
)

print(
  resolution_audit,
  n = Inf
)

dbDisconnect(con, shutdown = TRUE)

# END
