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

inadmissibles_cleaned_path <- file.path(
  intermediate_dir,
  "ofo-inadmissibles-cleaned.parquet"
)

inadmissibles_all_cols_path <- file.path(
  intermediate_dir,
  "ofo-inadmissibles-final-all-cols.parquet"
)

parts_metadata_path <- file.path(
  metadata_dir,
  "parts-metadata.parquet"
)

resolution_audit_path <- file.path(
  metadata_dir,
  "ofo-inadmissibles-overlap-resolution.parquet"
)

# check inputs
if (!file_exists(inadmissibles_cleaned_path)) {
  stop("Cleaned inadmissibles dataset does not exist.")
}

if (!file_exists(parts_metadata_path)) {
  stop("Parts metadata does not exist.")
}

#### Collapse duplicate subjects ####

# duplicate row belongs to previous non-duplicate row
collapse_duplicate_subjects <- function(data) {
  source_rows <- suppressWarnings(as.integer(data$source_row))
  if (anyNA(source_rows) || anyDuplicated(source_rows)) {
    stop("Missing or repeated source_row values. Rebuild parts and rerun steps 5 and 6.")
  }

  data <- data[order(source_rows), ]
  # standardize duplicate_subject_indicator formatting
  flag <- str_to_upper(str_squish(as.character(data$duplicate_subject_indicator)))
  is_duplicate <- flag %in% c(
    "Y",
    "DUPLICATE SUBJECT TO PREVIOUS ROW",
    "DUPLICATE SUBJECT TO PREVIOUS ROW OF DATA",
    "DUPLICATE SUBJECT TO PREVIOUS ROW OF DATA."
  )
  
  # group keeper rows via cumsum
  keeper_row <- cumsum(!is_duplicate)
  if (any(keeper_row == 0L)) {
    stop("A flagged duplicate appears before its keeper in the source sheet.")
  }
  # subset 
  keepers <- data[!is_duplicate, ]
  
  # columns to collapse
  merge_columns <- c("city", "country", "statute_charge")
  # separate by ;
  merge_values <- function(x) {
    values <- unique(str_trim(as.character(x)))
    values <- values[!is.na(values) & values != ""]
    if (length(values) == 0L) NA_character_ else paste(values, collapse = "; ")
  }

  affected <- keeper_row %in% keeper_row[is_duplicate]
  merged <- data[affected, merge_columns] |>
    mutate(keeper = keeper_row[affected]) |>
    group_by(keeper) |>
    summarize(across(all_of(merge_columns), merge_values), .groups = "drop")

  keepers[merged$keeper, merge_columns] <- merged[merge_columns]
  stopifnot(nrow(keepers) == sum(!is_duplicate))
  keepers
}

cleaned <- open_dataset(inadmissibles_cleaned_path, format = "parquet")
source_columns <- c("source_file", "source_sheet")
required_columns <- c(
  source_columns, "source_row", "event_datetime", "duplicate_subject_indicator",
  "city", "country", "statute_charge"
)

missing_columns <- setdiff(required_columns, names(cleaned))
if (length(missing_columns) > 0) {
  stop(
    "Cleaned dataset is missing required columns: ",
    paste(missing_columns, collapse = ", "),
    ". Rebuild parts with source_row and rerun steps 5 and 6."
  )
}

included_sources <- cleaned |>
  select(all_of(source_columns)) |>
  distinct() |>
  collect()

if (nrow(included_sources) == 0L || anyNA(included_sources)) {
  stop("Cleaned data must contain rows with a source file and sheet.")
}

# process sheets one by one
collapsed_dir <- tempfile("inadmissibles-collapsed-")
dir_create(collapsed_dir)
duplicate_rows <- 0
for (i in seq_len(nrow(included_sources))) {
  file <- included_sources$source_file[i]
  sheet <- included_sources$source_sheet[i]
  data <- cleaned |>
    filter(source_file == !!file, source_sheet == !!sheet) |>
    collect()

  collapsed <- tryCatch(
    collapse_duplicate_subjects(data),
    error = function(e) {
      stop(file, " / ", sheet, ": ", conditionMessage(e), call. = FALSE)
    }
  )
  duplicate_rows <- duplicate_rows + nrow(data) - nrow(collapsed)
  write_parquet(collapsed, file.path(collapsed_dir, paste0(i, ".parquet")))
}

#### Manual overlap decisions ####
include_parts <- character()
fallback_parts <- character()

con <- dbConnect(duckdb())

dbExecute(con, "SET TimeZone = 'UTC'")
dbExecute(con, "SET threads = 2")
dbExecute(con, "SET preserve_insertion_order = false")

collapsed_sql <- as.character(
  dbQuoteString(con, file.path(collapsed_dir, "*.parquet"))
)

final_sql <- as.character(
  dbQuoteString(con, inadmissibles_all_cols_path)
)

# Convert ISO timestamps and Excel serials for interval selection and final sorting.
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

#### Rank metadata ####

parts_metadata <- read_parquet(parts_metadata_path) |>
  semi_join(
    included_sources,
    by = c("source_file", "source_sheet")
  )

# check metadata exists for all sources
unmatched_sources <- included_sources |>
  anti_join(
    parts_metadata,
    by = c("source_file", "source_sheet")
  )

if (nrow(unmatched_sources) > 0) {
  print(unmatched_sources, n = Inf)
  stop("Some sources could not be matched to metadata.")
}

# each source/sheet should identify one part
duplicate_sources <- parts_metadata |>
  count(source_file, source_sheet) |>
  filter(n > 1)

if (nrow(duplicate_sources) > 0) {
  print(duplicate_sources, n = Inf)
  stop("Duplicate source/sheet entries in metadata.")
}

if (anyNA(parts_metadata$min_date) ||
    anyNA(parts_metadata$max_date)) {
  stop("Some parts are missing date-span metadata.")
}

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

# store rankings in DuckDB
dbWriteTable(
  con,
  "ranked_parts",
  parts_metadata |>
    select(
      part_file,
      source_file,
      source_sheet,
      min_date,
      max_date,
      date_span_days,
      priority
    ),
  temporary = TRUE,
  overwrite = TRUE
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
    SELECT min_date AS start_date FROM ranked_parts
    UNION
    SELECT max_date + 1 AS start_date FROM ranked_parts
  ),

  intervals AS (
    SELECT
      start_date,
      LEAD(start_date) OVER (ORDER BY start_date) AS end_date
    FROM boundaries
  )

  SELECT p.source_file, p.source_sheet, i.start_date, i.end_date
  FROM intervals AS i
  INNER JOIN ranked_parts AS p
    ON i.start_date BETWEEN p.min_date AND p.max_date
  WHERE i.end_date IS NOT NULL
  QUALIFY ROW_NUMBER() OVER (
    PARTITION BY i.start_date
    ORDER BY p.priority ASC, p.date_span_days DESC, p.part_file ASC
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

# Keep rows from the source assigned to each interval, earliest first.
resolution_query <- paste0(
  "COPY (",
  "\n SELECT data.* EXCLUDE (_event_date, _event_datetime)",
  "\n FROM inadmissibles_dated AS data",
  "\n INNER JOIN selected_part_intervals AS selected",
  "\n   ON data.source_file IS NOT DISTINCT FROM selected.source_file",
  "\n   AND data.source_sheet IS NOT DISTINCT FROM selected.source_sheet",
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
    p.priority,

    COUNT(d.event_date) AS available_dates,
    COUNT(s.start_date) AS selected_dates

  FROM ranked_parts AS p

  LEFT JOIN source_dates AS d
    ON p.source_file IS NOT DISTINCT FROM d.source_file
    AND p.source_sheet IS NOT DISTINCT FROM d.source_sheet

  LEFT JOIN selected_part_intervals AS s
    ON d.source_file IS NOT DISTINCT FROM s.source_file
    AND d.source_sheet IS NOT DISTINCT FROM s.source_sheet
    AND d.event_date >= s.start_date
    AND d.event_date < s.end_date

  GROUP BY
    p.part_file,
    p.source_file,
    p.source_sheet,
    p.min_date,
    p.max_date,
    p.date_span_days,
    p.priority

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
  "\nParts contributing records:", sum(resolution_audit$retained),
  "\nDuplicate rows collapsed:", duplicate_rows,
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
dir_delete(collapsed_dir)

# END
