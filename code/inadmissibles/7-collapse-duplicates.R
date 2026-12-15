# use UTC for source clock times, source time zone is unspecified
Sys.setenv(TZ = "UTC")

# load packages
library(tidyverse)
library(arrow)
library(fs)


# paths
dataset_dir <- "data/inadmissibles"
processed_dir <- file.path(dataset_dir, "processed")
intermediate_dir <- file.path(processed_dir, "intermediate")
metadata_dir <- file.path(dataset_dir, "metadata")

inadmissibles_cleaned_path <- file.path(
  intermediate_dir,
  "ofo-inadmissibles-cleaned.parquet"
)

collapsed_dir <- file.path(
  intermediate_dir,
  "ofo-inadmissibles-collapsed"
)

parts_metadata_path <- file.path(
  metadata_dir,
  "parts-metadata.parquet"
)

# check inputs
if (!file_exists(inadmissibles_cleaned_path)) {
  stop("Cleaned inadmissibles dataset does not exist.")
}

if (!file_exists(parts_metadata_path)) {
  stop("Parts metadata does not exist.")
}

#### Collapse duplicate subjects ####

# Interpret both the raw workbook flags and the logical values from cleaning.
duplicate_flags <- function(data) {
  flag <- str_to_upper(str_squish(as.character(data$duplicate_subject_indicator)))
  str_remove(flag, "[.]$") %in% c(
    "TRUE", "T", "YES", "Y", "1",
    "DUPLICATE SUBJECT TO PREVIOUS ROW",
    "DUPLICATE SUBJECT TO PREVIOUS ROW OF DATA"
  )
}

# Each duplicate belongs to the preceding unflagged row in release order.
collapse_duplicate_subjects <- function(data, is_duplicate) {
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

#### Match source sheets to parts ####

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

#### Link split releases ####

# These annual workbooks use numbered filenames for successive parts of a release.
split_name <- str_match(
  str_to_lower(parts_metadata$source_file),
  "^cy_([0-9]{4})_part_?([0-9]+)_ofo_inadmissibles_redacted[.]xlsx$"
)

parts_metadata <- parts_metadata |>
  mutate(
    part_number = as.integer(split_name[, 3]),
    release_id = if_else(
      is.na(part_number),
      paste0("part:", part_file),
      paste0("split:cy_", split_name[, 2])
    )
  ) |>
  arrange(release_id, part_number)

split_releases <- parts_metadata |>
  filter(!is.na(part_number)) |>
  group_split(release_id)

for (release in split_releases) {
  gap_days <- as.integer(tail(release$min_date, -1) - head(release$max_date, -1))
  if (!identical(release$part_number, seq_len(nrow(release))) ||
      any(gap_days < 0L | gap_days > 1L)) {
    stop("Cannot verify consecutive parts and date coverage for ", release$release_id[1], ".")
  }
}

# Carry only the trailing duplicate group into the next part of a linked release.
staging_dir <- tempfile("inadmissibles-collapsed-", tmpdir = intermediate_dir)
staging_parts_dir <- file.path(staging_dir, "parts")
dir_create(staging_parts_dir)
input_rows <- 0
duplicate_rows <- 0
output_rows <- 0
pending <- NULL
for (i in seq_len(nrow(parts_metadata))) {
  part <- parts_metadata[i, ]
  file <- part$source_file
  sheet <- part$source_sheet
  data <- cleaned |>
    filter(source_file == !!file, source_sheet == !!sheet) |>
    collect()

  source_rows <- suppressWarnings(as.integer(data$source_row))
  if (anyNA(source_rows) || anyDuplicated(source_rows)) {
    stop(file, " / ", sheet, ": missing or repeated source_row values. Rebuild steps 4–6.")
  }
  data <- data[order(source_rows), ]
  is_duplicate <- duplicate_flags(data)
  input_rows <- input_rows + nrow(data)
  duplicate_rows <- duplicate_rows + sum(is_duplicate)

  if (is_duplicate[1]) {
    # A leading run can only continue a linked part and must match its event timestamp.
    leading <- cumsum(!is_duplicate) == 0L
    previous_time <- if (is.null(pending)) NA else pending$event_datetime[1]
    if (is.na(previous_time) || !nzchar(str_trim(as.character(previous_time))) ||
        !all(data$event_datetime[leading] %in% previous_time)) {
      stop(file, " / ", sheet, ": leading duplicates have no verified keeper in the previous part.")
    }
  }

  if (!is.null(pending)) {
    is_duplicate <- c(duplicate_flags(pending), is_duplicate)
    data <- bind_rows(pending, data)
  }
  pending <- NULL

  if (i < nrow(parts_metadata) && part$release_id == parts_metadata$release_id[i + 1L]) {
    trailing <- seq_len(nrow(data)) >= tail(which(!is_duplicate), 1)
    pending <- data[trailing, ]
    data <- data[!trailing, ]
    is_duplicate <- is_duplicate[!trailing]
  }

  collapsed <- collapse_duplicate_subjects(data, is_duplicate)
  collapsed$release_id <- rep(part$release_id, nrow(collapsed))
  output_rows <- output_rows + nrow(collapsed)
  write_parquet(collapsed, file.path(staging_parts_dir, paste0(i, ".parquet")))
}

stopifnot(output_rows == input_rows - duplicate_rows)

# Save the part membership and date spans for overlap resolution.
write_parquet(
  parts_metadata |> select(part_file, source_file, source_sheet, release_id, min_date, max_date),
  file.path(staging_dir, "release-parts.parquet")
)

# Publish the rows and metadata together after the collapse succeeds.
previous_dir <- tempfile("inadmissibles-collapsed-previous-", tmpdir = intermediate_dir)
if (dir_exists(collapsed_dir)) {
  file_move(collapsed_dir, previous_dir)
}
tryCatch(
  file_move(staging_dir, collapsed_dir),
  error = function(e) {
    if (dir_exists(previous_dir)) {
      file_move(previous_dir, collapsed_dir)
    }
    stop(e)
  }
)
if (dir_exists(previous_dir)) {
  dir_delete(previous_dir)
}

cat(
  "\nInput rows:", input_rows,
  "\nDuplicate rows collapsed:", duplicate_rows,
  "\nRows after duplicate collapse:", output_rows,
  "\nCollapsed dataset:", collapsed_dir,
  "\n"
)

# END
