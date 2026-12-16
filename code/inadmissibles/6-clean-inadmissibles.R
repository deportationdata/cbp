# use UTC for source clock times, source time zone is unspecified
Sys.setenv(TZ = "UTC")

# load packages
library(tidyverse)

# paths
dataset_dir <- "data/inadmissibles"
processed_dir <- file.path(dataset_dir, "processed")
intermediate_dir <- file.path(processed_dir, "intermediate")

inadmissibles_stacked_path <- file.path(
  intermediate_dir,
  "ofo-inadmissibles-stacked.parquet"
)

inadmissibles_cleaned_path <- file.path(
  intermediate_dir,
  "ofo-inadmissibles-cleaned.parquet"
)

inadmissibles <- arrow::read_parquet(inadmissibles_stacked_path)
stacked_columns <- names(inadmissibles)
stacked_rows <- nrow(inadmissibles)

cat(
  "\nRows:",
  stacked_rows,
  "\nColumns:",
  length(stacked_columns),
  "\n"
)

#### Column order ####

column_order <- c(
  # event timing
  "event_datetime",
  "calendar_year",
  "calendar_month_year",
  "calendar_month_name",
  
  # case / custody timing
  "custody_out_datetime",
  "custody_out_datetime_2",
  
  # location / processing office
  "north_south_indicator",
  "field_office",
  "port_name_code",
  "state",
  "usa_state_code",
  "city",
  "country",
  "mode_of_transportation",
  
  # demographic information
  "age",
  "gender",
  "fmua_uac_indicator",
  "marital_status",
  "citizenship",
  "birth_country",
  
  # destination information
  "us_destination_address",
  "street_name",
  "postal_zip_code",
  
  # family / child information
  "fmua_indicator_derived",
  "uac_indicator_derived",
  
  # immigration / entry status
  "entry_status",
  "event_reason",
  
  # processing indicators
  "credible_fear_indicator",
  
  # disposition / removal
  "disposition",
  "didposition",
  
  # custody transfer
  "transfer_to_group",
  
  # prosecution / referrals
  "presented_to_ausa",
  
  # charges / criminal history
  "statute_charge",
  
  # gang information
  "suspected_gang_affiliation",
  "gang_affiliation_comments",
  
  # event and subject identifiers
  "sigma_event_id",
  "sigma_subject_person_id",
  "subject_afile_number",
  "event_subject_count",
  "duplicate_subject_indicator",
  
  # staff identifiers
  "created_by_hash_id",
  "approving_supervisor_hash_id",
  
  # source information
  "source_file",
  "source_sheet",
  "source_row"
)

# missing cols?
missing_columns <- setdiff(
  column_order,
  stacked_columns
)

if (length(missing_columns) > 0) {
  warning(
    "These desired columns are missing from the stacked dataset: ",
    paste(
      missing_columns,
      collapse = ", "
    )
  )
}

remaining_columns <- setdiff(
  stacked_columns,
  column_order
)

if (length(remaining_columns) > 0) {
  warning(
    "These stacked columns are not included in column_order: ",
    paste(
      remaining_columns,
      collapse = ", "
    )
  )
}

# desired columns first, remaining columns last
final_columns <- c(
  intersect(
    column_order,
    stacked_columns
  ),
  remaining_columns
)

#### Standardize values ####

redaction_b6_pattern <- "\\(\\s*b\\s*\\)\\s*\\(\\s*6\\s*\\)"
redaction_b7c_pattern <- "\\(\\s*b\\s*\\)\\s*\\(\\s*7\\s*\\)\\s*\\(\\s*C\\s*\\)"
redaction_b7e_pattern <- "\\(\\s*b\\s*\\)\\s*\\(\\s*7\\s*\\)\\s*\\(\\s*E\\s*\\)"

# boundary between one complete code and the next (b)
redaction_separator_pattern <- "\\)\\s*[,;]*\\s*\\(b\\)"

missing_text_pattern <- "^(N([.]|[.]? */{1,2} *[.]?|-)?A[.]?|NOT APPLICABLE|NULL|-)$"

clean_string <- function(x) {
  x <- as.character(x)
  x <- gsub(redaction_b6_pattern, "(b)(6)", x, ignore.case = TRUE, perl = TRUE)
  x <- gsub(redaction_b7c_pattern, "(b)(7)(C)", x, ignore.case = TRUE, perl = TRUE)
  x <- gsub(redaction_b7e_pattern, "(b)(7)(E)", x, ignore.case = TRUE, perl = TRUE)
  x <- gsub(redaction_separator_pattern, "), (b)", x, perl = TRUE)
  x <- trimws(gsub("\\s+", " ", x, perl = TRUE), whitespace = "[\\p{Zs}]")
  x[x == "" | grepl(missing_text_pattern, x, ignore.case = TRUE, perl = TRUE)] <- NA_character_
  x
}

# standardize once so audits and conversions use same values
inadmissibles <- inadmissibles |>
  select(all_of(final_columns)) |>
  mutate(across(everything(), clean_string))

#### Audit helpers ####

audit_columns <- function(columns, parse_values) {
  columns <- intersect(columns, stacked_columns)
  if (!length(columns)) {
    return(tibble(column = character(), raw_value = character(), n = integer()))
  }
  
  map_dfr(columns, function(column) {
    values <- inadmissibles[[column]]
    invalid <- !is.na(values) & is.na(parse_values(values))
    tibble(raw_value = values[invalid]) |>
      count(raw_value) |>
      mutate(column = column, .before = 1)
  }) |>
    arrange(desc(n))
}

#### Inspect date and time columns ####

datetime_columns <- c(
  "event_datetime",
  "custody_out_datetime",
  "custody_out_datetime_2"
)

date_columns <- character()

parse_datetime <- function(x) {
  # Excel serials are days since 1899-12-30
  serial <- suppressWarnings(as.numeric(x))
  origin <- as.numeric(as.POSIXct("1899-12-30", tz = "UTC"))
  seconds <- origin + serial * 86400
  
  # keep the source clock time
  i <- which(!is.na(x) & is.na(serial))
  stamp <- chartr("/T", "- ", x[i])
  stamp <- sub("(:[0-9.]+) ?(Z|[+-][0-9]{2}(:?[0-9]{2})?)$", "\\1", stamp)
  
  # supply midnight for dates and zero seconds for hour-minute times
  stamp <- sub("^([0-9]+-[0-9]+-[0-9]+)$", "\\1 00:00:00", stamp)
  stamp <- sub(" ([0-9]+:[0-9]+)$", " \\1:00", stamp)
  parsed <- strptime(paste0(stamp, "!"), "%Y-%m-%d %H:%M:%OS!", tz = "UTC")
  seconds[i] <- as.numeric(as.POSIXct(parsed))
  
  as.POSIXct(round(seconds), origin = "1970-01-01", tz = "UTC")
}

parse_date <- function(x) {
  dates <- as.Date(parse_datetime(x), tz = "UTC")
  missing <- is.na(dates)
  dates[missing] <- as.Date(x[missing], format = "%m/%d/%Y")
  dates
}

datetime_unrecognized <- audit_columns(datetime_columns, parse_datetime)
date_unrecognized <- audit_columns(date_columns, parse_date)

datetime_unrecognized
date_unrecognized

# inspect implausible datetimes (source files start from 2014)
start_date <- as.Date("2014-01-01")
today <- as.Date(Sys.time(), tz = "UTC")

implausible_dates <- map_dfr(intersect(datetime_columns, final_columns), function(column) {
  dates <- as.Date(parse_datetime(inadmissibles[[column]]), tz = "UTC")
  outside <- !is.na(dates) & (dates < start_date | dates > today)
  tibble(date = dates[outside]) |>
    count(date) |>
    mutate(column = column, .before = 1)
})

implausible_dates

#### Inspect logical columns ####

logical_columns <- c(
  "credible_fear_indicator",
  "duplicate_subject_indicator"
)

true_values <- toupper(c(
  "Y",
  "YES",
  "TRUE",
  "T",
  "1",
  "Duplicate Subject to Previous Row",
  "Duplicate subject to previous row of data",
  "Duplicate subject to previous row of data."
))

false_values <- toupper(c(
  "N",
  "NO",
  "FALSE",
  "F",
  "0"
))

parse_logical <- function(x) {
  x <- toupper(x)
  case_when(
    x %in% true_values ~ TRUE,
    x %in% false_values ~ FALSE,
    .default = NA
  )
}

logical_unrecognized <- audit_columns(logical_columns, parse_logical)
logical_unrecognized

#### Inspect numeric columns ####

integer_columns <- c(
  "age",
  "event_subject_count"
)

double_columns <- character()

parse_double <- function(x) suppressWarnings(as.numeric(x))
parse_integer <- function(x) suppressWarnings(as.integer(round(as.numeric(x))))

integer_unrecognized <- audit_columns(integer_columns, parse_integer)
double_unrecognized <- audit_columns(double_columns, parse_double)
numeric_unrecognized <- bind_rows(integer_unrecognized, double_unrecognized) |>
  arrange(desc(n))

numeric_unrecognized

#### Apply code map ####

source(file.path("code", "maps", "code_map.R"), local = TRUE)

build_code_lookup <- function(code_map) {
  # bccept both codes and full names as input
  bind_rows(code_map, mutate(code_map, code = full_name)) |>
    transmute(
      field,
      code_key = str_to_upper(str_squish(code)),
      full_name = str_squish(full_name)
    ) |>
    distinct()
}

check_mapping_conflicts <- function(lookup) {
  mapping_conflicts <- lookup |>
    count(field, code_key) |>
    filter(n > 1)
  
  if (nrow(mapping_conflicts) > 0) {
    print(mapping_conflicts)
    stop("Resolve conflicting code mappings before continuing.")
  }
  
  invisible(mapping_conflicts)
}

lookup <- build_code_lookup(code_map)
check_mapping_conflicts(lookup)

mapped_columns <- c("north_south_indicator", "fmua_uac_indicator", "gender")

#### Convert columns ####

convert_column <- function(x, column) {
  if (column %in% datetime_columns) return(parse_datetime(x))
  if (column %in% date_columns) return(parse_date(x))
  if (column %in% logical_columns) return(parse_logical(x))
  if (column %in% integer_columns) return(parse_integer(x))
  if (column %in% double_columns) return(parse_double(x))
  if (column %in% mapped_columns) {
    keys <- lookup[lookup$field == column, ]
    return(coalesce(keys$full_name[match(str_to_upper(x), keys$code_key)], x))
  }
  x
}

for (column in final_columns) {
  inadmissibles[[column]] <- convert_column(inadmissibles[[column]], column)
}

#### Write final parquet ####

# replace previous output only after new file is complete
clean_file <- function(path) {
  temp <- tempfile(tmpdir = dirname(path), fileext = ".parquet")
  on.exit(unlink(temp))
  arrow::write_parquet(inadmissibles, temp, compression = "snappy")
  if (!file.rename(temp, path)) stop("Could not replace the cleaned Parquet file.")
}

clean_file(inadmissibles_cleaned_path)

cat(
  "\nCleaned dataset saved to:",
  inadmissibles_cleaned_path,
  "\n"
)

# final column types 
final_schema <- arrow::ParquetFileReader$create(inadmissibles_cleaned_path)$GetSchema()
column_types <- tibble(
  column = final_schema$names,
  type = map_chr(final_schema$fields, ~ .x$type$ToString())
) |>
  mutate(type = case_when(
    type == "string" ~ "VARCHAR",
    type == "bool" ~ "BOOLEAN",
    type == "int32" ~ "INTEGER",
    type == "double" ~ "DOUBLE",
    startsWith(type, "date") ~ "DATE",
    startsWith(type, "timestamp") ~ "TIMESTAMP WITH TIME ZONE",
    .default = type
  ))

print(
  column_types,
  n = Inf
)

# how many cols of each type?
column_types |>
  summarise(
    character_columns = sum(
      type == "VARCHAR"
    ),
    logical_columns = sum(
      type == "BOOLEAN"
    ),
    integer_columns = sum(
      type == "INTEGER"
    ),
    double_columns = sum(
      type == "DOUBLE"
    ),
    datetime_columns = sum(
      type %in% c("TIMESTAMP", "TIMESTAMP WITH TIME ZONE")
    ),
    date_columns = sum(
      type == "DATE"
    )
  ) |>
  print()
