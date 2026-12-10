# use UTC for source clock times, source time zone is unspecified
Sys.setenv(TZ = "UTC")

# load packages
library(tidyverse)
library(lubridate)
library(arrow)
library(DBI)
library(duckdb)

source("code/functions/read_cbp_monthly_pdf.R")

# paths
dataset_dir <- "data/apprehensions"
processed_dir <- file.path(dataset_dir, "processed")
intermediate_dir <- file.path(processed_dir, "intermediate")
validation_dir <- "inputs/validation-files"
metadata_dir <- file.path(dataset_dir, "metadata")

dir.create(metadata_dir, recursive = TRUE, showWarnings = FALSE)

historical_pdf_path <- file.path(
  validation_dir,
  "U.S. Border Patrol Monthly Encounters (FY 2000 - FY 2020) (508).pdf"
)
csv_start_fiscal_year <- 2020L

apprehensions_all_cols_path <- file.path(
  intermediate_dir,
  "usbp-apprehensions-final-all-cols.parquet"
)

validation_parquet_path <- file.path(
  metadata_dir,
  "usbp-apprehensions-cbp-validation.parquet"
)

#### Local CBP dashboard benchmarks ####
source("code/maps/cbp_benchmarks.R")

cbp_raw <- pmap_dfr(
  cbp_benchmarks,
  \(benchmark_id, release_date, filename) {
    read_csv(
      file.path(validation_dir, filename),
      col_types = cols(
        `Fiscal Year` = col_character()
      ),
      show_col_types = FALSE
    ) |>
      mutate(
        benchmark_id = benchmark_id,
        benchmark_release_date = release_date
      )
  }
)

required_cbp_columns <- c(
  "Fiscal Year",
  "Month (abbv)",
  "Component",
  "Title of Authority",
  "Encounter Type",
  "Encounter Count"
)

missing_cbp_columns <- setdiff(
  required_cbp_columns,
  names(cbp_raw)
)

if (length(missing_cbp_columns) > 0) {
  stop(
    "The CBP benchmark is missing required columns: ",
    paste(missing_cbp_columns, collapse = ", ")
  )
}

# apprehensions_all_cols contains USBP Title 8 apprehension records only
# retain only USBP Title 8 apprehensions (not T42 expulsions)
cbp_usbp_monthly <- cbp_raw |>
  filter(
    Component == "U.S. Border Patrol",
    `Title of Authority` == "Title 8",
    `Encounter Type` == "Apprehensions"
  ) |>
  mutate(
    fiscal_year = parse_number(`Fiscal Year`),
    month_abbreviation = str_to_upper(`Month (abbv)`),
    fiscal_month = match(
      month_abbreviation,
      str_to_upper(month.abb)
    )
  )

if (any(is.na(cbp_usbp_monthly$fiscal_month))) {
  stop("The CBP benchmark contains an unrecognized month abbreviation.")
}

cbp_usbp_monthly <- cbp_usbp_monthly |>
  mutate(
    calendar_year = if_else(
      fiscal_month >= 10L,
      fiscal_year - 1L,
      fiscal_year
    ),
    month_start = make_date(
      calendar_year,
      fiscal_month,
      1L
    )
  ) |>
  group_by(
    benchmark_id,
    benchmark_release_date,
    fiscal_year,
    fiscal_month,
    month_start
  ) |>
  summarize(
    cbp_usbp_apprehension_count = sum(
      `Encounter Count`,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  group_by(month_start) |>
  slice_max(
    order_by = benchmark_release_date,
    n = 1,
    with_ties = FALSE
  ) |>
  ungroup() |>
  arrange(month_start)

if (nrow(cbp_usbp_monthly) == 0) {
  stop("No U.S. Border Patrol apprehension rows were found in the CBP benchmark.")
}

pdf_monthly <- read_cbp_monthly_pdf(
  historical_pdf_path, seq.int(2008L, csv_start_fiscal_year - 1L)
) |>
  rename(cbp_usbp_apprehension_count = monthly_count)

cbp_usbp_monthly <- cbp_usbp_monthly |>
  filter(fiscal_year >= csv_start_fiscal_year) |>
  bind_rows(pdf_monthly) |>
  arrange(month_start)

con <- dbConnect(
  duckdb()
)

# use UTC for database timestamps
dbExecute(con, "SET TimeZone = \'UTC\'")

dbExecute(
  con,
  "SET threads = 2"
)

# apprehensions final monthly counts
apprehensions_all_cols_sql <- as.character(
  dbQuoteString(
    con,
    apprehensions_all_cols_path
  )
)

benchmark_min_date_sql <- as.character(
  dbQuoteString(
    con,
    as.character(min(cbp_usbp_monthly$month_start))
  )
)

benchmark_max_date_sql <- as.character(
  dbQuoteString(
    con,
    as.character(
      max(cbp_usbp_monthly$month_start) %m+% months(1) - days(1)
    )
  )
)

# event date from the combined datetime
event_date_sql <- "CAST(apprehension_datetime AS DATE)"

apprehensions_monthly_query <- sprintf(
  paste0(
    "SELECT ",
    "DATE_TRUNC('month', %1$s)::DATE AS month_start, ",
    "COUNT(*) AS apprehensions_count ",
    "FROM read_parquet(%2$s) ",
    "WHERE %1$s BETWEEN %3$s::DATE AND %4$s::DATE ",
    "GROUP BY 1 ",
    "ORDER BY 1"
  ),
  event_date_sql,
  apprehensions_all_cols_sql,
  benchmark_min_date_sql,
  benchmark_max_date_sql
)

apprehensions_monthly <- dbGetQuery(
  con,
  apprehensions_monthly_query
) |>
  as_tibble() |>
  mutate(
    month_start = as.Date(month_start)
  )

dbDisconnect(
  con,
  shutdown = TRUE
)

#### Compare Monthly Counts ####

validation_results <- cbp_usbp_monthly |>
  full_join(
    apprehensions_monthly,
    by = "month_start"
  ) |>
  mutate(
    fiscal_year = coalesce(
      fiscal_year,
      if_else(
        month(month_start) >= 10L,
        year(month_start) + 1L,
        year(month_start)
      )
    ),
    fiscal_month = coalesce(
      fiscal_month,
      month(month_start)
    ),
    difference = apprehensions_count - cbp_usbp_apprehension_count,
    absolute_difference = abs(difference),
    percent_difference = if_else(
      cbp_usbp_apprehension_count == 0,
      NA_real_,
      100 * difference / cbp_usbp_apprehension_count
    ),
    exact_match = difference == 0,
    status = case_when(
      is.na(apprehensions_count) ~ "missing from apprehensions_all_cols",
      is.na(cbp_usbp_apprehension_count) ~ "missing from CBP benchmark",
      exact_match ~ "exact match",
      TRUE ~ "difference"
    )
  ) |>
  arrange(month_start) |>
  select(
    fiscal_year,
    fiscal_month,
    month_start,
    apprehensions_count,
    cbp_usbp_apprehension_count,
    difference,
    absolute_difference,
    percent_difference,
    exact_match,
    status
  )

write_parquet(
  validation_results,
  validation_parquet_path
)

#### Summary ####

comparison_summary <- validation_results |>
  summarize(
    months_compared = n(),
    exact_matches = sum(exact_match, na.rm = TRUE),
    differing_months = sum(status == "difference"),
    missing_months = sum(
      status %in% c(
        "missing from apprehensions_all_cols",
        "missing from CBP benchmark"
      )
    ),
    largest_absolute_difference = max(
      absolute_difference,
      na.rm = TRUE
    )
  )

print(
  validation_results,
  n = Inf
)

print(
  comparison_summary
)

if (any(validation_results$status != "exact match")) {
  warning(
    "The apprehension validation found differences or missing months. ",
    "Review: ",
    validation_parquet_path
  )
}
# END
