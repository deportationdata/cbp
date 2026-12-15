# use UTC for source clock times, source time zone is unspecified
Sys.setenv(TZ = "UTC")

# load packages
library(tidyverse)
library(arrow)

#### Write Crosswalk ####

# paths
dataset_dir <- "data/inadmissibles"
metadata_dir <- file.path(dataset_dir, "metadata")

# read distinct columns
distinct_columns <- read_parquet(
  file.path(metadata_dir, "distinct-columns.parquet")
)

# build crosswalk
crosswalk <- distinct_columns |>
  mutate(
    canonical_name = case_when(

      # event datetime and calendar fields
      clean_column %in% c(
        "event_created_date_time",
        "event_created_datetime"
      ) ~ "event_datetime",

      clean_column %in% c(
        "calendar_year_number_yyyy"
      ) ~ "calendar_year",

      clean_column %in% c(
        "calendar_month_mon_yy"
      ) ~ "calendar_month_year",

      # age
      clean_column %in% c(
        "age_at_event_creation_time"
      ) ~ "age",

      # location and citizenship
      clean_column %in% c(
        "birth_country_name"
      ) ~ "birth_country",

      clean_column %in% c(
        "citizenship_country_name"
      ) ~ "citizenship",

      clean_column %in% c(
        "city_name"
      ) ~ "city",

      clean_column %in% c(
        "first_street_name"
      ) ~ "street_name",

      clean_column %in% c(
        "country_name"
      ) ~ "country",

      clean_column %in% c(
        "state_name"
      ) ~ "state",

      clean_column %in% c(
        "destination_address_in_u_s"
      ) ~ "us_destination_address",

      clean_column %in% c(
        "field_office_name"
      ) ~ "field_office",
      
      clean_column %in% c(
        "north_south_indicator"
      ) ~ "north_south_indication",
          # change indicator -> indication since not logical

      # subject file number
      clean_column %in% c(
        "alien_file_number"
      ) ~ "subject_afile_number",

      # charge/statute
      clean_column %in% c(
        "charge"
      ) ~ "statute_charge",

      # gang affiliation
      clean_column %in% c(
        "suspected_gang_affiliation_name",
        "gang_affiliation_type_name"
      ) ~ "suspected_gang_affiliation",

      # credible fear
      clean_column %in% c(
        "cred_fear_indicator_derived"
      ) ~ "credible_fear_indicator",

      # final bookout datetime (custody_date_time_out_latest_2 doesn't merge)
      clean_column %in% c(
        "custody_date_time_out_latest"
      ) ~ "custody_out_datetime",
      
      clean_column %in% c(
        "custody_date_time_out_latest_2"
      ) ~ "custody_out_datetime_2",

      # duplicate indicator
      clean_column %in% c(
        "duplicate_indicator",
        "duplicates"
      ) ~ "duplicate_subject_indicator",
      
      # disposition
      clean_column %in% c(
        "disposition_name",
        "didposition"
      ) ~ "didposition",

      # subject counts and identifiers
      clean_column %in% c(
        "inadmissibles_subject_count",
        "person_count"
      ) ~ "event_subject_count",

      # transportation
      clean_column %in% c(
        "mode_of_transport"
      ) ~ "mode_of_transportation",

      # transfer
      clean_column %in% c(
        "i216_custody_transfer_to_agency"
      ) ~ "transfer_to_group",

      # fmua (cleaned further later), fmua_indicator_derived is left out
      clean_column %in% c(
        "fmua_uac_am_single_derived"
      ) ~ "fmua_uac_indicator",
           # eventually clean non-logical "indicator" cols to "indication"
      
      clean_column %in% c(
        "unaccompanied_minor_indicator_unac_inadmissible_admissible"
      ) ~ "uac_indicator_derived",
           # eventually clean non-logical "indicator" cols to "indication"
        
      # marital status
      clean_column %in% c(
        "marital_status_name",
        "mot"
      ) ~ "marital_status",

      # default: keep cleaned name
      TRUE ~ clean_column
    ),

    category = NA_character_
  ) |>
  select(
    clean_column,
    raw_column,
    n_files,
    canonical_name
  ) |>
  arrange(clean_column, raw_column)

# save
write_parquet(
  crosswalk,
  file.path(metadata_dir, "crosswalk.parquet")
)

#### Audits ####

# audits
cat("distinct_columns rows:", nrow(distinct_columns), "\n")
cat("crosswalk rows:", nrow(crosswalk), "\n")
cat("canonical columns:", n_distinct(crosswalk$canonical_name), "\n")

# check nothing got lost
missing_from_crosswalk <- distinct_columns |>
  anti_join(
    crosswalk,
    by = c("clean_column", "raw_column")
  )

print(missing_from_crosswalk, n = Inf)

# review only collapsed groups
collapsed_groups <- crosswalk |>
  group_by(canonical_name) |>
  summarize(
    n_source_columns = n_distinct(clean_column),
    source_columns = paste(sort(unique(clean_column)), collapse = " | "),
    .groups = "drop"
  ) |>
  filter(n_source_columns > 1) |>
  arrange(desc(n_source_columns), canonical_name)

print(collapsed_groups, n = Inf)

# END
