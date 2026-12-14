# use UTC for source clock times, source time zone is unspecified
Sys.setenv(TZ = "UTC")

# load packages 
library(tidyverse)
library(rvest)
library(httr2)
library(xml2)
library(arrow)

# store URL
inadmissibles_url <- "https://www.cbp.gov/document/foia-record/cbp-office-field-operations-statistics"

# set paths
dataset_dir <- "data/inadmissibles"
included_sources_dir <- file.path(dataset_dir, "source-files", "included")
excluded_sources_dir <- file.path(dataset_dir, "source-files", "excluded")
metadata_dir <- file.path(dataset_dir, "metadata")

# outputs 
link_inventory_path <- file.path(metadata_dir, "ofo-inadmissibles-links.parquet")
legacy_link_inventory_path <- file.path(metadata_dir, "usbp-inadmissible-links.parquet")

# create folders
dir.create(dataset_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(included_sources_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(excluded_sources_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(metadata_dir, recursive = TRUE, showWarnings = FALSE)

# CBP requests / fetch page 
cbp_request <- function(url) {
  request(url) |>
    req_user_agent("Mozilla/5.0") |>
    req_options(http_version = 1)
}

resp <- cbp_request(inadmissibles_url) |>
  req_perform()

html <- resp_body_string(resp)
cbp_page <- read_html(html)

# extract hyperlinks and build table
links <- tibble(
  text = cbp_page |> html_elements("a") |> html_text2(),
  href = cbp_page |> html_elements("a") |> html_attr("href")
) |>
  filter(!is.na(href)) |>
  mutate(full_url = url_absolute(href, inadmissibles_url))

# classify downloadable files
inadmissible_links <- links |>
  filter(str_detect(full_url, "\\.xlsx|\\.xls|\\.csv|\\.zip")) |>
  mutate(
    text_lower = str_to_lower(text),
    # files to include 
    is_inadmissibles =
      str_detect(
        text_lower,
        "inadmissible|inadmissable|inadmissble"
      ) ,
    # files for manual review 
    is_too_specific =
      str_detect(
        text_lower,
        paste(
          c(
            "cuban", "field", "42"
          ),
          collapse = "|"
        )
      ),
    
    download_class = case_when(
      # files we definitely want 
      (is_inadmissibles) & !is_too_specific ~ "include_inadmissibles",
      # manual review, anything that failed the above condition but still
      # includes inadmissible, inadmissable, or inadmissble
      str_detect(text_lower, "inadmissible|inadmissable|inadmissble") ~ "manual_review",
      # exclude the rest 
      TRUE ~ "exclude"
    )
  ) |>
  filter(download_class != "exclude") |>
  distinct(full_url, .keep_all = TRUE)

print(inadmissible_links, n = Inf)

# create old inadmissible links if DNE
old_inadmissible_links <- if (file.exists(link_inventory_path)) {
  read_parquet(link_inventory_path, mmap = FALSE)
} else if (file.exists(legacy_link_inventory_path)) {
  read_parquet(legacy_link_inventory_path, mmap = FALSE)
} else {
  tibble(
    text = character(),
    href = character(),
    full_url = character(),
    text_lower = character(),
    is_inadmissibles = logical(),
    is_too_specific = logical(),
    download_class = character()
  )
}

# flag current links for manual review
manual_count <- sum(inadmissible_links$download_class == "manual_review")

if (manual_count > 0) {
  warning(
    paste0(
      manual_count,
      "WARNING: File(s) flagged for manual review. Check data/inadmissibles/source-files/excluded/"))
}


# function to download files
download_cbp_file <- function(url, dest_dir) {
  
  dest <- file.path(dest_dir, basename(url))
  
  # skip files already downloaded
  if (file.exists(dest) && file.info(dest)$size > 0) {
    message("Skipping existing file: ", basename(url))
    return(dest)
  }
  
  message("Downloading: ", basename(url))
  
  cbp_request(url) |>
    req_perform(path = dest)
  
  dest
}

# download included inadmissible files into source-files/included/
downloaded_inadmissible_files <- inadmissible_links |>
  filter(download_class == "include_inadmissibles") |>
  pull(full_url) |>
  map_chr(download_cbp_file, dest_dir = included_sources_dir)

# download manual review files into source-files/excluded/
downloaded_manual_review_files <- inadmissible_links |>
  filter(download_class == "manual_review") |>
  pull(full_url) |>
  map_chr(download_cbp_file, dest_dir = excluded_sources_dir)

print(downloaded_inadmissible_files)
print(downloaded_manual_review_files)

# update link inventory
updated_inadmissible_links <- bind_rows(
  old_inadmissible_links,
  inadmissible_links
) |>
  distinct(full_url, .keep_all = TRUE)

write_parquet(
  updated_inadmissible_links,
  link_inventory_path
)

cat("Available inadmissible files:", length(downloaded_inadmissible_files), "\n")
cat("Available excluded-source files:", length(downloaded_manual_review_files), "\n")



# END
