# read nationwide monthly totals in fiscal-year order
read_cbp_monthly_pdf <- function(path, fiscal_years) {
  months <- c(10:12, 1:9)
  pages <- pdftools::pdf_text(path)
  page_years <- stringr::str_match(
    pages, "(?:Apprehensions|Encounters) [Bb]y Month - FY ([0-9]{4})"
  )[, 2]
  selected_years <- as.integer(page_years[page_years %in% fiscal_years])

  if (!identical(sort(selected_years), sort(fiscal_years))) {
    stop("Expected one page for each requested fiscal year in ", path, ".")
  }

  purrr::map_dfr(fiscal_years, function(fiscal_year) {
    page <- pages[which(page_years == fiscal_year)]
    lines <- strsplit(page, "\n", fixed = TRUE)[[1]]
    total_row <- grep("^\\s*Monthly Total\\s+", lines, value = TRUE)
    if (length(total_row) != 1L) {
      stop("Expected one Monthly Total row for FY", fiscal_year, " in ", path, ".")
    }

    counts <- stringr::str_extract_all(total_row, "[0-9][0-9,]*")[[1]]
    counts <- as.integer(gsub(",", "", counts, fixed = TRUE))
    if (length(counts) != 13L || sum(counts[1:12]) != counts[13]) {
      stop("Monthly counts do not reconcile for FY", fiscal_year, " in ", path, ".")
    }

    tibble::tibble(
      benchmark_id = tools::file_path_sans_ext(basename(path)),
      benchmark_release_date = as.Date(NA_character_),
      fiscal_year = fiscal_year,
      fiscal_month = months,
      month_start = lubridate::make_date(fiscal_year - (months >= 10L), months),
      monthly_count = counts[1:12]
    )
  })
}
