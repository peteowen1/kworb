# Track history scraping functions

#' Scrape track streaming history from kworb.net
#'
#' Scrapes the historical streaming data for a specific track, returning
#' per-country daily or weekly stream counts.
#'
#' @param track_id Spotify track ID (22 character alphanumeric string)
#' @param view Data view: "daily" or "weekly" (default "daily")
#' @return A tibble with columns:
#'   - `date`: Date of the data point
#'   - `country`: Country code
#'   - `streams`: Stream count for that country/date
#'   - `track_id`: Spotify track ID
#' @export
#' @examples
#' \dontrun{
#' # Scrape daily history for a track
#' history <- scrape_track_history("53iuhJlwXhSER5J2IYYv1W")
#'
#' # Scrape weekly history
#' weekly <- scrape_track_history("53iuhJlwXhSER5J2IYYv1W", view = "weekly")
#' }
scrape_track_history <- function(track_id, view = "daily") {
# Validate inputs
view <- match.arg(view, c("daily", "weekly"))

if (!validate_spotify_id(track_id)) {
  stop("Invalid Spotify track ID: ", track_id)
}

# Build URL
url <- build_kworb_url("track", track_id)

# Fetch page
html <- polite_read_html(url)
if (is.null(html)) {
  stop(sprintf("Failed to fetch track history for %s", track_id))
}

# Parse the history table
history_data <- parse_track_history(html, view)

# Add track ID
history_data$track_id <- track_id

history_data
}

#' Parse track history HTML
#'
#' Internal function to extract streaming history from track page HTML.
#' The page structure has daily/weekly classes on span elements inside cells,
#' not on the rows themselves.
#'
#' @param html rvest html_document
#' @param view "daily" or "weekly"
#' @return tibble of streaming history
#' @keywords internal
parse_track_history <- function(html, view = "daily") {
# The page has TWO tables:
# - Table 1: Weekly data
# - Table 2: Daily data
all_tables <- rvest::html_elements(html, "table")

if (length(all_tables) == 0) {
  stop("Could not find any tables in HTML")
}

# Select the appropriate table based on view
if (view == "daily" && length(all_tables) >= 2) {
  table <- all_tables[[2]]  # Daily data is in second table
} else {
  table <- all_tables[[1]]  # Weekly data (or fallback)
}

# Get all rows
all_rows <- rvest::html_elements(table, "tr")
if (length(all_rows) < 2) {
  return(tibble::tibble(
    date = as.Date(character()),
    country = character(),
    streams = numeric()
  ))
}

# Get header row to find country columns
header_cells <- rvest::html_elements(all_rows[[1]], "th, td")
header_text <- purrr::map_chr(header_cells, ~ trimws(rvest::html_text(.x)))

# Country codes are in header (skip first column which is "Date")
# Header format: "Date", "Global", "US", "DE", "GB", ...
country_codes <- header_text[-1]
# Keep entries that look like country codes (2-6 chars, letters only)
# "Global" is also valid
country_codes <- country_codes[nchar(country_codes) >= 2 & nchar(country_codes) <= 6]
country_codes <- country_codes[grepl("^[A-Za-z]+$", country_codes)]

if (length(country_codes) == 0) {
  warning("Could not parse country codes from header")
  return(tibble::tibble(
    date = as.Date(character()),
    country = character(),
    streams = numeric()
  ))
}

# Parse data rows (skip header, and skip Total/Peak rows)
# Rows are: [1]=header, [2]=Total, [3]=Peak, [4+]=dates
data_rows <- all_rows[-(1:3)]  # Skip header, Total, and Peak rows
results <- list()

for (row in data_rows) {
  cells <- rvest::html_elements(row, "td")
  if (length(cells) < 2) next

  # Get all cell text
  cell_text <- purrr::map_chr(cells, ~ trimws(rvest::html_text(.x)))

  # First cell is the date (format: YYYY/MM/DD)
  date_str <- cell_text[1]
  date <- tryCatch({
    as.Date(date_str, format = "%Y/%m/%d")
  }, error = function(e) NA)

  if (is.na(date)) next  # Skip non-date rows

  # Parse each country column
  # Cell format is "position (streams)" like "1 (128,896,137)"
  for (i in seq_along(country_codes)) {
    cell_idx <- i + 1
    if (cell_idx > length(cell_text)) break

    country <- country_codes[i]
    cell_value <- cell_text[cell_idx]

    if (cell_value == "" || cell_value == "-") next

    # Parse the cell - format is "position (streams)"
    parsed <- parse_position_streams(cell_value)

    if (!is.na(parsed$streams) && parsed$streams > 0) {
      results[[length(results) + 1]] <- tibble::tibble(
        date = date,
        country = country,
        streams = parsed$streams
      )
    }
  }
}

if (length(results) == 0) {
  return(tibble::tibble(
    date = as.Date(character()),
    country = character(),
    streams = numeric()
  ))
}

dplyr::bind_rows(results)
}

#' Aggregate track streams to global totals
#'
#' Sums per-country streams to get global daily totals.
#'
#' @param history tibble from `scrape_track_history()` with per-country data
#' @return tibble with columns: date, streams, track_id
#' @export
#' @examples
#' \dontrun{
#' history <- scrape_track_history("53iuhJlwXhSER5J2IYYv1W")
#' global <- aggregate_global_streams(history)
#' }
aggregate_global_streams <- function(history) {
history |>
  dplyr::group_by(date, track_id) |>
  dplyr::summarise(
    streams = sum(streams, na.rm = TRUE),
    .groups = "drop"
  )
}
