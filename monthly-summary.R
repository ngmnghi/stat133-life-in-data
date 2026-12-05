# Calculate a monthly summary from a private Google Takeout watch history.
# Supply a local path to the JSON file. Only aggregated rows are returned.
monthly_night_share <- function(history_path) {
  history <- jsonlite::fromJSON(history_path)
  events <- dplyr::filter(history, startsWith(title, "Watched "))
  if ("details" %in% names(events)) {
    events$record <- seq_len(nrow(events))
    events <- tidyr::unnest(events, details, keep_empty = TRUE)
    if ("name" %in% names(events)) {
      events <- dplyr::filter(events, is.na(name))
    }
    events <- dplyr::distinct(events, record, .keep_all = TRUE)
  }
  local_time <- lubridate::with_tz(lubridate::ymd_hms(events$time),
                                  "America/Los_Angeles")
  tibble::tibble(month = as.Date(format(local_time, "%Y-%m-01")),
                 night = lubridate::hour(local_time) >= 22 |
                         lubridate::hour(local_time) < 5) |>
    dplyr::group_by(month) |>
    dplyr::summarise(night_percent = 100 * mean(night), .groups = "drop")
}
