read_bop_csv_url <- function(url, skip = 5) {
  # retry transient failures (a one-off connection error failed a CI run Dec 15 2026)
  res <- httr2::request(url) |>
    httr2::req_retry(max_tries = 4, retry_on_failure = TRUE, backoff = \(i) 10 * i) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
  
  dat <- readr::read_csv(
    I(res),
    skip = skip,
    show_col_types = FALSE
  ) |> 
    dplyr::mutate(
      `Timestamp (UTC+12:00)` = lubridate::as_datetime(`Timestamp (UTC+12:00)`, tz = "Etc/GMT-12")
    )
  
  return(dat)
}
