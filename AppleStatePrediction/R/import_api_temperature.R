
# R/import_api_temperature.R

library(DBI)
library(RSQLite)
library(httr)
library(jsonlite)
library(dplyr)
library(tibble)

# --------------------------------------------------
# Configuration
# --------------------------------------------------

Sys.setenv(TZ = "Europe/Berlin")

# ---------------------------------------------------------
# DATABASE PATH
# ---------------------------------------------------------

db_path <- if (
  file.exists("data/GoldenDeliciousDB.db")
) {
  "data/GoldenDeliciousDB.db"

} else if (
  file.exists("AppleStatePrediction/data/GoldenDeliciousDB.db")
) {
  "AppleStatePrediction/data/GoldenDeliciousDB.db"

} else {
  stop(
    "SQLite database not found. Working directory: ",
    getwd()
  )
}


api_url <- paste0(
  "https://geoservices.buergernetz.bz.it",
  "/services/meteo/v1/timeseries"
)

station_code <- "86600MS"
sensor_code  <- "LT"

data_source <- "API"

initial_import_date <- as.Date(
  paste0(format(Sys.Date(), "%Y"), "-01-01")
)

overlap_days <- 2L


# --------------------------------------------------
# Database connection
# --------------------------------------------------

get_db_connection <- function() {

  if (!file.exists(db_path)) {
    stop("SQLite database not found: ", db_path)
  }

  con <- DBI::dbConnect(
    RSQLite::SQLite(),
    dbname = db_path
  )

  DBI::dbExecute(
    con,
    "PRAGMA busy_timeout = 10000"
  )

  con
}


# --------------------------------------------------
# Find latest imported timestamp
# --------------------------------------------------

get_last_api_timestamp <- function(con) {

  result <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT MAX(ts) AS last_ts",
      "FROM temperature_timeseries",
      "WHERE source = ?"
    ),
    params = list(data_source)
  )

  last_ts <- result$last_ts[[1]]

  if (
    length(last_ts) == 0 ||
    is.na(last_ts) ||
    !nzchar(last_ts)
  ) {
    return(NULL)
  }

  last_date <- as.Date(
    substr(last_ts, 1, 10),
    format = "%Y-%m-%d"
  )

  if (is.na(last_date)) {
    stop("Could not interpret latest database timestamp: ", last_ts)
  }

  last_date
}


# --------------------------------------------------
# Download measurements from API
# --------------------------------------------------

download_api_temperature <- function(date_from, date_to) {

  message("  Request: ", date_from, " to ", date_to)

  response <- httr::GET(
    api_url,
    query = list(
      station_code = station_code,
      sensor_code = sensor_code,
      output_format = "JSON",
      date_from = paste0(
        format(date_from, "%Y%m%d"), "0000"
      ),
      date_to = paste0(
        format(date_to, "%Y%m%d"), "2359"
      )
    ),
    httr::timeout(120)
  )

  httr::stop_for_status(response)

  response_text <- httr::content(
    response,
    as = "text",
    encoding = "UTF-8"
  )

  if (
    !nzchar(trimws(response_text)) ||
    trimws(response_text) %in% c("[]", "null")
  ) {
    return(tibble::tibble(
      ts = character(),
      value = numeric(),
      source = character()
    ))
  }

  records <- jsonlite::fromJSON(
    response_text,
    simplifyDataFrame = TRUE
  )

  if (is.null(records) || NROW(records) == 0) {
    return(tibble::tibble(
      ts = character(),
      value = numeric(),
      source = character()
    ))
  }

  records <- tibble::as_tibble(records)

  if (!all(c("DATE", "VALUE") %in% names(records))) {
    stop(
      "Unexpected API response. Columns received: ",
      paste(names(records), collapse = ", ")
    )
  }

  # Preserve API local clock time.
  api_timestamps <- trimws(
    as.character(records$DATE)
  )

  api_timestamps <- sub(
    "(CEST|CET|UTC|GMT)$",
    "",
    api_timestamps,
    ignore.case = TRUE
  )

  api_timestamps <- sub(
    "T",
    " ",
    api_timestamps,
    fixed = TRUE
  )

  result <- tibble::tibble(
    ts = api_timestamps,
    value = as.numeric(records$VALUE),
    source = data_source
  ) %>%
    dplyr::filter(
      !is.na(ts),
      nzchar(ts),
      !is.na(value),
      is.finite(value)
    ) %>%
    dplyr::distinct(
      ts,
      source,
      .keep_all = TRUE
    )

  result
}


# --------------------------------------------------
# Import measurements into SQLite
# --------------------------------------------------

import_api_temperature <- function(
    date_from,
    date_to
) {

  date_from <- as.Date(date_from)
  date_to <- as.Date(date_to)

  if (
    is.na(date_from) ||
    is.na(date_to) ||
    date_from > date_to
  ) {
    stop("Invalid date range.")
  }

  con <- get_db_connection()

  on.exit(
    DBI::dbDisconnect(con),
    add = TRUE
  )

  if (!DBI::dbExistsTable(
    con,
    "temperature_timeseries"
  )) {
    stop(
      "Table 'temperature_timeseries' does not exist."
    )
  }

  required_columns <- c("ts", "value", "source")

  actual_columns <- DBI::dbListFields(
    con,
    "temperature_timeseries"
  )

  if (!all(required_columns %in% actual_columns)) {
    stop(
      "Unexpected temperature_timeseries structure."
    )
  }

  message(
    "Importing temperature for station ",
    station_code,
    ", sensor ",
    sensor_code
  )

  message(
    "Date range: ",
    date_from,
    " to ",
    date_to
  )

  total_received <- 0L
  total_written <- 0L

  current_start <- date_from

  while (current_start <= date_to) {

    # Maximum one calendar month per API request.

    month_start <- as.Date(
      paste0(format(current_start, "%Y-%m"), "-01")
    )

    next_month <- seq.Date(
      month_start,
      by = "month",
      length.out = 2
    )[2]

    current_end <- min(
      next_month - 1,
      date_to
    )

    records <- download_api_temperature(
      current_start,
      current_end
    )

    total_received <- total_received + nrow(records)

    if (nrow(records) > 0) {

      DBI::dbBegin(con)

      tryCatch({

        written <- 0L

        for (i in seq_len(nrow(records))) {

          written <- written + DBI::dbExecute(
            con,
            paste(
              "INSERT INTO temperature_timeseries",
              "(ts, value, source)",
              "VALUES (?, ?, ?)",
              "ON CONFLICT(ts)",
              "DO UPDATE SET",
              "value = excluded.value,",
              "source = excluded.source"
            ),
            params = list(
              records$ts[i],
              records$value[i],
              records$source[i]
            )
          )
        }

        DBI::dbCommit(con)

        total_written <- total_written + written

        message(
          "  Received: ", nrow(records),
          "; inserted or updated: ", written
        )

      }, error = function(e) {

        DBI::dbRollback(con)

        stop(e)
      })

    } else {

      message("  No measurements in this period.")

    }

    current_start <- current_end + 1
  }

  message("Import completed.")
  message("Measurements received: ", total_received)
  message("Database writes: ", total_written)

  # Checkpoint WAL files before Git commits the database.
  try(
    DBI::dbGetQuery(
      con,
      "PRAGMA wal_checkpoint(TRUNCATE)"
    ),
    silent = TRUE
  )

  invisible(NULL)
}


# --------------------------------------------------
# Daily automated update
# --------------------------------------------------

run_daily_temperature_update <- function() {

  message("----------------------------------------")
  message("DAILY TEMPERATURE UPDATE")
  message("Local time: ", Sys.time())
  message("----------------------------------------")

  con <- get_db_connection()

  last_date <- tryCatch({

    get_last_api_timestamp(con)

  }, finally = {

    DBI::dbDisconnect(con)

  })

  if (is.null(last_date)) {

    date_from <- initial_import_date

    message(
      "No previous API measurements found."
    )

  } else {

    date_from <- last_date - overlap_days

    message(
      "Latest imported date: ",
      last_date
    )

  }

  date_to <- Sys.Date()

  message(
    "Downloading from: ",
    date_from
  )

  message(
    "Downloading through: ",
    date_to
  )

  import_api_temperature(
    date_from = date_from,
    date_to = date_to
  )

  message("----------------------------------------")
  message("DAILY UPDATE FINISHED SUCCESSFULLY")
  message("----------------------------------------")

  invisible(NULL)
}


# --------------------------------------------------
# Execute when called directly by Rscript
# --------------------------------------------------

if (sys.nframe() == 0L) {
  run_daily_temperature_update()
}
