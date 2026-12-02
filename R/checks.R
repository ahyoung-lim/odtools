# Date checks for dengue records.
#
# Replaces Year_checker.R and fn_check_epiweek_span.R in master-repo/scripts
# and fn_Year_checker.R and fn_check_epiweek_span.R in
# OD_gap_filling_public/functions. Messages contain plain text only.

#' Check and correct the Year of records
#'
#' Checks that yearly, monthly and weekly records are assigned to the correct
#' `Year`, and prints what it finds. Weekly records in epiweek 1 or 52/53
#' whose dates fall in the following year are moved to `Year + 1`.
#'
#' @param df A data frame with columns `calendar_start_date`,
#'   `calendar_end_date`, `Year` and `T_res` ("Year", "Month" or "Week").
#' @return `df` with corrected `Year` values for weekly records.
#' @export
Year_checker <- function(df) {
  calendar_dates <- df %>%
    dplyr::select("calendar_start_date", "calendar_end_date", "Year", "T_res") %>%
    dplyr::distinct()

  Y_dates <- calendar_dates %>% dplyr::filter(.data$T_res == "Year")
  M_dates <- calendar_dates %>% dplyr::filter(.data$T_res == "Month")
  W_dates <- calendar_dates %>% dplyr::filter(.data$T_res == "Week")

  # 1) Yearly records: should run from 1 January to 31 December
  day_check_yearly <- Y_dates %>%
    dplyr::filter(!(lubridate::month(.data$calendar_start_date) == 1 & lubridate::day(.data$calendar_start_date) == 1) |
      !(lubridate::month(.data$calendar_end_date) == 12 & lubridate::day(.data$calendar_end_date) == 31))

  if (any(!lubridate::year(Y_dates$calendar_start_date) == Y_dates$Year)) {
    print("Year mismatch found in Yearly data")
    print(day_check_yearly)
  } else {
    print("No year mismatch found in Yearly data")
  }

  # 2) Monthly records: should run from the 1st to the last day of the month
  day_check_monthly <- M_dates %>%
    dplyr::filter(!(lubridate::day(.data$calendar_start_date) == 1) |
      !(lubridate::day(.data$calendar_end_date) %in% c(30, 31))) %>%
    dplyr::filter(!(lubridate::month(.data$calendar_end_date) == 2 & lubridate::day(.data$calendar_end_date) > 27))

  if (any(!lubridate::year(M_dates$calendar_start_date) == M_dates$Year)) {
    print("Year mismatch found in Monthly data")
    print(day_check_monthly)
  } else {
    print("No year mismatch found in Monthly data")
  }

  # 3) Weekly records around the turn of the year
  W_dates <- W_dates %>%
    dplyr::mutate(week = lubridate::epiweek(.data$calendar_start_date)) %>%
    dplyr::filter(.data$week == 1 | .data$week >= 52) %>%
    dplyr::mutate(Year_adj = ifelse(
      lubridate::month(.data$calendar_start_date) == 1 & lubridate::year(.data$calendar_start_date) == .data$Year, FALSE,
      ifelse(
        lubridate::month(.data$calendar_end_date) == 1 & lubridate::year(.data$calendar_end_date) == .data$Year, FALSE,
        ifelse(lubridate::month(.data$calendar_start_date) == 12 & .data$week >= 52, FALSE, TRUE)
      )
    ))

  df$Year <- ifelse(
    with(df, paste(calendar_start_date, calendar_end_date, Year)) %in%
      with(W_dates[W_dates$Year_adj == TRUE, ], paste(calendar_start_date, calendar_end_date, Year)),
    df$Year + 1,
    df$Year
  )

  if (nrow(W_dates[W_dates$Year_adj == TRUE, ]) > 0) {
    print("Year mismatch found in Weekly data")
    print(W_dates[W_dates$Year_adj == TRUE, ])
  } else {
    print("No year mismatch found in Weekly data")
  }

  df
}

#' Check that each record falls within one epiweek
#'
#' Checks that the start and end date of each record fall in the same
#' epi-year and epiweek. When some records do not, it writes them to an object
#' called `mismatches` in `env` and prints a message. When all records pass,
#' it removes any old `mismatches` object from `env`.
#'
#' @param data A data frame with columns `calendar_start_date` and
#'   `calendar_end_date`.
#' @param env Environment where `mismatches` is written. Default: the global
#'   environment.
#' @return If there are mismatches, `data` with added columns `Year_start`,
#'   `Year_end`, `epiweek_start`, `epiweek_end`, `Year_epiweek_start` and
#'   `Year_epiweek_end`. Otherwise, invisibly, an empty data frame.
#' @export
check_epiweek_span <- function(data, env = .GlobalEnv) {
  data$Year_start <- NA_integer_
  data$Year_end <- NA_integer_
  data$epiweek_start <- NA_integer_
  data$epiweek_end <- NA_integer_

  for (i in seq_len(nrow(data))) {
    data$Year_start[i] <- EpiWeek::dateToEpiweek(data$calendar_start_date[i])$year
    data$Year_end[i] <- EpiWeek::dateToEpiweek(data$calendar_end_date[i])$year
    data$epiweek_start[i] <- EpiWeek::dateToEpiweek(data$calendar_start_date[i])$weekno
    data$epiweek_end[i] <- EpiWeek::dateToEpiweek(data$calendar_end_date[i])$weekno
  }

  data$Year_epiweek_start <- paste0(data$Year_start, "_", data$epiweek_start)
  data$Year_epiweek_end <- paste0(data$Year_end, "_", data$epiweek_end)

  mismatches <- data %>%
    dplyr::filter(.data$Year_epiweek_start != .data$Year_epiweek_end)

  if (nrow(mismatches) > 0) {
    assign("mismatches", mismatches, envir = env)
    message(sprintf(
      "%d record(s) span two different epiweeks. Inspect the 'mismatches' object for details.",
      nrow(mismatches)
    ))
    return(data)
  } else {
    if (exists("mismatches", envir = env)) rm("mismatches", envir = env)
    message("All records fall within a single epiweek.")
  }

  invisible(mismatches)
}
