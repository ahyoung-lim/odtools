# Epidemiological week (CDC epiweek) helpers.
#
# These functions replace three older copies that did the same job:
#   - Standard_weekly_dates.R (get_std_wdates, EpiweekCounter)
#     in OpenDengue-Dev/scripts/common and master-repo/scripts
#   - fn_make_week_complete.R (WeeklyDateSequence, make_week_complete)
#     in OpenDengue-Dev/scripts/common and master-repo/scripts
#   - fn_make_week_complete.R (build_epiweek_lookup, generate_weekly_calendar,
#     make_week_complete_clean, make_month_complete_clean)
#     in OD_gap_filling_public/functions
# make_month_complete_clean() from the last file is make_month_complete()
# here, named to match make_week_complete().
# The old versions needed global variables (start_year, end_year, max_year)
# to exist before they were sourced. These versions take everything as
# arguments. Week counts, calendar dates, week numbers and filled values were
# checked to be identical to the old versions (1924-2035 week counts,
# 1990-2026 calendar, all weekly national records in masterDB V1.3.1).

#' Count the epiweeks in a year
#'
#' Counts the CDC epiweeks (Sunday to Saturday) that belong to `year`.
#' Days in early January that still belong to the last epiweek of the
#' previous year are not counted.
#'
#' @param year A single year (numeric).
#' @return 52 or 53.
#' @keywords internal
#' @noRd
count_epiweeks <- function(year) {
  start_date <- as.Date(paste0(year, "-01-01"))
  end_date <- as.Date(paste0(year + 1, "-01-01"))
  all_dates <- seq(start_date, end_date - 1, by = "day")
  epiweeks <- lubridate::epiweek(all_dates)

  first_wk1_idx <- which(epiweeks == 1)[1]
  valid_epiweeks <- epiweeks[first_wk1_idx:length(epiweeks)]

  length(unique(valid_epiweeks))
}

#' Number of epiweeks per year
#'
#' @param start_year,end_year First and last year (numeric).
#' @return A tibble with columns `Year` and `epiweeks` (52 or 53).
#' @export
#' @examples
#' build_epiweek_lookup(2019, 2021)
build_epiweek_lookup <- function(start_year, end_year) {
  tibble::tibble(
    Year = start_year:end_year,
    epiweeks = sapply(start_year:end_year, count_epiweeks)
  )
}

#' Standard weekly calendar
#'
#' Builds one row per CDC epiweek from epiweek 1 of `start_year` to the last
#' epiweek of `end_year`.
#'
#' @param start_year,end_year First and last epi-year (numeric).
#' @return A tibble with columns:
#'   * `calendar_start_date`: first day of the week (Sunday), Date.
#'   * `calendar_end_date`: last day of the week (Saturday), Date.
#'   * `Year`: epi-year the week belongs to. Week 1 can start in late
#'     December of the previous calendar year.
#'   * `month`: calendar month of `calendar_start_date`.
#'   * `week`: epiweek number within `Year` (1 to 52 or 53).
#'   * `time_seq`: running week number from 1 across the whole calendar.
#' @export
#' @examples
#' weekly_calendar(2020, 2021)
weekly_calendar <- function(start_year, end_year) {
  # All Sundays from late December before start_year to early January after
  # end_year; keep those whose epi-year is in range. Dates are built with
  # base Date arithmetic only: EpiWeek::epiweekToDate() works in date-times
  # and fails for some years in some time zones (for example 1940 in
  # Europe/London, which had daylight saving time all year).
  first_day <- as.Date(paste0(start_year - 1, "-12-25"))
  first_sunday <- first_day + (7 - as.integer(format(first_day, "%w"))) %% 7
  sundays <- seq(first_sunday, as.Date(paste0(end_year + 1, "-01-07")), by = 7)
  sundays <- sundays[lubridate::epiyear(sundays) >= start_year &
    lubridate::epiyear(sundays) <= end_year]

  tibble::tibble(
    calendar_start_date = sundays,
    calendar_end_date = sundays + 6,
    Year = as.integer(lubridate::epiyear(sundays)),
    month = lubridate::month(sundays),
    week = as.integer(lubridate::epiweek(sundays))
  ) %>%
    dplyr::mutate(time_seq = dplyr::row_number())
}

#' Fill in missing weeks for weekly data
#'
#' For every country-year in `data`, adds a row for each epiweek of that
#' year that has no record. `dengue_total` is `NA` in the added rows.
#'
#' @param data A data frame of weekly records with columns `adm_0_name`,
#'   `Year` (epi-year), `calendar_start_date` and `dengue_total`. `ISO_A0` is
#'   used as an extra grouping column when present. Any `week` or `time_seq`
#'   column in `data` is replaced.
#' @param keep_vars If `FALSE` (default), returns only `adm_0_name`, `ISO_A0`
#'   (when present), `Year`, `week`, `calendar_start_date`, `dengue_total` and
#'   `time_seq`, sorted by country and time. If `TRUE`, keeps all columns of
#'   `data`.
#' @return A data.table. `calendar_start_date` is a Date.
#' @export
make_week_complete <- function(data, keep_vars = FALSE) {
  data <- as.data.frame(data)
  data$calendar_start_date <- as.Date(data$calendar_start_date)
  data <- data[, setdiff(names(data), c("week", "time_seq")), drop = FALSE]

  keys <- intersect(c("adm_0_name", "ISO_A0"), names(data))

  # Weekly calendar for the whole year range of the data
  year_range <- range(data$Year, na.rm = TRUE)
  calendar <- weekly_calendar(year_range[1], year_range[2]) %>%
    dplyr::select("calendar_start_date", "Year", "week", "time_seq")

  # One full set of weeks for every country-year present in the data
  unique_country_years <- data %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(c(keys, "Year"))))
  weekly_template <- merge(unique_country_years, calendar, by = "Year", all = TRUE)

  # Add the observed records to the full set of weeks
  data_complete <- dplyr::full_join(
    weekly_template,
    data,
    by = c(keys, "Year", "calendar_start_date")
  )

  if (!keep_vars) {
    data_complete <- data_complete %>%
      dplyr::select(dplyr::all_of(c(
        keys, "Year", "week", "calendar_start_date", "dengue_total", "time_seq"
      ))) %>%
      dplyr::arrange(.data$adm_0_name, .data$time_seq)
  }

  data.table::as.data.table(data_complete)
}

#' Fill in missing months for monthly data
#'
#' For every country-year in `data`, adds a row for each calendar month that
#' has no record. `dengue_total` is `NA` in the added rows.
#'
#' @param data A data frame of monthly records with columns `adm_0_name`,
#'   `ISO_A0`, `Year`, `calendar_start_date` (first day of the month) and
#'   `dengue_total`.
#' @param keep_vars If `FALSE` (default), returns only `adm_0_name`, `ISO_A0`,
#'   `Year`, `calendar_start_date`, `dengue_total` and `time_seq`. If `TRUE`,
#'   keeps all columns of `data`.
#' @return A data.table with a running month number `time_seq` over all
#'   months in the result.
#' @export
make_month_complete <- function(data, keep_vars = FALSE) {
  data$calendar_start_date <- as.Date(data$calendar_start_date)

  year_range <- unique(data$Year)

  # First day of every month in the years present in the data
  monthly_lookup <- lapply(year_range, function(y) {
    tibble::tibble(
      Year = y,
      calendar_start_date = seq.Date(as.Date(paste0(y, "-01-01")),
        as.Date(paste0(y, "-12-01")),
        by = "month"
      )
    )
  }) %>%
    dplyr::bind_rows() %>%
    dplyr::mutate(month = lubridate::month(.data$calendar_start_date))

  unique_country_years <- data %>%
    dplyr::distinct(.data$adm_0_name, .data$ISO_A0, .data$Year)

  monthly_template <- merge(unique_country_years, monthly_lookup, by = "Year", all.y = TRUE)

  data_complete <- dplyr::full_join(
    monthly_template,
    data,
    by = c("adm_0_name", "ISO_A0", "Year", "calendar_start_date")
  )

  data_complete <- data_complete %>%
    dplyr::group_by(.data$adm_0_name, .data$ISO_A0, .data$Year) %>%
    tidyr::fill("adm_0_name", "ISO_A0", "Year", .direction = "downup") %>%
    dplyr::ungroup()

  # Running month number over all months in the result
  time_seq <- data_complete %>%
    dplyr::distinct(.data$calendar_start_date) %>%
    dplyr::arrange(.data$calendar_start_date) %>%
    dplyr::mutate(time_seq = dplyr::row_number())

  data_complete <- dplyr::left_join(data_complete, time_seq, by = "calendar_start_date")

  if (!keep_vars) {
    data_complete <- data_complete %>%
      dplyr::select(
        "adm_0_name", "ISO_A0", "Year", "calendar_start_date", "dengue_total", "time_seq"
      )
  }

  data.table::as.data.table(data_complete)
}
