# Download dengue data saved by the crawler repositories on GitHub:
#   - DengueGlobalObservatory/WHOGlobal-crawler (WHO Global dengue
#     dashboard, .xlsx; public)
#   - DengueGlobalObservatory/SEARO-crawler (WHO SEARO dengue dashboard,
#     .csv; public)
#   - ahyoung-lim/PAHO-crawler-copy (PAHO PLISA weekly data, .csv; private).
#     Its manually run OD workflow saves all years for an OpenDengue release
#     in data/OD_DL_YYYYMMDD.
#
# Replaces f_get_latest_global_dengue_data.R,
# f_get_latest_SEARO_dengue_data.R and f_get_latest_SEARO_subnational_data.R
# in OpenDengue_audit/scripts and OD_projection/OD_death_data/deaths_scripts,
# and the copy step from a local PAHO-crawler folder in
# PAHO-cum-inc/markdown/Master_script.R.
# The old WHO scripts read the private copy ahyoung-lim/DengueCrawler-copy.
# The old scripts created objects in the calling session when sourced
# (temp_file, who_searo, subnational). These functions return them instead.
#
# Every crawler file has its download time in its name, for example
# SEARO_National_data_20250604_0904.csv or dengue-global-data-2024-07-22.xlsx.
# By default each function uses the newest file by that time. With `date`, it
# uses the newest file downloaded on or before that date, so that an analysis
# can be run again on the same download.
# The old scripts asked the GitHub API for the commit date of every file
# (more than 400 requests per run for SEARO) and always used the second bar
# chart file in the folder listing (SEARO_National_data_barchart_20250604_0904
# .csv) whatever its date. Here the bar chart file is chosen by date in the
# same way as the line chart file.
#
# A GitHub token is read from the GITHUB_PAT environment variable.
# PAHO-crawler-copy is a private repository, so get_paho() needs it.

gh_auth <- function(token) {
  if (nzchar(token)) httr::add_headers(Authorization = paste("Bearer", token)) else NULL
}

gh_get <- function(url, token) {
  response <- httr::GET(url, gh_auth(token))
  httr::stop_for_status(response, task = paste("read", url))
  httr::content(response, as = "parsed")
}

# Files and sub-folders of one folder of a repository, on its default
# branch. Uses the Git trees API: the contents API returns at most 1,000
# entries per folder, and the crawler folders grow every day.
# Each entry has `name`, `path`, `type` ("file" or "dir") and
# `download_url` (a raw.githubusercontent.com address).
gh_list_files <- function(repo, folder, token) {
  branch <- gh_get(paste0("https://api.github.com/repos/", repo), token)$default_branch
  tree <- gh_get(paste0("https://api.github.com/repos/", repo, "/git/trees/", branch), token)
  for (part in strsplit(folder, "/", fixed = TRUE)[[1]]) {
    entry <- Filter(function(x) x$path == part && x$type == "tree", tree$tree)
    if (length(entry) != 1) stop("Folder not found: ", folder, " in ", repo)
    tree <- gh_get(entry[[1]]$url, token)
  }
  if (isTRUE(tree$truncated)) stop("Folder listing truncated: ", folder, " in ", repo)

  lapply(tree$tree, function(x) {
    list(
      name = x$path,
      path = paste0(folder, "/", x$path),
      type = if (x$type == "tree") "dir" else "file",
      download_url = paste0(
        "https://raw.githubusercontent.com/", repo, "/", branch, "/", folder, "/",
        utils::URLencode(x$path)
      )
    )
  })
}

# Download one file to `path`, with the token (needed for private repos).
gh_fetch <- function(url, path, token) {
  response <- httr::GET(url, gh_auth(token), httr::write_disk(path, overwrite = TRUE))
  httr::stop_for_status(response, task = paste("download", url))
  path
}

# Download time in a crawler file name as "YYYYMMDDHHMM" (time "0000" when the
# name has a date only), for example:
#   SEARO_National_data_20250604_0904.csv -> "202506040904"
#   SEARO_National_data_202412181612.csv  -> "202412181612"
#   dengue-global-data-2024-07-22.xlsx    -> "202407220000"
file_timestamp <- function(file_name) {
  digits <- gsub("[^0-9]", "", file_name)
  ifelse(nchar(digits) == 8, paste0(digits, "0000"), digits)
}

# Index of the newest file, or of the newest file downloaded on or before
# `date`. Ties go to the first file in the listing.
pick_file <- function(files, date = NULL) {
  stamps <- file_timestamp(vapply(files, function(f) f$name, character(1)))
  if (any(nchar(stamps) != 12)) {
    stop("Cannot read a download time from: ",
         paste(vapply(files, function(f) f$name, character(1))[nchar(stamps) != 12], collapse = ", "))
  }
  candidates <- seq_along(files)
  if (!is.null(date)) {
    candidates <- candidates[substr(stamps, 1, 8) <= format(as.Date(date), "%Y%m%d")]
    if (length(candidates) == 0) {
      stop("No crawler file downloaded on or before ", date)
    }
  }
  idx <- candidates[order(stamps[candidates], decreasing = TRUE)[1]]
  message("Using ", files[[idx]]$name)
  idx
}

gh_download <- function(file, fileext, token = Sys.getenv("GITHUB_PAT")) {
  gh_fetch(file$download_url, tempfile(fileext = fileext), token)
}

#' Download the WHO Global dengue dashboard file
#'
#' Downloads the .xlsx file saved by the DengueGlobalObservatory
#' WHOGlobal-crawler repository.
#'
#' @param date `NULL` (default) for the most recent file, or a date
#'   ("YYYY-MM-DD") to use the newest file downloaded on or before it.
#' @param token GitHub token. Default: the `GITHUB_PAT` environment variable.
#' @return Path to the downloaded .xlsx file in a temporary folder. The file
#'   keeps its name in the crawler repository (for example
#'   dengue-global-data-2026-10-16.xlsx), so `basename()` of the path gives
#'   the source file name. Read it with `readxl::read_excel()`.
#' @export
get_who_global <- function(date = NULL, token = Sys.getenv("GITHUB_PAT")) {
  repo <- "DengueGlobalObservatory/WHOGlobal-crawler"
  files <- gh_list_files(repo, "Downloads", token)
  xlsx_files <- Filter(function(x) grepl("\\.xlsx$", x$name), files)

  file <- xlsx_files[[pick_file(xlsx_files, date)]]
  path <- file.path(tempdir(), file$name)
  gh_fetch(file$download_url, path, token)
  path
}

#' Download PAHO weekly dengue data for an OpenDengue release
#'
#' Downloads all weekly .csv files (one per epiweek, W1 to W53) from one
#' `data/OD_DL_YYYYMMDD` folder of the private PAHO-crawler-copy repository.
#' These folders are made by the manually run OD workflow
#' (PAHO-crawler-action-OD.yaml), which downloads all years from PAHO PLISA.
#' The daily `data/DL_YYYYMMDD` folders hold only the last few years and are
#' not used.
#'
#' @param date `NULL` (default) for the newest OD_DL folder, or a date
#'   ("YYYY-MM-DD") to use the newest folder downloaded on or before it.
#' @param dest_dir Folder to save the files in. It is created if needed.
#'   Default: a folder named after the OD_DL folder in a temporary directory.
#' @param token GitHub token. Default: the `GITHUB_PAT` environment variable.
#'   Needed because the repository is private.
#' @return Paths of the downloaded .csv files. The files are saved as
#'   downloaded (UTF-16 tab-separated text from PAHO PLISA).
#' @export
get_paho <- function(date = NULL, dest_dir = NULL, token = Sys.getenv("GITHUB_PAT")) {
  repo <- "ahyoung-lim/PAHO-crawler-copy"
  folders <- gh_list_files(repo, "data", token)
  od_folders <- Filter(function(x) x$type == "dir" && grepl("^OD_DL_[0-9]{8}$", x$name), folders)

  folder <- od_folders[[pick_file(od_folders, date)]]
  if (is.null(dest_dir)) dest_dir <- file.path(tempdir(), folder$name)
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)

  files <- gh_list_files(repo, folder$path, token)
  csv_files <- Filter(function(x) grepl("\\.csv$", x$name), files)

  vapply(csv_files, function(f) {
    path <- file.path(dest_dir, f$name)
    gh_fetch(f$download_url, path, token)
    path
  }, character(1))
}

#' Download WHO SEARO national monthly dengue cases
#'
#' Reads two national files saved by the SEARO-crawler repository: the line
#' chart ("Trends overview") and the bar chart ("General overview", total
#' cases). Some countries report only confirmed cases in the line chart. When
#' the bar chart value is higher than the line chart value for the same
#' month (for example Bhutan and Maldives), the bar chart value is used.
#'
#' @param date `NULL` (default) for the most recent files, or a date
#'   ("YYYY-MM-DD") to use the newest files downloaded on or before it.
#' @param before `NULL` (default) to keep all line chart months, or a date to
#'   drop line chart months that start on or after it. Months dropped this way
#'   stay in the result with `dengue_total = NA` when the bar chart has them.
#' @param token GitHub token. Default: the `GITHUB_PAT` environment variable.
#' @return A data frame with columns `adm_0_name`, `calendar_start_date`,
#'   `calendar_end_date`, `adm_1_name`, `Year`, `T_res`, `S_res`, `ISO_A0`,
#'   `source_file`, `who_region` and `dengue_total`.
#' @export
get_searo_national <- function(date = NULL, before = NULL, token = Sys.getenv("GITHUB_PAT")) {
  repo <- "DengueGlobalObservatory/SEARO-crawler"
  files <- gh_list_files(repo, "output", token)

  line_files <- Filter(function(x) {
    grepl("National.*\\.csv$", x$name) & !grepl("barchart.*\\.csv$", x$name)
  }, files)
  bar_files <- Filter(function(x) {
    grepl("National.*\\.csv$", x$name) & grepl("barchart.*\\.csv$", x$name)
  }, files)

  # Line chart
  line_file <- line_files[[pick_file(line_files, date)]]
  national <- utils::read.csv(gh_download(line_file, ".csv", token)) %>%
    dplyr::transmute(
      adm_0_name = toupper(.data$Country),
      adm_1_name = NA,
      calendar_start_date = lubridate::ymd(paste0(.data$Year, "-", .data$Month, "-01")),
      calendar_end_date = lubridate::ceiling_date(.data$calendar_start_date, "month") - lubridate::days(1),
      dengue_total_line = .data$Value,
      Year = .data$Year,
      T_res = "Month",
      S_res = "Admin0"
    ) %>%
    ISO_code() %>%
    dplyr::mutate(
      source_file = basename(line_file$path),
      who_region = "SEAR"
    ) %>%
    dplyr::filter(!is.na(.data$dengue_total_line))

  if (!is.null(before)) {
    national <- national %>%
      dplyr::filter(!.data$calendar_start_date >= lubridate::ymd(before))
  }

  # Bar chart
  bar_file <- bar_files[[pick_file(bar_files, date)]]
  bar_total <- utils::read.csv(gh_download(bar_file, ".csv", token))
  bar_total$Value <- as.numeric(gsub(",", "", bar_total$Value))

  bar_total <- bar_total %>%
    dplyr::distinct() %>%
    dplyr::mutate(
      calendar_start_date = lubridate::dmy(paste0("01 ", gsub("-", " ", .data$Period))),
      calendar_end_date = lubridate::ceiling_date(.data$calendar_start_date, "month") - lubridate::days(1)
    ) %>%
    dplyr::transmute(
      adm_0_name = toupper(.data$Country),
      calendar_start_date = .data$calendar_start_date,
      calendar_end_date = .data$calendar_end_date,
      dengue_total_bar = .data$Value
    ) %>%
    dplyr::filter(!is.na(.data$dengue_total_bar))

  # Combine: use the bar chart value when it is higher
  merge(
    national,
    bar_total,
    by = c("adm_0_name", "calendar_start_date", "calendar_end_date"),
    all = TRUE
  ) %>%
    dplyr::mutate(
      dengue_total = ifelse(
        !is.na(.data$dengue_total_bar) &
          !is.na(.data$dengue_total_line) &
          .data$dengue_total_bar > .data$dengue_total_line,
        .data$dengue_total_bar,
        .data$dengue_total_line
      )
    ) %>%
    dplyr::select(-"dengue_total_bar", -"dengue_total_line")
}

#' Download WHO SEARO subnational monthly dengue cases
#'
#' Reads and combines all subnational files saved by the SEARO-crawler
#' repository. At present these are provinces of Indonesia. Each file covers
#' a different period (for example Indonesia_subnational_Feb2024_Dec2024.csv)
#' and the file names carry no download time, so there is no `date` argument.
#'
#' @param token GitHub token. Default: the `GITHUB_PAT` environment variable.
#' @return A data frame with columns `adm_0_name`, `adm_1_name`,
#'   `calendar_start_date`, `calendar_end_date`, `dengue_total`, `Year`,
#'   `T_res`, `S_res`, `ISO_A0`, `source_file` and `who_region`.
#' @export
get_searo_subnational <- function(token = Sys.getenv("GITHUB_PAT")) {
  repo <- "DengueGlobalObservatory/SEARO-crawler"
  files <- gh_list_files(repo, "output", token)
  csv_files <- Filter(function(x) grepl("subnational.*\\.csv$", x$name), files)

  message("Using ", length(csv_files), " subnational file(s)")

  subnational <- data.frame()
  for (file in csv_files) {
    x <- utils::read.csv(gh_download(file, ".csv", token)) %>%
      dplyr::mutate(source_file = sub("\\?.*$", "", basename(file$download_url)))
    subnational <- rbind(subnational, x)
  }

  subnational <- subnational %>%
    dplyr::filter(!.data$Cases == "") %>%
    dplyr::transmute(
      adm_0_name = toupper("Indonesia"),
      adm_1_name = .data$Region,
      dengue_total = as.numeric(gsub(",", "", .data$Cases)),
      Month = stringi::stri_split_fixed(.data$Date, "-", simplify = TRUE)[, 1],
      Year = as.numeric(stringi::stri_split_fixed(.data$Date, "-", simplify = TRUE)[, 2]),
      source_file = .data$source_file
    ) %>%
    dplyr::mutate(Year = ifelse(.data$Year < 100, .data$Year + 2000, .data$Year)) %>%
    dplyr::distinct()

  subnational$Month <- match(subnational$Month, month.abb)

  subnational %>%
    dplyr::mutate(
      calendar_start_date = lubridate::ymd(paste0(.data$Year, "-", .data$Month, "-01")),
      calendar_end_date = lubridate::ceiling_date(.data$calendar_start_date, "month") - lubridate::days(1),
      T_res = "Month",
      S_res = "Admin1",
      who_region = "SEAR"
    ) %>%
    ISO_code() %>%
    dplyr::select(
      "adm_0_name", "adm_1_name", "calendar_start_date", "calendar_end_date",
      "dengue_total", "Year", "T_res", "S_res", "ISO_A0", "source_file", "who_region"
    )
}
