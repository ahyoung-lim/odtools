# Country codes and region classifications.
#
# Replaces the copies of f_ISO_code.R and f_OD_region.R (fn_OD_region.R) in
# OpenDengue_audit/scripts, OD_projection/OD_death_data/deaths_scripts and
# OD_gap_filling_public/functions.
# region_class() from those files is add_who_regions() here, named to match
# add_od_regions().
# WHO regions follow WHO membership: Mayotte and Reunion are part of France
# and are therefore in EURO. The gap_filling copy had them in AFRO.
# In the OpenDengue (OD) regions they are in Sub-Saharan Africa, by location.

#' Add ISO3 country codes
#'
#' Adds an `ISO_A0` column (ISO 3166-1 alpha-3) from the country names in
#' `adm_0_name`. Prints a message when a name cannot be matched.
#'
#' @param data A data frame with an `adm_0_name` column.
#' @return `data` with an added `ISO_A0` column.
#' @export
#' @examples
#' ISO_code(data.frame(adm_0_name = c("BRAZIL", "SAINT MARTIN")))
ISO_code <- function(data) {
  data <- data %>%
    dplyr::mutate(ISO_A0 = countrycode::countrycode(.data$adm_0_name,
      origin = "country.name",
      destination = "iso3c"
    ))

  data$ISO_A0[data$adm_0_name == "SAINT MARTIN"] <- "MAF"

  if (any(is.na(data$ISO_A0))) {
    print("Error in ISO_code")
  }

  data
}

#' Add WHO regions
#'
#' Adds a `region` column with the WHO region (PAHO, WPRO, SEARO, EMRO, AFRO,
#' EURO) of each country in `adm_0_name`. Only dengue-affected countries are
#' listed; other countries get `NA`.
#'
#' @param data A data frame with an `adm_0_name` column in upper case
#'   (for example "BRAZIL").
#' @param upper Not used. Kept so that existing calls with `upper = ...`
#'   still work.
#' @return `data` with an added `region` column.
#' @export
#' @examples
#' add_who_regions(data.frame(adm_0_name = c("BRAZIL", "REUNION")))
add_who_regions <- function(data, upper = TRUE) {
  who_regions <- list(
    PAHO = c(
      "Anguilla", "Antigua and Barbuda", "Argentina", "Aruba", "Bahamas",
      "Barbados", "Belize", "Bermuda", "Bolivia", "Bonaire, Saint Eustatius and Saba", "Brazil",
      "Cayman Islands", "Chile", "Colombia", "Costa Rica", "Cuba", "Curacao", "Dominica",
      "Dominican Republic", "Ecuador", "El Salvador", "French Guiana", "Grenada", "Guadeloupe",
      "Guatemala", "Guyana", "Haiti", "Honduras", "Jamaica", "Martinique", "Mexico", "Montserrat",
      "Nicaragua", "Panama", "Paraguay", "Peru", "Puerto Rico", "Saint Barthelemy",
      "Saint Kitts and Nevis", "Saint Lucia", "Saint Martin", "Saint Vincent and the Grenadines",
      "Sint Maarten", "Suriname", "Trinidad and Tobago", "Turks and Caicos Islands",
      "United States of America", "Uruguay", "Venezuela", "Virgin Islands (UK)", "Virgin Islands (US)"
    ),
    WPRO = c(
      "American Samoa", "Australia", "Brunei Darussalam", "Cambodia", "China", "Cook Islands", "Fiji",
      "French Polynesia", "Guam", "Hong Kong", "Japan", "Kiribati", "Lao People's Democratic Republic",
      "Macau", "Malaysia", "Marshall Islands", "Micronesia (Federated States of)", "Nauru",
      "New Caledonia", "Niue", "Northern Mariana Islands", "Palau",
      "Papua New Guinea", "Philippines", "Pitcairn", "Republic of Korea", "Samoa", "Singapore",
      "Solomon Islands", "Taiwan", "Tokelau", "Tonga", "Tuvalu",
      "Vanuatu", "Viet Nam", "Wallis and Futuna"
    ),
    SEARO = c(
      "Bangladesh", "Bhutan", "India", "Indonesia", "Maldives", "Myanmar",
      "Nepal", "Sri Lanka", "Thailand", "Timor-Leste"
    ),
    EMRO = c(
      "Afghanistan", "Pakistan", "Saudi Arabia", "Oman", "Yemen", "Sudan",
      "Djibouti", "Egypt", "Somalia", "Iran (Islamic Republic of)"
    ),
    AFRO = c(
      "Angola", "Benin", "Burkina Faso", "Cabo Verde", "Cameroon",
      "Central African Republic", "Chad", "Cote D'ivoire", "Eritrea", "Ethiopia",
      "Ghana", "Guinea", "Kenya", "Mali", "Mauritania", "Mauritius",
      "Niger", "Sao Tome and Principe", "Senegal", "Seychelles",
      "Togo", "United Republic of Tanzania",
      "Comoros", "Democratic Republic of Congo", "Gabon", "Madagascar",
      "Mozambique", "Nigeria", "South Sudan",
      "Burundi", "Congo", "Equatorial Guinea", "Gambia",
      "Guinea-Bissau", "Liberia", "Malawi", "Namibia",
      "Rwanda", "Sierra Leone", "Uganda", "Zambia", "Zimbabwe"
    ),
    EURO = c(
      "France", "Italy", "Spain", "Croatia", "Portugal", "Reunion", "Mayotte"
    )
  )

  who_region_lookup <- do.call(rbind, lapply(names(who_regions), function(region) {
    data.frame(
      adm_0_name = toupper(who_regions[[region]]),
      region = region,
      stringsAsFactors = FALSE
    )
  }))

  data %>%
    dplyr::left_join(who_region_lookup, by = "adm_0_name")
}

#' OpenDengue regions for ISO3 codes
#'
#' Classifies countries into the eight OpenDengue (OD) regions: South
#' America, North & Central America, Caribbean, East & Southeast Asia, South
#' Asia, Pacific Islands, Sub-Saharan Africa, and Europe, Middle East & North
#' Africa. Countries that fit none of these get "Other".
#'
#' @param iso3_vector A vector of ISO3 codes. Duplicates are removed.
#' @return A data frame with columns `ISO_A0`, `country_name` and `od_region`.
#' @export
#' @examples
#' get_od_regions(c("BRA", "REU", "TWN"))
get_od_regions <- function(iso3_vector) {
  iso3_vector <- unique(as.character(unname(iso3_vector)))

  south_america <- c(
    "ARG", "BOL", "BRA", "CHL", "COL", "ECU", "GUF",
    "GUY", "PRY", "PER", "SUR", "URY", "VEN"
  )
  central_america <- c("BLZ", "CRI", "SLV", "GTM", "HND", "MEX", "NIC", "PAN")
  caribbean <- c(
    "AIA", "ATG", "ABW", "BHS", "BRB", "BES", "BMU", "VGB",
    "CYM", "CUB", "CUW", "DMA", "DOM", "GRD", "GLP", "HTI",
    "JAM", "MTQ", "MSR", "PRI", "BLM", "KNA", "LCA", "MAF",
    "VCT", "SXM", "TTO", "TCA", "VIR"
  )
  se_asia <- c(
    "BRN", "KHM", "IDN", "LAO", "MYS", "MMR", "PHL", "SGP",
    "THA", "TLS", "VNM"
  )

  data.frame(ISO_A0 = iso3_vector) %>%
    dplyr::mutate(
      un_region = suppressWarnings(
        countrycode::countrycode(.data$ISO_A0, origin = "iso3c", destination = "un.region.name")
      ),
      un_subregion = suppressWarnings(
        countrycode::countrycode(.data$ISO_A0, origin = "iso3c", destination = "un.regionsub.name")
      ),
      country_name = countrycode::countrycode(.data$ISO_A0, origin = "iso3c", destination = "country.name"),
      od_region = dplyr::case_when(
        # Manual cases
        .data$ISO_A0 == "TWN" ~ "East & Southeast Asia",
        .data$ISO_A0 %in% c("MYT", "REU") ~ "Sub-Saharan Africa",
        .data$ISO_A0 == "WLF" ~ "Pacific Islands",
        .data$ISO_A0 %in% south_america ~ "South America",
        .data$ISO_A0 %in% central_america ~ "North & Central America",
        .data$ISO_A0 == "USA" ~ "North & Central America",
        .data$ISO_A0 %in% caribbean ~ "Caribbean",
        .data$un_subregion %in% c("Eastern Asia", "South-eastern Asia") ~ "East & Southeast Asia",
        .data$ISO_A0 %in% se_asia ~ "East & Southeast Asia",
        .data$un_subregion == "Southern Asia" ~ "South Asia",
        .data$un_subregion %in% c("Melanesia", "Micronesia", "Polynesia") ~ "Pacific Islands",
        .data$ISO_A0 %in% c("AUS", "NZL") ~ "Pacific Islands",
        .data$un_subregion %in% c(
          "Sub-Saharan Africa", "Western Africa", "Eastern Africa",
          "Middle Africa", "Southern Africa"
        ) ~ "Sub-Saharan Africa",
        .data$un_region == "Europe" ~ "Europe, Middle East & North Africa",
        .data$un_subregion %in% c("Western Asia", "Northern Africa") ~ "Europe, Middle East & North Africa",
        TRUE ~ "Other"
      )
    ) %>%
    dplyr::select("ISO_A0", "country_name", "od_region")
}

#' Add OpenDengue regions
#'
#' Adds an `od_region` column to `df`, using [get_od_regions()].
#'
#' @param df A data frame with a column of ISO3 codes.
#' @param iso_col Name of the ISO3 column. Default `"ISO_A0"`.
#' @return `df` with an added `od_region` column.
#' @export
add_od_regions <- function(df, iso_col = "ISO_A0") {
  regions <- get_od_regions(df[[iso_col]])
  names(regions)[1] <- iso_col

  df %>%
    dplyr::left_join(regions, by = iso_col) %>%
    dplyr::select(-"country_name")
}
