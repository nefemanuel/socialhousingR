#' Put money in real terms
#'
#' Converts cash figures to the prices of one financial year, using HM
#' Treasury's GDP deflator. This is the deflator the government and most
#' studies of local authority spending use. The series shipped with the
#' package runs from 1955-56 to 2025-26 and comes from the October 2026
#' (Budget) release; see [sh_deflators()].
#'
#' Only use this on money. The function cannot tell whether a column
#' holds pounds, dwellings or households.
#'
#' @param data A table returned by this package, or any data frame with a
#'   `year` column giving the financial year as its starting year
#'   (`2015` for 2015-16).
#' @param base_year The financial year whose prices to use, as its
#'   starting year. The default is the latest year in the deflator
#'   series.
#' @param value Name of the column holding the cash figures.
#'
#' @return `data` with two columns added: `value_real`, the figure in
#'   `base_year` prices, and `price_year`, the label of that year. Rows
#'   for years outside the deflator series get `NA`.
#' @examples
#' # Was 2,513 in 2009-10 more or less than 1,425 in 2017-18, in real terms?
#' cash <- data.frame(year = c(2009, 2017), value = c(2513, 1425))
#' sh_deflate(cash, base_year = 2017)
#' @seealso [sh_deflators()]
#' @export
sh_deflate <- function(data, base_year = NULL, value = "value") {
  if (!is.data.frame(data) || !"year" %in% names(data)) {
    cli::cli_abort("{.arg data} must be a data frame with a {.field year} column.")
  }
  if (!value %in% names(data)) {
    cli::cli_abort("Column {.val {value}} was not found in {.arg data}.")
  }
  if (!is.numeric(data[[value]])) {
    cli::cli_abort("Column {.val {value}} must be numeric.")
  }
  defl <- sh_deflators()
  if ("value_real" %in% names(data) && identical(value, "value")) {
    cli::cli_warn(c(
      "{.arg data} already has a {.field value_real} column; it has been replaced.",
      "i" = "Figures are deflated from the cash {.field value} column."
    ))
  }
  if (is.null(base_year)) base_year <- max(defl$year)
  if (length(base_year) != 1L) {
    cli::cli_abort("{.arg base_year} must be one financial year.", class = "socialhousingR_bad_argument")
  }
  base_year <- check_years(base_year, "base_year")
  base <- defl$index[match(base_year, defl$year)]
  if (is.na(base)) {
    cli::cli_abort(c(
      "No deflator is available for {.val {year_label(base_year)}}.",
      "i" = "The series runs from {.val {min(defl$year_label)}} to {.val {max(defl$year_label)}}."
    ), class = "socialhousingR_no_deflator")
  }
  idx <- defl$index[match(as.integer(data$year), defl$year)]
  missing_years <- sort(unique(data$year[is.na(idx) & !is.na(data$year)]))
  if (length(missing_years)) {
    cli::cli_warn("No deflator for {.val {year_label(missing_years)}}; those rows are {.code NA}.")
  }
  data$value_real <- data[[value]] * base / idx
  data$price_year <- year_label(base_year)
  data
}

#' The GDP deflator series used by `sh_deflate()`
#'
#' @return A tibble with one row per financial year: `year` (starting
#'   year), `year_label`, `index` (2025-26 = 100) and `release`, the HM
#'   Treasury release the figures come from.
#' @examples
#' tail(sh_deflators())
#' @export
sh_deflators <- function() {
  d <- sh_extdata("gdp_deflator.csv")
  tibble::tibble(year = as.integer(d$year), year_label = d$year_label,
                 index = as.numeric(d$index), release = d$release)
}
