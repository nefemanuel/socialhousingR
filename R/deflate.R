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
#'   `year` column giving the financial year, as its starting year
#'   (`2015`) or in full (`"2015-16"`).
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
  data <- with_year_start(data)
  if (!is.data.frame(data) || !"year_start" %in% names(data)) {
    cli::cli_abort("{.arg data} must be a data frame with a {.field year} column.")
  }
  if (!value %in% names(data)) {
    cli::cli_abort("Column {.val {value}} was not found in {.arg data}.")
  }
  if (!is.numeric(data[[value]])) {
    cli::cli_abort("Column {.val {value}} must be numeric.")
  }
  unread <- is.na(data$year_start)
  if (any(unread)) {
    shown <- if ("year" %in% names(data)) unique(as.character(data$year[unread])) else character()
    cli::cli_warn(c(
      "The year of {sum(unread)} row{?s} could not be read, so {?it is/they are} {.code NA}.",
      "i" = if (length(shown)) "Not read: {.val {utils::head(shown, 5)}}.",
      "i" = "Give years as {.code 2015} or {.val 2015-16}."
    ), class = "socialhousingR_bad_year")
  }
  defl <- sh_deflators()
  if ("value_real" %in% names(data) && identical(value, "value")) {
    cli::cli_warn(c(
      "{.arg data} already has a {.field value_real} column; it has been replaced.",
      "i" = "Figures are deflated from the cash {.field value} column."
    ))
  }
  if (is.null(base_year)) base_year <- max(defl$year_start)
  if (length(base_year) != 1L) {
    cli::cli_abort("{.arg base_year} must be one financial year.", class = "socialhousingR_bad_argument")
  }
  base_year <- check_years(base_year, "base_year")
  base <- defl$index[match(base_year, defl$year_start)]
  if (is.na(base)) {
    cli::cli_abort(c(
      "No deflator is available for {.val {fy_label(base_year)}}.",
      "i" = "The series runs from {.val {min(defl$year)}} to {.val {max(defl$year)}}."
    ), class = "socialhousingR_no_deflator")
  }
  idx <- defl$index[match(as.integer(data$year_start), defl$year_start)]
  missing_years <- sort(unique(data$year_start[is.na(idx) & !is.na(data$year_start)]))
  if (length(missing_years)) {
    cli::cli_warn("No deflator for {.val {fy_label(missing_years)}}; those rows are {.code NA}.")
  }
  data$value_real <- data[[value]] * base / idx
  data$price_year <- fy_label(base_year)
  data
}

#' The GDP deflator series used by `sh_deflate()`
#'
#' @return A tibble with one row per financial year: `year`
#'   (`"2015-16"`), `year_start`, `index` (2025-26 = 100) and `release`, the HM
#'   Treasury release the figures come from.
#' @examples
#' tail(sh_deflators())
#' @export
sh_deflators <- function() {
  d <- sh_extdata("gdp_deflator.csv")
  tibble::tibble(year_start = as.integer(d$year_start), year = d$year,
                 index = as.numeric(d$index), release = d$release)
}
