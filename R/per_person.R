#' Put figures on a per-person basis
#'
#' Divides a value by the population of the same area and year. The
#' package does not ship population estimates, so you supply them: a
#' table with `la_code`, `year` and `population`, for example the Office
#' for National Statistics mid-year estimates. A financial year is
#' matched to the mid-year estimate for the calendar year it starts in
#' (2015-16 to mid-2015), which is the usual convention.
#'
#' Use the same boundaries in both tables. Figures returned with
#' `geography = "latest"` match current local authority codes.
#'
#' @param data A table returned by this package, or any data frame with
#'   `la_code` and `year`.
#' @param population A data frame with columns `la_code`, `year` and
#'   `population`.
#' @param value Name of the column to divide. Use `"value_real"` after
#'   [sh_deflate()].
#'
#' @return `data` with two columns added: `population` and `per_person`.
#'   Rows with no matching population get `NA`, with a warning.
#' @examples
#' # Spending per resident: divide by a population you supply
#' spend <- data.frame(la_code = "E09000019", year_start = 2015L, value = 5000)
#' pop <- data.frame(la_code = "E09000019", year_start = 2015L, population = 227692)
#' sh_per_person(spend, pop)
#' @seealso [sh_deflate()]
#' @export
sh_per_person <- function(data, population, value = "value") {
  data <- with_year_start(data)
  population <- with_year_start(population)
  need <- c("la_code", "year_start")
  if (!is.data.frame(data) || !all(need %in% names(data))) {
    cli::cli_abort("{.arg data} must be a data frame with {.field la_code} and {.field year} columns.")
  }
  if (!is.data.frame(population) || !all(c(need, "population") %in% names(population))) {
    cli::cli_abort("{.arg population} must have columns {.field la_code}, {.field year} and {.field population}.")
  }
  if (!value %in% names(data) || !is.numeric(data[[value]])) {
    cli::cli_abort("Column {.val {value}} must be a numeric column of {.arg data}.")
  }
  key_p <- paste(population$la_code, as.integer(population$year_start))
  if (anyDuplicated(key_p)) {
    cli::cli_abort("{.arg population} has more than one row for some areas and years.")
  }
  m <- match(paste(data$la_code, as.integer(data$year_start)), key_p)
  if (anyNA(m)) {
    n <- length(unique(data$la_code[is.na(m)]))
    cli::cli_warn("No population for {sum(is.na(m))} row{?s} ({n} area{?s}); those rows are {.code NA}.")
  }
  pop <- suppressWarnings(as.numeric(population$population))
  not_a_number <- is.na(pop) & !is.na(population$population)
  if (any(not_a_number)) {
    cli::cli_warn(c(
      "{sum(not_a_number)} population figure{?s} {?is/are} not {?a number/numbers}, so {?that row is/those rows are} {.code NA}.",
      "i" = "For example {.val {utils::head(as.character(population$population[not_a_number]), 3)}}. Take out commas and other text first."
    ), class = "socialhousingR_bad_population")
  }
  if (any(!is.na(pop) & pop <= 0)) {
    cli::cli_abort("{.arg population} has values that are zero or negative.",
                   class = "socialhousingR_bad_argument")
  }
  data$population <- pop[m]
  data$per_person <- data[[value]] / data$population
  data
}
