#' Compare authorities side by side
#'
#' Takes any table returned by the package and lays out one measure with
#' a row per year and a column per authority. With exactly two
#' authorities it adds the difference and the ratio between them.
#'
#' This is a convenience. The tables are ordinary data frames, so
#' `dplyr::filter()` and `tidyr::pivot_wider()` do the same job and more.
#'
#' @param data A table from [sh_lahs()], [sh_revenue()], [sh_capital()],
#'   [sh_housing_finance()] or one of the workbook readers.
#' @param la Names or 'ONS' codes of the authorities to compare, as in
#'   [sh_lahs()] and [sh_areas()]. Names are matched ignoring case; part
#'   of a name is enough if it picks out one authority.
#' @param variable The variable to compare: the name of a column, or for
#'   a table with one figure to a row a value of its `measure` column.
#'   Can be left out when the table holds only one.
#' @param measure The earlier name of `variable`. Still accepted.
#' @param years Optional financial years, by starting year.
#' @param authorities The earlier name of `la`. Still accepted.
#' @return A tibble with `year`, `year_start` and one column per
#'   authority; with two authorities, also `difference` (first minus
#'   second) and `ratio` (first divided by second).
#' @examplesIf interactive()
#' # Two boroughs that went different ways after the Localism Act 2011:
#' # Hammersmith and Fulham cut its waiting list by 95 per cent, Islington's grew
#' x <- sh_lahs(c("council stock", "waiting list"))
#' sh_compare(x, c("Hammersmith and Fulham", "Islington"), "waiting_list", years = 2010:2015)
#'
#' # Spending on council housing repairs, side by side
#' fin <- sh_housing_finance("hra_repairs")
#' sh_compare(fin, c("Islington", "Hackney"))
#' @export
sh_compare <- function(data, la, variable = NULL, years = NULL, authorities = NULL,
                       measure = NULL) {
  measure <- use_variable(variable, measure)
  # The readers call this argument `la`; so does this function. The
  # earlier name still works.
  if (missing(la)) la <- authorities
  authorities <- la
  variable <- measure_as_named(measure, data)
  original <- data
  if (!all(c("la_code", "la_name", "year_start") %in% names(data))) {
    cli::cli_abort("{.arg data} must be a table returned by this package.")
  }
  data <- as.data.frame(data)

  # Which rows hold the measure, and which column holds its value?
  if ("value" %in% names(data)) {
    key <- intersect(c("line", "item", "measure", "concept", "variable"), names(data))[1]
    if (!is.null(variable)) {
      if (is.na(key)) cli::cli_abort("This table has no column to choose {.arg measure} from.")
      keep <- tolower(data[[key]]) %in% tolower(variable)
      if (!any(keep)) {
        near <- near_matches(variable, unique(data[[key]]))
        cli::cli_abort(c("{.val {variable}} is not in column {.field {key}}.",
                         "i" = if (length(near)) "Did you mean {.val {near}}?" else "Check the values of that column."))
      }
      data <- data[keep, , drop = FALSE]
    } else if (!is.na(key) && length(unique(data[[key]])) > 1L) {
      cli::cli_abort(c("The table holds several measures.",
                       "i" = "Choose one with {.arg measure}: {.val {utils::head(unique(data[[key]]), 6)}}."))
    }
    if (!is.na(key) && key != "measure" && "measure" %in% names(data) &&
        length(unique(data$measure)) > 1L) {
      cli::cli_abort(c("{.val {variable}} has several columns of the form.",
                       "i" = "Filter the table to one {.field measure} first: {.val {unique(data$measure)}}."))
    }
    value <- data$value
  } else {
    if (is.null(variable) || length(variable) != 1L) {
      cli::cli_abort("Say which column to compare with {.arg variable}.")
    }
    col <- names(data)[match(tolower(variable), tolower(names(data)))]
    if (is.na(col)) cli::cli_abort("Column {.val {variable}} is not in the table.")
    value <- data[[col]]
  }
  if (!is.null(years)) {
    keep <- data$year_start %in% as.integer(years)
    data <- data[keep, , drop = FALSE]
    value <- value[keep]
  }

  # Names are read the same way as in sh_areas(): by ONS code, by name
  # without regard to case or punctuation, and "Hull" finds Kingston upon
  # Hull, not Solihull.
  if (!is.character(authorities) || !length(authorities) || anyNA(authorities)) {
    cli::cli_abort("{.arg la} must be the names or ONS codes of the authorities to compare.",
                   class = "socialhousingR_bad_argument")
  }
  chosen <- vapply(authorities, function(a) resolve_la(a, data), character(1), USE.NAMES = FALSE)
  chosen <- unique(chosen)

  yrs <- sort(unique(data$year_start[data$la_name %in% chosen]))
  out <- tibble::tibble(year_start = yrs, year = fy_label(yrs))
  for (nm in chosen) {
    rows <- data$la_name == nm & !is.na(data$la_name)
    if (anyDuplicated(data$year_start[rows])) {
      cli::cli_abort("{.val {nm}} has more than one row per year. Filter the table first.")
    }
    out[[nm]] <- value[rows][match(yrs, data$year_start[rows])]
  }
  tell_source(original, variable)
  if (length(chosen) == 2L && is.numeric(out[[chosen[1]]]) && is.numeric(out[[chosen[2]]])) {
    out$difference <- out[[chosen[1]]] - out[[chosen[2]]]
    out$ratio <- out[[chosen[1]]] / out[[chosen[2]]]
  }
  out
}
