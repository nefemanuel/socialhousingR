#' Figures that fail a plausibility check
#'
#' Published returns contain some figures that cannot be right, or that
#' mean something other than they seem to. The package never changes a
#' published figure. This lists the doubtful ones in a table so that you
#' can decide what to do with them.
#'
#' @section What is checked:
#' * **A rate above 100 per cent or below zero.** For example Bromley's
#'   return for 2020-21 gives 1,056 vacant council homes against a stock
#'   of 18, a vacancy rate of 5,867 per cent.
#' * **A rate of 50 per cent or more.** Usually a very small base: an
#'   authority that has transferred its stock and reports its last few
#'   homes.
#' * **Two counts of the same thing that disagree.** The Local Authority
#'   Housing Statistics ask for vacant council homes twice (questions
#'   E1a and E2 total). The two answers differ by more than a fifth, and
#'   by more than ten homes, in about 630 returns. Checked when
#'   `vacancy_rate` is asked for.
#' * **A break in a series.** Council stock that more than doubles or
#'   halves in a year, from a base of 500 homes or more. Doubling is what
#'   homes arriving from another public landlord looks like (new town
#'   corporations in Milton Keynes, Basildon and Redditch; the Greater
#'   London Council in Tower Hamlets and the City of London). Halving is
#'   usually a transfer to a housing association. Either way, a rate
#'   that uses stock from before the break as its base will mislead: the
#'   City of London reports 199 homes in 1980-81 and 1,311 Right to Buy
#'   sales by 1991-92.
#'
#' Reading data with a worked-out rate in it runs the first three checks
#' and the console says how many figures failed. `sh_checks()` gives the
#' list at any time, including after the table has been filtered.
#'
#' @param data A table returned by this package, in the wide layout.
#'
#' @return A tibble with one row per doubtful figure: `la_code`,
#'   `la_name`, `year`, `year_label`, `measure`, `value` and `problem`.
#'   No rows means nothing failed.
#' @examples
#' \dontshow{
#' # Run on the bundled sample, so that this page is checked without a download.
#' old <- options(socialhousingR.use_samples = TRUE)
#' x <- sh_checks(sh_lahs(c("council stock", "vacancy rate"), years = 2019:2021))
#' stopifnot(any(x$la_name == "Bromley"))
#' options(old)
#' }
#' @examplesIf interactive()
#' # 1. Which vacancy rates cannot be right?
#' empty <- sh_lahs(c("council stock", "vacant_council", "vacancy_rate"))
#' doubt <- sh_checks(empty)
#' doubt[doubt$problem == "outside 0 to 100 per cent", ]
#' table(doubt$problem)
#'
#' # 2. Leave the doubtful figures out before ranking
#' bad <- paste(doubt$la_code, doubt$year)
#' sound <- empty[!paste(empty$la_code, empty$year) %in% bad & empty$year == 2024, ]
#' head(sound[order(-sound$vacancy_rate), c("la_name", "vacancy_rate")])
#'
#' # 3. Where did council stock jump? A base year before the jump will
#' # overstate the share sold under Right to Buy.
#' stock <- sh_lahs(c("council stock", "rtb sales"))
#' breaks <- sh_checks(stock)
#' breaks[breaks$value > 5000, c("la_name", "year_label", "value", "problem")]
#' @export
sh_checks <- function(data) {
  check_frame(data)
  empty <- tibble::tibble(la_code = character(), la_name = character(), year = integer(),
                          year_label = character(), measure = character(), value = numeric(),
                          problem = character())
  if ("value" %in% names(data) && "measure" %in% names(data)) {
    cli::cli_abort(c(
      "{.fn sh_checks} needs the wide layout, with one column per measure.",
      "i" = "Read the data with {.code format = \"wide\"} (the default)."
    ), class = "socialhousingR_bad_argument")
  }
  d <- as.data.frame(data, stringsAsFactors = FALSE)
  out <- list()
  add <- function(rows, measure, problem) {
    if (!any(rows)) return(invisible())
    out[[length(out) + 1L]] <<- data.frame(
      la_code = d$la_code[rows], la_name = d$la_name[rows], year = d$year[rows],
      year_label = year_label(d$year[rows]), measure = measure, value = d[[measure]][rows],
      problem = rep_len(problem, sum(rows)), stringsAsFactors = FALSE)
  }
  notes <- attr(data, "sh_notes")
  code_of <- function(nm) if (is.null(notes)) NA_character_ else tolower(notes$code[match(nm, notes$name)])
  num <- setdiff(names(d)[vapply(d, is.numeric, logical(1))], c("year", "quarter"))

  # Rates outside what is possible, or unusually high.
  spec <- aggregate_spec("lahs")
  pct <- num[grepl("(_rate|_share)$", num) | num %in% spec$name[spec$unit %in% "percent"]]
  for (m in pct) {
    v <- d[[m]]
    add(!is.na(v) & (v > 100 | v < 0), m, "outside 0 to 100 per cent")
    add(!is.na(v) & v >= 50 & v <= 100, m, "50 per cent or more: check the base")
  }

  # A break in council stock.
  stock <- num[num %in% c("council_stock", "a1a") | code_of(num) %in% "a1a"]
  for (m in stock) {
    o <- order(d$la_code, d$year)
    v <- d[[m]][o]; la <- d$la_code[o]; yr <- d$year[o]
    prev <- c(NA, v[-length(v)])
    same <- c(FALSE, la[-1] == la[-length(la)] & yr[-1] == yr[-length(yr)] + 1L)
    ok <- same & !is.na(v) & !is.na(prev) & prev >= 500 & v >= 500
    up <- ok & v / prev > 2
    down <- ok & v / prev < 0.5
    rows <- rep(FALSE, nrow(d)); rows[o[up]] <- TRUE
    add(rows, m, "more than doubled in a year: homes may have arrived from another landlord")
    rows <- rep(FALSE, nrow(d)); rows[o[down]] <- TRUE
    add(rows, m, "more than halved in a year: homes may have been transferred away")
  }
  found <- if (length(out)) do.call(rbind, out) else as.data.frame(empty)

  # Checks made when the data was read, which needed figures not in the table.
  stored <- attr(data, "sh_checks")
  if (!is.null(stored) && nrow(stored)) {
    here <- paste(stored$la_code, stored$year) %in% paste(d$la_code, d$year) & stored$measure %in% names(d)
    found <- rbind(found, stored[here, names(found), drop = FALSE])
  }
  found <- found[!duplicated(found[c("la_code", "year", "measure", "problem")]), , drop = FALSE]
  found <- found[order(found$la_name, found$year, found$measure), , drop = FALSE]
  rownames(found) <- NULL
  tibble::as_tibble(found)
}

# Checks run while a worked-out rate is being built, when the two counts
# of vacant homes are both to hand.
checks_at_read <- function(base, values, agg_names) {
  key <- stats::setNames(names(base), tolower(names(base)))
  out <- NULL
  if ("vacancy_rate" %in% agg_names && all(c("e1a", "e2dc") %in% names(key))) {
    a <- suppressWarnings(as.numeric(base[[key[["e1a"]]]]))
    b <- suppressWarnings(as.numeric(base[[key[["e2dc"]]]]))
    rows <- !is.na(a) & !is.na(b) & abs(a - b) > pmax(10, 0.2 * pmax(a, b))
    if (any(rows)) {
      out <- data.frame(
        la_code = base$la_code[rows], la_name = base$la_name[rows], year = base$year[rows],
        year_label = year_label(base$year[rows]), measure = "vacancy_rate",
        value = values[["vacancy_rate"]][rows],
        problem = "the return's two counts of vacant homes differ by more than a fifth",
        stringsAsFactors = FALSE)
    }
  }
  out
}
