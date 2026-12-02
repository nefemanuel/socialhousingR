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
#' * **An unusually high rate** (50 per cent or more by default). Usually a very small base: an
#'   authority that has transferred its stock and reports its last few
#'   homes.
#' * **Two counts of the same thing that disagree.** The Local Authority
#'   Housing Statistics ask for vacant council homes twice (questions
#'   E1a and E2 total). By default they are listed when the two answers
#'   differ by more than a fifth and by more than ten homes, which is
#'   about 630 returns. Checked when
#'   `vacancy_rate` is asked for.
#' * **A break in a series.** Council stock that, by default, more than
#'   doubles or halves in a year from a base of 500 homes or more. A jump
#'   is what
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
#' @param high_rate A rate at or above this many per cent is listed as
#'   unusually high. The default is `50`. `Inf` turns the check off.
#' @param count_gap How far apart the two counts of vacant homes may be
#'   before they are listed, as a share of the larger: the default `0.2`
#'   is a fifth. Differences of ten homes or fewer are never listed.
#'   `Inf` turns the check off.
#' @param stock_jump How many times larger or smaller council stock must
#'   be than the year before to be listed. The default is `2` (doubled or
#'   halved). `Inf` turns the check off.
#' @param min_stock Stock changes are only listed when both years are at
#'   least this many homes. The default is `500`.
#'
#' @section Choosing the thresholds:
#' Only the first check, a rate outside 0 to 100, is a matter of fact.
#' The other three are judgements about what deserves a second look, and
#' the defaults are this package's choices, not the publisher's. With the
#' defaults the full Local Authority Housing Statistics give about 950
#' rows, nearly all from the unusually-high and conflicting-count checks.
#' Tighten or loosen them to suit the question: `high_rate = 20` for a
#' study of vacancy, `stock_jump = 1.25` to find every sizeable transfer.
#'
#' @return A tibble with one row per doubtful figure: `la_code`,
#'   `la_name`, `year`, `year_start`, `measure`, `value` and `problem`.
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
#' bad <- paste(doubt$la_code, doubt$year_start)
#' sound <- empty[!paste(empty$la_code, empty$year_start) %in% bad & empty$year_start == 2024, ]
#' head(sound[order(-sound$vacancy_rate), c("la_name", "vacancy_rate")])
#'
#' # 3. Where did council stock jump? A base year before the jump will
#' # overstate the share sold under Right to Buy.
#' stock <- sh_lahs(c("council stock", "rtb sales"))
#' breaks <- sh_checks(stock)
#' breaks[breaks$value > 5000, c("la_name", "year", "value", "problem")]
#'
#' # 4. Your own thresholds: every rise or fall of a quarter or more
#' sh_checks(stock, stock_jump = 1.25, min_stock = 1000)
#' @export
sh_checks <- function(data, high_rate = 50, count_gap = 0.2, stock_jump = 2, min_stock = 500) {
  check_frame(data)
  for (arg in c("high_rate", "count_gap", "stock_jump", "min_stock")) {
    v <- get(arg)
    if (!is.numeric(v) || length(v) != 1L || is.na(v) || v < 0) {
      cli::cli_abort("{.arg {arg}} must be one number, zero or more.",
                     class = "socialhousingR_bad_argument")
    }
  }
  if (stock_jump < 1) {
    cli::cli_abort("{.arg stock_jump} must be 1 or more: {.val {2}} means doubled or halved.",
                   class = "socialhousingR_bad_argument")
  }
  empty <- tibble::tibble(la_code = character(), la_name = character(), year_start = integer(),
                          year = character(), measure = character(), value = numeric(),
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
      la_code = d$la_code[rows], la_name = d$la_name[rows], year_start = d$year_start[rows],
      year = fy_label(d$year_start[rows]), measure = measure, value = d[[measure]][rows],
      problem = rep_len(problem, sum(rows)), stringsAsFactors = FALSE)
  }
  notes <- attr(data, "sh_notes")
  code_of <- function(nm) if (is.null(notes)) NA_character_ else tolower(notes$code[match(nm, notes$name)])
  num <- setdiff(names(d)[vapply(d, is.numeric, logical(1))], c("year_start", "year_end", "quarter"))

  # Rates outside what is possible, or unusually high.
  spec <- aggregate_spec("lahs")
  pct <- num[grepl("(_rate|_share)$", num) | num %in% spec$name[spec$unit %in% "percent"]]
  for (m in pct) {
    v <- d[[m]]
    add(!is.na(v) & (v > 100 | v < 0), m, "outside 0 to 100 per cent")
    add(!is.na(v) & v >= high_rate & v <= 100, m, "unusually high: check the base")
  }

  # A break in council stock.
  stock <- num[num %in% c("council_stock", "a1a") | code_of(num) %in% "a1a"]
  for (m in stock) {
    o <- order(d$la_code, d$year_start)
    v <- d[[m]][o]; la <- d$la_code[o]; yr <- d$year_start[o]
    prev <- c(NA, v[-length(v)])
    same <- c(FALSE, la[-1] == la[-length(la)] & yr[-1] == yr[-length(yr)] + 1L)
    ok <- same & !is.na(v) & !is.na(prev) & prev >= min_stock & v >= min_stock & prev > 0
    up <- ok & v / prev > stock_jump
    down <- ok & v / prev < 1 / stock_jump
    rows <- rep(FALSE, nrow(d)); rows[o[up]] <- TRUE
    add(rows, m, "jumped in a year: homes may have arrived from another landlord")
    rows <- rep(FALSE, nrow(d)); rows[o[down]] <- TRUE
    add(rows, m, "fell sharply in a year: homes may have been transferred away")
  }
  found <- if (length(out)) do.call(rbind, out) else as.data.frame(empty)

  # Checks made when the data was read, which needed figures not in the table.
  stored <- attr(data, "sh_checks")
  if (!is.null(stored) && nrow(stored)) {
    here <- paste(stored$la_code, stored$year_start) %in% paste(d$la_code, d$year_start) & stored$measure %in% names(d) &
      abs(stored$count_a - stored$count_b) > pmax(10, count_gap * pmax(stored$count_a, stored$count_b))
    found <- rbind(found, stored[here, names(found), drop = FALSE])
  }
  found <- found[!duplicated(found[c("la_code", "year_start", "measure", "problem")]), , drop = FALSE]
  found <- found[order(found$la_name, found$year_start, found$measure), , drop = FALSE]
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
    rows <- !is.na(a) & !is.na(b) & abs(a - b) > 10
    if (any(rows)) {
      out <- data.frame(
        la_code = base$la_code[rows], la_name = base$la_name[rows], year_start = base$year_start[rows],
        year = fy_label(base$year_start[rows]), measure = "vacancy_rate",
        value = values[["vacancy_rate"]][rows],
        problem = "the return's two counts of vacant homes differ",
        count_a = a[rows], count_b = b[rows],
        stringsAsFactors = FALSE)
    }
  }
  out
}
