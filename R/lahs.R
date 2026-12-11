#' Local Authority Housing Statistics for England
#'
#' Reads the LAHS open data file published by the Ministry of Housing,
#' Communities and Local Government and returns it as a tidy table with
#' one row per local authority per financial year.
#'
#' LAHS is an annual return. It has no monthly or quarterly figures, so
#' every row has `frequency = "annual"` and a period running from 1 April
#' to 31 March. Some LAHS questions are snapshots at 31 March and others
#' are totals for the year; see [sh_dictionary()].
#'
#' @section Whose housing:
#' LAHS is completed by local authorities, but not every question is about
#' council-owned homes. Stock, sales and rent questions describe the
#' authority's own housing; the housing register and affordable housing
#' supply describe the whole area, including housing association homes.
#' With `format = "long"` each row has a `landlord` column, taken from a
#' classification of the publisher's data dictionary; see
#' [sh_dictionary()] for how each label was reached.
#'
#' @section Missing values:
#' The publisher marks missing cells as `[x]` (not available), `[z]` (not
#' applicable) and `[s]` (suppressed because of data quality concerns).
#' These become `NA` in `value` and are kept in `flag` in long format.
#' Around thirty variables hold text answers, not numbers; they are
#' returned as character columns.
#'
#' @section Boundaries:
#' Local authorities have been merged several times: in 2009, 2019, 2020,
#' 2021 and 2023. `geography` says which boundaries a table uses.
#'
#' * `"as_published"` (the default) leaves every figure with the
#'   authority that made the return that year. Nothing is added up.
#' * A year, for example `geography = 2015`, puts every figure on the
#'   boundaries in place that year. Authorities that had merged by then
#'   are added together. Authorities created later cannot be split back,
#'   so their rows are left as published and the console says which.
#' * `"latest"` uses the newest boundaries the package holds (those of
#'   2023-24 and 2024-25), which gives areas that match across every
#'   year. A year newer than that falls back to the latest, and the
#'   console says so.
#'
#' Adding is right for counts and money. It is wrong for averages, rents,
#' rates and percentages, which you should recompute from their
#' components; the totals and rates in [sh_aggregates()] are worked out
#' after the adding. If any merged authority has a missing value the
#' total is `NA`.
#'
#' @param measures What to return: plain names such as `"waiting_list"`
#'   or `"council_stock"` (see [sh_find()]), or LAHS question codes such
#'   as `"cc1a"`. Totals and rates this package works out, such as
#'   `"vacancy_rate"`, can be asked for in the same way: see
#'   [sh_aggregates()]. `NULL` returns every published variable, and
#'   an empty pair of quotes, `sh_lahs("")`, lists the measures there
#'   are to choose from.
#' @param names How measures are named in the result. `"auto"` (default)
#'   keeps what you typed, and uses plain names when you ask for
#'   everything or for a section. `"plain"` always uses plain names and
#'   `"code"` always uses the publisher's codes. Either way,
#'   [sh_notes()] gives the meaning and code of every measure returned.
#' @param years Integer vector of financial years by their starting year
#'   (`2024` for 2024-25). `NULL` returns all years.
#' @param section Optional LAHS section letters, such as `"a"` or
#'   `c("a", "c")`. Selects every variable whose code belongs to one of
#'   them. Section C codes begin `cc`, so `"c"` and `"cc"` both work.
#'   Ignored when `variables` is given.
#' @param geography Which local authority boundaries to use.
#'   `"as_published"` (the default) leaves each figure with the authority
#'   that reported it. A year, such as `2015` or `"2015-16"`, puts every
#'   figure on the boundaries in place that year, adding merged
#'   authorities together. `"latest"` uses the newest boundaries the
#'   package holds. If the year asked for is newer than those, the latest
#'   are used and the console says which. See the section on boundaries
#'   in [sh_lahs()].
#' @param format `"wide"` (default) gives one column per variable.
#'   `"long"` gives one row per variable with `value`, `raw`, `flag` and
#'   `landlord` columns, and is the only shape that keeps the publisher's
#'   missing-value markers.
#' @param drop For `format = "long"` only. `"not_applicable"` (default)
#'   leaves out rows the publisher marked `[z]`, which is about four
#'   fifths of the LAHS file. `"none"` keeps every row. `"missing"` leaves
#'   out every row with no value. With every variable and `"none"` the
#'   table has nearly ten million rows and needs about 2 GB of memory, so
#'   choose measures or years first.
#' @param file Optional path to a copy of the LAHS open data CSV. When
#'   `NULL` the file is downloaded and cached.
#' @param refresh Download a fresh copy even if one is cached.
#'
#' @return A tibble. Identifying columns are `nation`, `la_code`,
#'   `la_name`, `year`, `year_start`, `year_end`, `period_start`, `period_end`,
#'   `frequency` and `status`.
#' @examples
#' \dontshow{
#' # Run on the bundled sample, so that this page is checked without a download.
#' old <- options(socialhousingR.use_samples = TRUE)
#' x <- sh_lahs(c("waiting list", "vacancy rate"), years = 2011:2013)
#' stopifnot(nrow(x) == 99, sum(x$waiting_list[x$year_start == 2011]) == 380301)
#' options(old)
#' }
#' @examplesIf interactive()
#' # The first call downloads the file (about 30 MB) and keeps a copy.
#' x <- sh_lahs(c("waiting list", "council stock", "rtb sales"))
#'
#' # 1. Waiting lists after the Localism Act 2011, which let councils decide who
#' # may join their list. England's lists were 1.85 million on 1 April 2012 and
#' # 1.18 million on 1 April 2016 (MHCLG). Lists are counted on 1 April, the end
#' # of the financial year, so 1 April 2012 is the row for 2011-12.
#' england <- aggregate(waiting_list ~ year, x, sum)
#' england[england$year %in% c("2011-12", "2015-16"), ]   # 1,851,884 and 1,184,750
#'
#' # The Guardian reported London's lists falling from 380,301 in 2012 to
#' # 255,729 in 2014
#' london <- sh_areas(x, region = "London")
#' aggregate(waiting_list ~ year, london[london$year_start %in% c(2011, 2013), ], sum)
#'
#' # Which London boroughs cut their lists most between those two dates?
#' was <- london[london$year_start == 2011, c("la_name", "waiting_list")]
#' now <- london[london$year_start == 2013, c("la_name", "waiting_list")]
#' change <- merge(was, now, by = "la_name", suffixes = c("_2012", "_2014"))
#' change$percent <- round(100 * (change$waiting_list_2014 / change$waiting_list_2012 - 1))
#' head(change[order(change$percent), ])        # Hammersmith and Fulham: down 95%
#'
#' # 2. Council stock. Cole and others (2015) put it at 1.7 million in 2014.
#' sum(x$council_stock[x$year_start == 2013], na.rm = TRUE)           # 1,668,772
#'
#' # 3. How much of each authority's council housing was sold under Right to Buy?
#' # Research on the policy's effects compares places by the share of their
#' # stock that was sold (for example Disney, Gathergood, Machin and Sandi on
#' # crime). Sales from 1980-81 to 1991-92 as a percentage of the stock in
#' # 1980-81, on today's boundaries so it can be joined to later outcomes:
#' b <- sh_lahs(c("council stock", "rtb sales"), years = 1980:1991, geography = "latest")
#' base <- b[b$year_start == 1980, c("la_code", "la_name", "council_stock")]
#' sold <- aggregate(rtb_sales ~ la_code, b, sum)
#' exposure <- merge(base, sold)
#' exposure <- exposure[exposure$council_stock > 1000, ]
#' exposure$percent_sold <- round(100 * exposure$rtb_sales / exposure$council_stock, 1)
#' summary(exposure$percent_sold)               # median about 26%
#' head(exposure[order(-exposure$percent_sold), ])
#'
#' # 4. A rate the package works out: the share of council homes standing empty
#' # A council with a handful of homes can show a rate near 100 per cent,
#' # so only those with 500 homes or more are ranked.
#' empty <- sh_lahs(c("council_stock", "vacant_council", "vacancy_rate"), years = 2023)
#' empty <- empty[which(empty$council_stock >= 500), ]
#' empty <- empty[order(-empty$vacancy_rate), ]
#' head(empty[, c("la_name", "council_stock", "vacant_council", "vacancy_rate")])
#'
#' # What do the columns mean, and which LAHS questions are they?
#' sh_notes(x)
#'
#' # Everything in section E (empty homes), with the publisher's markers kept
#' sh_lahs(section = "e", years = 2020:2024, format = "long")
#' @export
sh_lahs <- function(measures = NULL, years = NULL, section = NULL,
                    geography = "as_published",
                    format = c("wide", "long"),
                    drop = c("not_applicable", "none", "missing"),
                    names = c("auto", "plain", "code"),
                    file = NULL, refresh = FALSE) {
  geo <- check_geography(geography)
  format <- arg_match(format)
  drop <- arg_match(drop)
  names <- arg_match(names)
  measures <- check_names(measures, "measures")
  section <- check_names(section, "section")
  years <- check_years(years)
  check_flag(refresh, "refresh")

  if (is_blank(measures)) return(lahs_measures_list())
  measures <- tidy_measures(measures, "lahs")
  if (is.character(measures)) measures <- measures[!duplicated(tolower(measures))]   # asked for twice: returned once
  if (is.null(measures) && is.null(section) && missing(names) && interactive()) {
    cli::cli_inform(c("i" = "Returning every variable. To choose, search with {.code sh_find()} and ask by name, for example {.code sh_lahs(\"council_stock\")}."),
                    .frequency = "once", .frequency_id = "socialhousingR_lahs_all")
  }
  if (any(is_aggregate(measures))) {
    return(lahs_with_aggregates(measures, years, geography, format, drop, names, file, refresh))
  }
  if (geo$regroup) return(regroup_call(geo))
  geography <- geo$mode

  raw <- lahs_read(file, refresh)
  lay <- lahs_layout(raw$data)
  dat <- raw$data

  yr <- year_start(dat[[lay$year_start]])
  if (!is.null(years)) {
    check_years_found(years, yr, "LAHS")
    keep <- yr %in% years
    yr <- yr[keep]
  } else {
    keep <- rep(TRUE, nrow(dat))
  }

  # Take only the requested columns and rows: the file has 600 variables.
  vars <- lahs_select(lay$variables, resolve_names(measures, "lahs"), section)
  asked <- measure_names(names, vars, measures, "lahs")
  # Whether a column holds numbers is decided on the whole column, so it
  # does not change with the years asked for.
  parsed <- lapply(dat[vars], function(x) {
    p <- parse_values(x)
    list(value = p$value[keep], raw = p$raw[keep], flag = p$flag[keep], numeric = p$numeric)
  })
  stray <- vapply(parsed, function(p) sum(p$flag %in% "[text]"), integer(1))
  if (any(stray > 0L)) {
    cli::cli_inform(c(
      "!" = "{sum(stray)} cell{?s} of text in {sum(stray > 0L)} column{?s} of numbers {?was/were} set to {.code NA}: {.val {asked[stray > 0L]}}.",
      "i" = "The long format keeps the text in {.field raw} and flags it {.val [text]}."
    ))
  }
  id_col <- function(nm) dat[[nm]][keep]

  ids <- data.frame(
    la_code = id_col(lay$la_code),
    la_name = id_col(lay$la_name),
    year_start = yr,
    status = if (is.na(lay$status)) NA_character_ else id_col(lay$status),
    stringsAsFactors = FALSE
  )

  if (geography == "current") {
    if (is.na(lay$current_code)) {
      cli::cli_abort("This LAHS file has no current-boundary columns, so {.code geography = \"latest\"} is not available.")
    }
    agg <- lahs_aggregate(ids, parsed, id_col(lay$current_code), id_col(lay$current_name))
    ids <- agg$ids
    parsed <- agg$parsed
    cli::cli_inform(c("i" = "Values were added together into {lay$vintage} districts."),
                    .frequency = "once", .frequency_id = "socialhousingR_lahs_current")
    if (length(agg$not_added)) {
      left <- asked[match(agg$not_added, vars)]
      cli::cli_inform(c(
        "!" = "Not added, because {?it is an average or rate/they are averages or rates}: {.val {left}}.",
        "i" = "Merged authorities have {.code NA} there, flagged {.val [not additive]} in the long format. Work the figure out again from its parts."
      ))
    }
  }

  frame <- tibble::tibble(
    nation = "England",
    la_code = ids$la_code,
    la_name = ids$la_name,
    year_start = ids$year_start,
    year = fy_label(ids$year_start),
    period_start = fy_start(ids$year_start),
    period_end = fy_end(ids$year_start),
    frequency = "annual",
    status = ids$status
  )

  out <- if (format == "wide") {
    wide <- lapply(parsed, function(p) if (p$numeric) p$value else p$raw)
    names(wide) <- asked
    tibble::as_tibble(c(as.list(frame), wide))
  } else {
    lahs_long(frame, parsed, drop, measure_names = asked)
  }

  # A few rows come from returns the authority saved or never submitted.
  # The file still carries some figures for them, so say so.
  loose <- !is.na(out$status) & !grepl("^submitted$", out$status, ignore.case = TRUE) &
    !grepl(";", out$status, fixed = TRUE)
  if (any(loose)) {
    n_loose <- nrow(unique(out[loose, c("la_code", "year_start")]))
    cli::cli_inform(c(
      "i" = "{n_loose} authority-year{?s} in this result {?is/are} from {?a return/returns} the authority did not submit.",
      " " = "The {.field status} column marks them ({.val {unique(out$status[loose])}}). To leave them out: {.code subset(x, status == \"Submitted\")}."
    ), .frequency = "regularly", .frequency_id = "socialhousingR_lahs_status")
  }

  out <- set_notes(out, measure_notes(asked, vars, "lahs"))
  set_provenance(out, "Local Authority Housing Statistics open data (MHCLG)",
                 raw$url, raw$retrieved)
}

#' Local authority codes and the current district each belongs to
#'
#' Every English local authority that has made a housing return since
#' 1978-79, with the current district it now forms part of. The table
#' ships with the package and was built from the LAHS open data file, in
#' which the publisher records the April 2024 district for every row.
#' County councils are not included.
#'
#' @param file Optional path to a copy of the LAHS open data CSV, to
#'   rebuild the lookup from a newer release than the one shipped.
#' @return A tibble with one row per authority as published: `la_code`,
#'   `la_name`, `current_code`, `current_name`, `vintage` (the boundary
#'   year of the current codes, such as `"LAD24"`), and the first and last
#'   financial year in which the authority appears in LAHS.
#' @examples
#' lk <- sh_la_lookup()
#' lk[lk$la_code != lk$current_code, ]
#' @export
sh_la_lookup <- function(file = NULL) {
  if (is.null(file)) {
    lk <- tibble::as_tibble(sh_extdata("la_lookup.csv"))
    lk$first_year <- as.integer(lk$first_year)
    lk$last_year <- as.integer(lk$last_year)
    return(tibble::add_column(lk, nation = "England", .before = 1))
  }
  raw <- lahs_read(file, FALSE)
  lay <- lahs_layout(raw$data)
  if (is.na(lay$current_code)) {
    cli::cli_abort("This LAHS file has no current-boundary columns.")
  }
  dat <- raw$data
  yr <- year_start(dat[[lay$year_start]])
  key <- dat[[lay$la_code]]
  first <- !duplicated(key)
  out <- tibble::tibble(
    nation = "England",
    la_code = key[first],
    la_name = dat[[lay$la_name]][first],
    current_code = dat[[lay$current_code]][first],
    current_name = dat[[lay$current_name]][first],
    vintage = lay$vintage,
    first_year = as.integer(tapply(yr, key, min, na.rm = TRUE)[key[first]]),
    last_year = as.integer(tapply(yr, key, max, na.rm = TRUE)[key[first]])
  )
  out <- out[order(out$la_code), ]
  set_provenance(out, "Local Authority Housing Statistics open data (MHCLG)",
                 raw$url, raw$retrieved)
}

# Internals ----------------------------------------------------------------

lahs_memo <- new.env(parent = emptyenv())

lahs_read <- function(file = NULL, refresh = FALSE) {
  if (is.null(file)) {
    got <- sh_fetch("lahs", refresh)
  } else {
    check_file(file)
    got <- list(path = file, url = normalizePath(file),
                retrieved = as.Date(file.info(file)$mtime))
  }
  key <- paste(normalizePath(got$path), file.info(got$path)$mtime, file.info(got$path)$size)
  if (is.null(lahs_memo[[key]])) {
    dat <- read_csv_chr(got$path)
    rm(list = ls(lahs_memo), envir = lahs_memo)
    lahs_memo[[key]] <- dat
  }
  list(data = lahs_memo[[key]], url = got$url, retrieved = got$retrieved)
}

# Work out which columns identify the row and which are variables. The
# current-boundary columns are named for their vintage (LAD24CD, LAD24NM)
# and will change when the publisher updates them.
lahs_layout <- function(dat) {
  nm <- names(dat)
  low <- tolower(nm)
  pick <- function(x) if (x %in% low) nm[match(x, low)] else NA_character_

  la_code <- pick("local_authority_code")
  la_name <- pick("local_authority")
  year <- pick("year")
  if (anyNA(c(la_code, la_name, year))) {
    cli::cli_abort(c(
      "The LAHS file does not have the expected columns.",
      "i" = "Expected {.val local_authority}, {.val local_authority_code} and {.val Year}.",
      layout_hint()
    ), class = "socialhousingR_layout_error")
  }
  cur_code <- nm[grepl("^lad[0-9]{2}cd$", low)][1]
  cur_name <- nm[grepl("^lad[0-9]{2}nm$", low)][1]
  id_like <- low %in% c("local_authority", "local_authority_code", "region_name",
                        "region_code", "metropolitan_county_name",
                        "metropolitan_county_code", "county_name", "county_code",
                        "year", "status") | grepl("^lad[0-9]{2}", low)
  list(
    la_code = la_code, la_name = la_name, year_start = year,
    status = pick("status"),
    current_code = cur_code, current_name = cur_name,
    vintage = if (is.na(cur_code)) NA_character_ else toupper(sub("cd$", "", tolower(cur_code))),
    variables = nm[!id_like]
  )
}

lahs_select <- function(available, variables = NULL, section = NULL) {
  low <- tolower(available)
  if (!is.null(variables)) {
    want <- tolower(variables)
    bad <- variables[!want %in% low]
    if (length(bad)) {
      abort_unknown_measure(bad, "the Local Authority Housing Statistics", "lahs")
    }
    return(available[match(want, low)])
  }
  if (!is.null(section)) {
    prefix <- sub("[0-9].*$", "", low)
    keep <- prefix %in% tolower(section) | substr(low, 1, 1) %in% tolower(section)
    if (!any(keep)) cli::cli_abort("No LAHS variables in section{?s} {.val {section}}.")
    return(available[keep])
  }
  available
}

# Turn published cell text into numbers, keeping markers such as "[x]"
# (not available) and "[z]" (not applicable) as flags.
parse_values <- function(x) {
  x <- trimws(x)
  flag <- ifelse(grepl("^\\[.*\\]$", x), x, NA_character_)
  blank <- is.na(x) | x == ""
  body <- !blank & is.na(flag)
  num <- rep(NA_real_, length(x))
  num[body] <- suppressWarnings(as.numeric(gsub(",", "", x[body], fixed = TRUE)))
  # A column is numbers when nearly all of its cells are. One stray cell
  # of text in a column of counts is flagged and left empty, so that it
  # does not turn the whole column into text.
  stray <- body & is.na(num)
  is_numeric <- !any(stray) || (sum(body) >= 20L && mean(stray[body]) <= 0.02)
  if (is_numeric) flag[stray] <- "[text]"
  list(value = if (is_numeric) num else rep(NA_real_, length(x)),
       raw = x, flag = flag, numeric = is_numeric)
}

lahs_aggregate <- function(ids, parsed, cur_code, cur_name) {
  g <- paste(cur_code, ids$year_start, sep = "\r")
  ug <- unique(g)
  first <- match(ug, g)
  n <- as.integer(table(factor(g, levels = ug)))
  status <- vapply(split(ids$status, factor(g, levels = ug)),
                   function(s) paste(sort(unique(s)), collapse = "; "), character(1))
  new_ids <- data.frame(la_code = cur_code[first], la_name = cur_name[first],
                        year_start = ids$year_start[first], status = unname(status),
                        stringsAsFactors = FALSE)
  # Counts and money are added. An average or a rate cannot be, so where
  # two or more authorities were merged it is left empty and flagged.
  addable <- is_additive(names(parsed))
  single <- n == 1L
  new_parsed <- Map(function(p, add) {
    if (p$numeric && add) {
      value <- as.numeric(rowsum(p$value, factor(g, levels = ug), reorder = TRUE))
    } else if (p$numeric) {
      value <- ifelse(single, p$value[first], NA_real_)
    } else {
      value <- rep(NA_real_, length(ug))
    }
    raw <- ifelse(single, p$raw[first], NA_character_)
    flag <- ifelse(single, p$flag[first],
                   if (p$numeric && !add) "[not additive]" else
                     ifelse(is.na(value), "[incomplete]", "[aggregated]"))
    list(value = value, raw = raw, flag = flag, numeric = p$numeric)
  }, parsed, addable)
  list(ids = new_ids, parsed = new_parsed, not_added = names(parsed)[!addable & vapply(parsed, function(p) p$numeric, logical(1)) & any(!single)])
}

lahs_long <- function(frame, parsed, drop = "not_applicable", landlord = NULL,
                      measure_names = names(parsed)) {
  if (is.null(landlord)) {
    meta <- sh_extdata("lahs_variables.csv")
    codes <- tolower(names(parsed))
    landlord <- meta$landlord[match(codes, tolower(meta$code))]
    landlord[is.na(landlord)] <- "unclassified"
  }

  # Decide which rows of each variable to keep before stacking, so that a
  # request for every variable does not build millions of empty rows.
  keep <- lapply(parsed, function(p) {
    switch(drop,
      none = rep(TRUE, length(p$raw)),
      not_applicable = is.na(p$flag) | p$flag != "[z]",
      missing = if (p$numeric) !is.na(p$value) else is.na(p$flag) & !is.na(p$raw)
    )
  })
  counts <- vapply(keep, sum, integer(1))
  rows <- unlist(lapply(keep, which), use.names = FALSE)
  pick <- function(field) {
    unlist(Map(function(p, k) p[[field]][k], parsed, keep), use.names = FALSE)
  }
  tibble::as_tibble(c(
    as.list(frame[rows, , drop = FALSE]),
    list(
      measure = rep(measure_names, times = counts),
      code = rep(names(parsed), times = counts),
      landlord = rep(landlord, times = counts),
      value = as.numeric(pick("value")),
      raw = as.character(pick("raw")),
      flag = as.character(pick("flag"))
    )
  ))
}

# What sh_lahs("") returns: every LAHS measure with its plain name, the
# publisher's code and wording, and the first year it was collected.
lahs_measures_list <- function() {
  cat <- sh_extdata("measures.csv")
  cat <- cat[cat$source == "lahs", , drop = FALSE]
  cli::cli_inform(c(
    "i" = "{nrow(cat)} measures in LAHS. Ask for one by name, for example {.code sh_lahs(\"council_stock\")}, or search with {.code sh_find(\"waiting list\")}."
  ))
  tibble::as_tibble(cat[, c("name", "code", "label", "landlord", "start_year", "end_year")])
}
