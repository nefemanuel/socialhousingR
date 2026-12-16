# Internal helpers ---------------------------------------------------------

sh_extdata <- function(name) {
  path <- system.file("extdata", name, package = "socialhousingR")
  utils::read.csv(path, colClasses = "character", na.strings = "",
                  encoding = "UTF-8", check.names = FALSE)
}

# "1999-00" -> 1999L
year_start <- function(label) {
  out <- suppressWarnings(as.integer(substr(trimws(label), 1, 4)))
  out
}

# 1999L -> "1999-00"
fy_label <- function(year) {
  ifelse(is.na(year), NA_character_,
         sprintf("%d-%02d", as.integer(year), (as.integer(year) + 1L) %% 100L))
}

# Financial year start and end dates (1 April to 31 March)
fy_start <- function(year) as.Date(ifelse(is.na(year), NA, sprintf("%d-04-01", year)))
fy_end <- function(year) as.Date(ifelse(is.na(year), NA, sprintf("%d-03-31", year + 1L)))

# Suggest close matches for a mistyped name
near_matches <- function(x, choices, n = 3) {
  hits <- unique(unlist(lapply(x, function(v) {
    got <- agrep(v, choices, max.distance = 0.25, value = TRUE, ignore.case = TRUE)
    # Closest spelling first.
    got[order(as.vector(utils::adist(tolower(v), tolower(got))))]
  })))
  utils::head(hits, n)
}

# The three year columns, in order: year ("1982-83"), year_start (1982)
# and year_end (1983). year_end is added here when a reader has not set it.
order_years <- function(x) {
  if (!is.data.frame(x) || !all(c("year", "year_start") %in% names(x))) return(x)
  if (!"year_end" %in% names(x)) x$year_end <- as.integer(x$year_start) + 1L
  at <- min(match(c("year", "year_start", "year_end"), names(x)))
  rest <- setdiff(names(x), c("year", "year_start", "year_end"))
  before <- rest[seq_len(at - 1L)]
  x[c(before, "year", "year_start", "year_end", setdiff(rest, before))]
}

set_provenance <- function(x, source, url, retrieved) {
  x <- order_years(x)
  attr(x, "sh_source") <- list(
    source = source,
    url = url,
    retrieved = retrieved,
    package_version = as.character(utils::packageVersion("socialhousingR"))
  )
  # The class adds one line to how the table prints: where it came from.
  if (inherits(x, "tbl_df") && !inherits(x, "sh_tbl")) class(x) <- c("sh_tbl", class(x))
  x
}

# A short name for where a table came from, with the publisher's codes of
# the measures in it: "LAHS (a1a, cc1a)", "Live Table 115".
source_line <- function(data, measures = NULL) {
  from <- attr(data, "sh_source")
  # A table joined from several files carries a source for each.
  src <- if (!is.null(from$source)) from$source else
    unlist(lapply(from, function(s) if (is.list(s)) s$source), use.names = FALSE)
  # 'dplyr' drops what a table carries when it is grouped and changed, so
  # the source is then worked out from what the table holds.
  if (is.null(src) || !length(src)) return(guess_source(data))
  if (length(src) > 1L) {
    return(paste(sub(" open data$", "", sub(" \\(MHCLG\\)$", "",
      sub("^Local Authority Housing Statistics.*$", "LAHS", unique(src)))), collapse = ", "))
  }
  short <- src
  if (grepl("Local Authority Housing Statistics", src)) short <- "LAHS"
  if (grepl("^Revenue outturn multi-year", src, ignore.case = TRUE)) short <- "Revenue outturn"
  if (grepl("^Capital outturn time series", src, ignore.case = TRUE)) short <- "Capital outturn"
  if (grepl("^Revenue outturn \\(RO4, RS\\) and capital", src)) short <- "Revenue outturn (RO4, RS) and capital outturn (COR)"
  if (grepl("^Regulator of Social Housing", src)) short <- "Regulator of Social Housing SDR"
  if (grepl("^Social housing lettings", src)) short <- "CORE lettings"
  short <- sub(" \\(MHCLG\\)$", "", short)
  notes <- attr(data, "sh_notes")
  if (is.null(notes)) return(short)
  shown <- if (!is.null(measures)) measures else if ("measure" %in% names(data)) {
    unique(data$measure)
  } else {
    names(data)
  }
  codes <- notes$code[notes$name %in% shown]
  codes <- unique(codes[!is.na(codes) & nzchar(codes)])
  # Figures this package worked out are traced to the codes they use.
  parts <- if (is.null(notes$parts)) character() else notes$parts[notes$name %in% shown]
  parts <- unique(unlist(strsplit(parts[!is.na(parts)], ", ", fixed = TRUE)))
  brief <- function(x) {
    listed <- utils::head(x, 6L)
    more <- length(x) - length(listed)
    paste0(paste(listed, collapse = ", "), if (more > 0L) paste0(" and ", more, " more"))
  }
  inside <- c(if (length(codes)) brief(codes),
              if (length(parts)) paste("calculated from", brief(parts)))
  if (!length(inside)) return(short)
  paste0(short, " (", paste(inside, collapse = "; "), ")")
}

# Say in the console where a result came from.
tell_source <- function(data, measures = NULL) {
  line <- source_line(data, measures)
  if (!is.null(line)) cli::cli_inform(c("i" = "Source: {line}"))
  invisible(line)
}

#' @importFrom pillar tbl_sum
#' @export
tbl_sum.sh_tbl <- function(x, ...) {
  out <- NextMethod()
  line <- source_line(x)
  if (!is.null(line)) out <- c(out, "Source" = line)
  out
}

# Read a CSV as text columns. data.table's reader is several times faster
# on the large open data files and is used when it is installed.
read_csv_chr <- function(path) {
  if (requireNamespace("data.table", quietly = TRUE)) {
    out <- tryCatch(
      data.table::fread(path, colClasses = "character", na.strings = NULL,
                        header = TRUE, data.table = FALSE, encoding = "UTF-8",
                        strip.white = TRUE, check.names = FALSE,
                        showProgress = FALSE, keepLeadingZeros = TRUE),
      error = function(e) NULL
    )
    if (!is.null(out)) return(out)
  }
  tryCatch(
    utils::read.csv(path, colClasses = "character", check.names = FALSE,
                    na.strings = character(), fileEncoding = "UTF-8-BOM",
                    strip.white = TRUE),
    error = function(e) unreadable(path, "a CSV file", e)
  )
}

# Argument checks ----------------------------------------------------------

unreadable <- function(file, what, e, call = rlang::caller_env()) {
  cli::cli_abort(c(
    "Could not read {.file {basename(file)}} as {what}.",
    "x" = conditionMessage(e),
    layout_hint()[1]
  ), class = "socialhousingR_unreadable_file", call = call)
}

# What to try when a file is not laid out as expected. A wrong or damaged
# file is far more common than a change by the publisher, so it comes
# first.
layout_hint <- function() {
  c("i" = "If you gave the file with {.arg file}, check it is the right one. If the package downloaded it, the copy may be damaged: run again with {.code refresh = TRUE}.",
    "i" = "If it still fails, the publisher may have changed the layout. Please report it.")
}

# Run a reader; turn a low-level failure into a clear message.
read_guard <- function(expr, file, what, call = rlang::caller_env()) {
  tryCatch(expr, error = function(e) {
    if (inherits(e, "rlang_error")) rlang::cnd_signal(e)
    unreadable(file, what, e, call)
  })
}

check_file <- function(file, arg = "file", call = rlang::caller_env()) {
  if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file)) {
    cli::cli_abort("{.arg {arg}} must be the path to one file.", call = call,
                   class = "socialhousingR_bad_argument")
  }
  if (dir.exists(file)) {
    cli::cli_abort("{.file {file}} is a folder, not a file.", call = call,
                   class = "socialhousingR_bad_argument")
  }
  if (!file.exists(file)) cli::cli_abort("File not found: {.file {file}}", call = call)
  if (isTRUE(file.size(file) == 0)) {
    cli::cli_abort("{.file {basename(file)}} is empty.", call = call,
                   class = "socialhousingR_unreadable_file")
  }
  invisible(file)
}

check_flag <- function(x, arg, call = rlang::caller_env()) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort("{.arg {arg}} must be {.code TRUE} or {.code FALSE}.", call = call,
                   class = "socialhousingR_bad_argument")
  }
  invisible(x)
}

# Names of measures: a character vector with no missing values, or NULL.
check_names <- function(x, arg, call = rlang::caller_env()) {
  if (is.null(x)) return(NULL)
  if (is.factor(x)) x <- as.character(x)
  if (!is.character(x) || anyNA(x)) {
    cli::cli_abort("{.arg {arg}} must be a character vector of names, with no missing values.",
                   call = call, class = "socialhousingR_bad_argument")
  }
  x
}

# Financial years by starting year. Accepts 2015, "2015" or "2015-16".
check_years <- function(years, arg = "years", call = rlang::caller_env()) {
  if (is.null(years)) return(NULL)
  bad <- function() {
    cli::cli_abort(c(
      "{.arg {arg}} must give financial years by their starting year.",
      "i" = "For example {.code 2015:2020}, or {.val 2015-16}."
    ), call = call, class = "socialhousingR_bad_argument")
  }
  if (is.factor(years)) years <- as.character(years)
  if (!length(years) || anyNA(years)) bad()
  if (is.character(years)) {
    if (!all(grepl("^\\s*\\d{4}(\\s*[-/]\\s*\\d{2,4})?\\s*$", years))) bad()
    out <- as.integer(substr(trimws(years), 1, 4))
    # "2015-16" is one financial year. "2015-17" is not: say so, do not
    # read it as 2015-16.
    end <- sub("^\\s*\\d{4}\\s*[-/]?\\s*", "", trimws(years))
    has_end <- nzchar(end)
    want <- ifelse(nchar(end) == 2L, sprintf("%02d", (out + 1L) %% 100L), as.character(out + 1L))
    if (any(has_end & end != want)) {
      cli::cli_abort(c(
        "{.val {years[has_end & end != want]}} is not one financial year.",
        "i" = "A financial year runs to the next year, such as {.val 2015-16}. For several years use {.code 2015:2017}."
      ), call = call, class = "socialhousingR_bad_argument")
    }
  } else if (is.numeric(years)) {
    if (any(years != floor(years)) || any(years < 1000 | years > 9999)) bad()
    out <- as.integer(years)
  } else {
    bad()
  }
  unique(out)
}

# Stop when a years filter leaves nothing.
check_years_found <- function(years, available, label, call = rlang::caller_env()) {
  if (is.null(years)) return(invisible())
  rng <- range(available, na.rm = TRUE)
  if (any(available %in% years)) {
    # Some of the years asked for are there and some are not: say which.
    absent <- sort(setdiff(years, available))
    if (length(absent)) {
      cli::cli_inform(c(
        "!" = "No {label} data for {.val {fy_label(absent)}}, so {?that year is/those years are} left out.",
        "i" = "The file covers {fy_label(rng[1])} to {fy_label(rng[2])}."
      ))
    }
    return(invisible())
  }
  cli::cli_abort(c(
    "No {label} data for the requested {.arg years}.",
    "i" = "The file covers {fy_label(rng[1])} to {fy_label(rng[2])}."
  ), call = call, class = "socialhousingR_no_data")
}

# Swap plain-English names for the publisher's codes. Names that are not
# aliases are passed through unchanged.
resolve_names <- function(x, source) {
  if (is.null(x)) return(NULL)
  al <- sh_extdata("aliases.csv")
  al <- al[al$source == source, , drop = FALSE]
  m <- match(tolower(x), tolower(al$name))
  ifelse(is.na(m), x, al$code[m])
}

# Plain names and notes ------------------------------------------------------

# The plain name of each code. Codes with no plain name are returned as
# they are.
plain_names <- function(codes, source) {
  al <- sh_extdata("aliases.csv")
  al <- al[al$source == source, , drop = FALSE]
  m <- match(tolower(codes), tolower(al$code))
  ifelse(is.na(m), codes, al$name[m])
}

# How to name the measures in a result: as the user typed them, by plain
# name, or by the publisher's code.
measure_names <- function(mode, codes, asked, source) {
  switch(mode,
    code = codes,
    plain = plain_names(codes, source),
    auto = if (is.null(asked)) plain_names(codes, source) else
      ifelse(tolower(asked) == tolower(codes), codes, asked)
  )
}

# What each measure in a result means: its name in the result, the
# publisher's code and the publisher's description.
measure_notes <- function(names, codes, source) {
  cat <- sh_extdata("measures.csv")
  cat <- cat[cat$source == source & !is.na(cat$code) & nzchar(cat$code), , drop = FALSE]
  m <- match(tolower(codes), tolower(cat$code))
  data.frame(name = names, code = codes, meaning = cat$label[m], stringsAsFactors = FALSE)
}

set_notes <- function(x, notes) {
  attr(x, "sh_notes") <- notes
  x
}

#' What the measures in a table mean
#'
#' Every measure this package returns has a plain name. `sh_notes()` gives
#' the publisher's own description of each one, with the publisher's code
#' in brackets, so that a figure can be traced back to its source.
#'
#' @param data A table returned by [sh_lahs()], [sh_revenue()],
#'   [sh_capital()] or [sh_housing_finance()].
#'
#' @return A tibble with one row per measure in `data`: `name` (what the
#'   measure is called in the table), `code` (the publisher's code),
#'   `meaning` (the publisher's description) and `note`, which joins the
#'   two as `"description (code)"`.
#' @section After a join:
#' The source line above a table and the notes travel with the table. A
#' join keeps what the left-hand table carried and drops the rest, so
#' after `dplyr::left_join(a, b)` the source line and `sh_notes()`
#' describe `a` only. Ask for the notes of `b` before joining.
#' @seealso [sh_find()] to look for a measure before asking for it.
#' @examplesIf interactive()
#' # What are these columns, and where do they come from?
#' stock <- sh_lahs(c("council stock", "waiting list", "vacancy rate"))
#' notes <- sh_notes(stock)
#' notes[, c("name", "code")]
#' notes$note
#' @export
sh_notes <- function(data) {
  notes <- attr(data, "sh_notes")
  if (is.null(notes)) {
    cli::cli_abort(c(
      "This table carries no notes on its measures.",
      "i" = "Use {.fn sh_find} to look a measure up by name or code."
    ), class = "socialhousingR_bad_argument")
  }
  # A wide table may have had columns dropped since it was made.
  if (!"measure" %in% names(data)) {
    notes <- notes[notes$name %in% names(data), , drop = FALSE]
  } else {
    notes <- notes[notes$name %in% unique(data$measure), , drop = FALSE]
  }
  meaning <- ifelse(is.na(notes$meaning) | !nzchar(notes$meaning), notes$name, notes$meaning)
  tibble::tibble(
    name = notes$name, code = notes$code, meaning = meaning,
    note = ifelse(is.na(notes$code) | !nzchar(notes$code),
                  meaning, paste0(meaning, " (", notes$code, ")"))
  )
}

# Let a measure be chosen by its code even when the table uses plain
# names (and the other way round), using the table's own notes.
measure_as_named <- function(measure, data) {
  notes <- attr(data, "sh_notes")
  if (is.null(measure) || is.null(notes)) return(measure)
  by_code <- match(tolower(measure), tolower(notes$code))
  by_name <- match(tolower(measure), tolower(notes$name))
  ifelse(is.na(by_name) & !is.na(by_code), notes$name[by_code], measure)
}

# Typed names ----------------------------------------------------------------

# People type "council stock" or "Council-Stock" for council_stock. Turn
# such a spelling into the name it plainly means; leave anything else
# (codes, unknown words) exactly as typed.
tidy_measures <- function(x, source) {
  if (is.null(x) || !is.character(x)) return(x)
  al <- sh_extdata("aliases.csv")
  known <- tolower(al$name[al$source == source])
  if (source == "lahs") known <- c(known, unique(aggregate_spec("lahs")$name))
  squashed <- gsub("[^a-z0-9]+", "_", tolower(trimws(x)))
  squashed <- gsub("^_|_$", "", squashed)
  ifelse(!is.na(x) & !tolower(x) %in% known & squashed %in% known, squashed, x)
}

# Up to `n` names the user may have meant: close spellings first, then
# whatever a search for the same words finds.
suggest_measures <- function(bad, source, n = 4) {
  al <- sh_extdata("aliases.csv")
  known <- al$name[al$source == source]
  if (source == "lahs") known <- c(known, unique(aggregate_spec("lahs")$name))
  squashed <- gsub("[^a-z0-9]+", "_", tolower(bad))
  near <- near_matches(squashed, known, n)
  found <- unlist(lapply(bad, function(b) {
    hit <- tryCatch(suppressMessages(sh_find(gsub("_", " ", b), source = source)),
                    error = function(e) NULL)
    utils::head(hit$name[!is.na(hit$name)], n)
  }))
  # Words typed as a phrase are a search, not a misspelling.
  phrase <- any(grepl("[^A-Za-z0-9_]", trimws(bad)))
  utils::head(unique(if (phrase) c(found, near) else c(near, found)), n)
}

# Stop because a measure name is not known, saying what it might have
# been and how to search.
abort_unknown_measure <- function(bad, where, source, call = rlang::caller_env()) {
  near <- suggest_measures(bad, source)
  words <- gsub("_", " ", bad[1])
  cli::cli_abort(c(
    "{.val {bad}} {?is/are} not in {where}.",
    "i" = if (length(near)) "Did you mean {.val {near}}?",
    "i" = "Search by words: {.code sh_find(\"{words}\")}."
  ), class = "socialhousingR_bad_argument", call = call)
}

# A table made outside the package may have only `year`, as a number
# (2009) or as a financial year ("2009-10"). Give it year_start.
with_year_start <- function(data) {
  if (!is.data.frame(data) || "year_start" %in% names(data) || !"year" %in% names(data)) return(data)
  y <- data$year
  data$year_start <- if (is.numeric(y)) as.integer(y) else suppressWarnings(as.integer(substr(as.character(y), 1, 4)))
  data
}

# An empty pair of quotes, sh_lahs(""), is read as "show me what there is".
is_blank <- function(x) {
  is.character(x) && length(x) >= 1L && all(!is.na(x)) && all(!nzchar(trimws(x)))
}

# Can figures for several authorities be added together? Counts and money
# can; averages, rates, percentages and answers in words cannot. `x` holds
# measure names or publisher codes, and `unit` their units where the table
# has them. The catalogue is looked up by name and by code, then the
# package's own calculated measures and the Regulator's, and only a
# measure found in none of them is judged by its wording.
is_additive <- function(x, unit = NULL) {
  x <- as.character(x)
  if (is.null(unit)) unit <- rep(NA_character_, length(x))
  key <- tolower(x)
  ux <- unique(key)
  cat <- sh_extdata("measures.csv")
  agg <- sh_extdata("aggregates.csv")
  rsh <- sh_extdata("rsh_measures.csv")
  known <- vapply(ux, function(k) {
    hit <- cat$additive[tolower(cat$name) == k | (!is.na(cat$code) & tolower(cat$code) == k)]
    if (length(hit)) return(all(hit == "TRUE"))
    u <- agg$unit[agg$name == k]
    if (length(u)) return(!any(u == "percent") && !grepl("average|_rate$|_share$", k))
    u <- rsh$unit[rsh$name == k]
    if (length(u)) return(!any(grepl("per week|percent", tolower(u))))
    NA
  }, logical(1))
  out <- unname(known[match(key, ux)])
  guess <- is.na(out)
  if (any(guess)) {
    label <- cat$label[match(key[guess], tolower(cat$name))]
    text <- tolower(paste(x[guess], ifelse(is.na(label), "", label)))
    out[guess] <- !grepl(paste0("(_rate|_share)( |$)|average|percentage|proportion|weekly_rent|weekly rent|",
                                "percent|per_person|_per_|_price( |$)|rent_(net|gross)( |$)|service_charge( |$)|",
                                "relet_days|epc_rating"), text)
  }
  u <- tolower(ifelse(is.na(unit), "", unit))
  out & !grepl("per_week|per week|percent|per_person", u)
}

# One code for one place ------------------------------------------------------

# The code and name each authority has on today's boundaries. Publishers
# do not all move to a new code in the same year (Barnsley is E08000016
# in some files and E08000038 in others), so every reader passes its
# codes through here when asked for the latest boundaries. Codes not in
# the lookup, and missing ones, are returned as they are.
current_codes <- function(code, name = NULL) {
  lk <- sh_extdata("la_lookup.csv")
  m <- match(code, lk$la_code)
  out <- ifelse(is.na(m), code, lk$current_code[m])
  if (is.null(name)) return(out)
  # A code that is already a current one keeps its place in the lookup too.
  m2 <- ifelse(is.na(m), match(code, lk$current_code), m)
  list(code = out, name = ifelse(is.na(m2), name, lk$current_name[m2]))
}

# Codes that were replaced without the area changing: the old code and the
# new one are the same place in every year, so tables on any boundaries
# can be matched on the new code.
recoded <- function(code) {
  lk <- sh_extdata("la_lookup.csv")
  latest <- max(as.integer(lk$last_year))
  n_parts <- table(lk$current_code)
  same <- lk$current_code != lk$la_code & as.integer(lk$last_year) == latest &
    as.integer(n_parts[lk$current_code]) == 1L
  m <- match(code, lk$la_code[same])
  ifelse(is.na(m), code, lk$current_code[same][m])
}

# The source of a table that no longer says where it came from, told from
# its contents: the code of a live table, the columns only one source has,
# or the names of its measures in the catalogue.
guess_source <- function(data) {
  if (!is.data.frame(data)) return(NULL)
  nm <- names(data)
  if ("code" %in% nm) {
    live <- unique(regmatches(as.character(data$code), regexpr("^live_table_[0-9]+", as.character(data$code))))
    if (length(live)) return(paste(sub("^live_table_", "Live Table ", sort(live)), collapse = ", "))
  }
  if (all(c("disposal_scheme", "disposal_type") %in% nm)) return("Social housing sales and demolitions")
  if (all(c("activity", "tenure") %in% nm)) return("Affordable housing supply open data")
  # The columns of the wide tables sh_load() makes.
  wide <- c(
    if ("ha_homes" %in% nm) "Live Table 115",
    if ("council_rent" %in% nm) "Live Table 702",
    if ("ha_rent" %in% nm) "Live Table 704",
    if (all(c("owner_occupied", "private_rented") %in% nm)) "Live Table 104",
    if (any(grepl("^(completions|starts)_(la|ha|non_registered|unknown)_", nm))) "Affordable housing supply open data",
    if (any(grepl("^(la|ha)_(rtb_sales|lcho_sales|other_sales|sitting_tenant_sales|demolitions)$", nm))) "Social housing sales and demolitions"
  )
  cat <- sh_extdata("measures.csv")
  held <- c(nm, if ("measure" %in% nm) unique(as.character(data$measure)))
  hit <- unique(cat$source[cat$name %in% held])
  hit <- hit[!is.na(hit)]
  if (!length(hit)) return(if (length(wide)) paste(wide, collapse = ", "))
  label <- c(lahs = "LAHS", rsh = "Regulator of Social Housing SDR",
             finance = "Revenue outturn (RO4, RS) and capital outturn (COR)",
             supply = "Affordable housing supply open data",
             sales = "Social housing sales and demolitions", core = "CORE lettings")
  out <- unname(label[intersect(names(label), hit)])
  if ("live_table" %in% hit) {
    codes <- unique(cat$code[cat$source == "live_table" & cat$name %in% held])
    out <- c(out, sub("^live_table_", "Live Table ", codes))
  }
  out <- unique(c(out, wide))
  if (length(out)) paste(out, collapse = ", ") else NULL
}

# `measure` was the name of the `variable` argument of sh_plot(), sh_map(),
# sh_totals() and sh_compare(). It still works, with a note.
use_variable <- function(variable, measure) {
  if (is.null(measure)) return(variable)
  cli::cli_inform(c("i" = "{.arg measure} is now {.arg variable}."),
                  .frequency = "once", .frequency_id = "socialhousingR_measure_variable")
  if (is.null(variable)) measure else variable
}
