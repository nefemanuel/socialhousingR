#' Housing finance series that join old workbooks to the modern data
#'
#' Returns a small set of headline housing finance measures under stable
#' names, taking recent years from the multi-year revenue and capital
#' data sets and earlier years (back to 2000-01 for capital, 2007-08 for
#' revenue) from
#' the series shipped with the package. Call `sh_housing_finance()` with
#' nothing in the brackets to see
#' the measures and how each is matched in old and new sources.
#'
#' Only years before the modern data sets begin are taken from annual
#' workbooks (before 2017-18 for revenue, before 2018-19 for capital), so
#' no year is counted twice. A measure that an old workbook does not
#' report is simply absent for that year: the Housing Revenue Account is
#' not in RO4 workbooks for 2008-09, and capital spending is not split
#' between the Housing Revenue Account and the General Fund before
#' 2017-18.
#'
#' @section Not everything here is social housing:
#' The `scope` column says what each measure covers. Housing Revenue
#' Account measures are `"social housing"`: they describe council-owned
#' homes. Homelessness, temporary accommodation, bed and breakfast and
#' the General Fund housing totals are `"not social housing"`: they are
#' services councils provide to the wider area, paid for from the General
#' Fund, and are included because they sit on the same returns and are
#' often analysed alongside social housing. Housing capital totals are
#' `"mixed"`.
#'
#' @details
#' Homelessness, temporary accommodation and bed and breakfast measures
#' are built by adding lines together, because the lines were split and
#' renamed in 2009-10 and again in 2020-21. Temporary accommodation covers
#' the accommodation lines only. From 2020-21 its administration is a
#' separate line, counted in the homelessness total but not in temporary
#' accommodation; before then it was part of homelessness administration.
#'
#' Figures are in thousands of pounds, in cash terms.
#'
#' @param measures Names of the measures wanted, such as `"ta_gross"` or
#'   `"hra_repairs"`. Leave it out to list the measures there are.
#'   `"all"` returns every one.
#' @param annual_files Not normally needed: with `NULL` the earlier years
#'   come from a series that was read from the annual workbooks and is
#'   shipped with the package. Use `"download"` to fetch every workbook
#'   listed by [sh_finance_workbooks()] and rebuild the earlier years from
#'   them. Or give paths to your own copies of the annual RO4, COR, RS and
#'   RSX workbooks, or a folder that contains them; the form is taken
#'   from the file name, so keep `RO4`, `COR`, `RS` or `RSX` in it.
#' @param authorities `"housing"` (default) keeps unitary authorities,
#'   districts, metropolitan districts and London boroughs. `"all"` adds
#'   county councils and other bodies, which also spend on housing
#'   services; studies of all councils use this wider total.
#' @param years Financial years by starting year. `NULL` returns all.
#' @param geography Which local authority boundaries to use.
#'   `"as_published"` (the default) leaves each figure with the authority
#'   that reported it. A year, such as `2015` or `"2015-16"`, puts every
#'   figure on the boundaries in place that year, adding merged
#'   authorities together. `"latest"` uses the newest boundaries the
#'   package holds. If the year asked for is newer than those, the latest
#'   are used and the console says which. See the section on boundaries
#'   in [sh_lahs()].
#' @param revenue_file,capital_file Optional paths to local copies of the
#'   multi-year revenue CSV and the capital time series CSV.
#' @param refresh Download fresh copies of the modern data sets.
#' @param history Use the earlier years shipped with the package when no
#'   `annual_files` are given. Set to `FALSE` to return only what is in
#'   the files you pass.
#' @return A tibble with one row per authority, year and measure:
#'   the standard identifying columns, then `measure`, `label`,
#'   `landlord`, `scope`, `value`, `flag`, and three columns saying where
#'   the figure came from: `source` (`"multi-year"` or `"annual workbook"`),
#'   `source_item` (the line or column it was read from) and `source_file`
#'   (the published file). For annual workbooks, [sh_finance_workbooks()]
#'   gives the link and GOV.UK page of each `source_file`. `flag` is
#'   empty for figures as published. On merged boundaries it is
#'   `"[aggregated]"` for a total of several former authorities and
#'   `"[incomplete]"`, with `value` `NA`, when one of them has no figure
#'   that year.
#' @examples
#' # What money measures are there?
#' sh_housing_finance()[, c("measure", "label")]
#' @examplesIf interactive()
#' # 1. The National Audit Office (2025, Local government financial
#' # sustainability) reports 2.13 billion pounds spent on temporary
#' # accommodation by local authorities in 2023-24. Figures here are in
#' # thousands of pounds.
#' ta <- sh_housing_finance("ta_gross", authorities = "all")
#' by_year <- aggregate(value ~ year, ta, sum)
#' by_year[by_year$year %in% c("2015-16", "2023-24"), ]   # 850,150 and 2,127,183
#'
#' # 2. The same in today's prices, for two boroughs
#' real <- sh_deflate(sh_housing_finance(c("hra_repairs", "ta_net")))
#' sh_plot(real, la = c("Hackney", "Islington"), variable = "ta_net")
#'
#' # 3. On today's boundaries, for every authority (not only those with housing)
#' sh_housing_finance("gf_housing_net", authorities = "all", geography = "latest")
#' @export
sh_housing_finance <- function(measures = NULL, annual_files = NULL, years = NULL,
                               authorities = c("housing", "all"),
                               geography = "as_published",
                               revenue_file = NULL, capital_file = NULL,
                               refresh = FALSE, history = TRUE) {
  if (is.null(measures) || is_blank(measures)) return(finance_measures_list())
  if (identical(tolower(measures), "all")) measures <- NULL
  authorities <- arg_match(authorities)
  geo <- check_geography(geography)
  geography <- if (geo$regroup) "year" else geo$mode
  measures <- check_names(measures, "measures")
  years <- check_years(years)
  check_flag(refresh, "refresh")
  check_flag(history, "history")
  cw <- sh_extdata("finance_concepts.csv")
  if (!is.null(measures)) {
    squashed <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(measures))))
    measures <- ifelse(!measures %in% c(cw$concept, cw$old_name) & squashed %in% cw$concept,
                       squashed, measures)
    old <- match(measures, cw$old_name)
    renamed <- !is.na(old) & !measures %in% cw$concept
    if (any(renamed)) {
      cli::cli_inform(c("i" = "Measure names are now shorter: {.val {measures[renamed]}} is {.val {cw$concept[old[renamed]]}}."),
                      .frequency = "once", .frequency_id = "socialhousingR_finance_names")
      measures[renamed] <- cw$concept[old[renamed]]
    }
    bad <- setdiff(measures, cw$concept)
    if (length(bad)) {
      near <- near_matches(gsub("[^a-z0-9]+", "_", tolower(bad)), cw$concept, 4)
      cli::cli_abort(c(
        "{.val {bad}} {?is/are} not {?a measure/measures} in the finance series.",
        "i" = if (length(near)) "Did you mean {.val {near}}?",
        "i" = "{.code sh_housing_finance()} lists all {length(unique(cw$concept))} of them."
      ), class = "socialhousingR_bad_argument")
    }
    cw <- cw[cw$concept %in% measures, , drop = FALSE]
  }
  withr_quiet <- function(expr) suppressMessages(expr)
  parts <- list()
  # Measures built by adding several lines together are handled apart
  # from those that map to a single line.
  composite <- cw[!is.na(cw$components) & nzchar(cw$components), , drop = FALSE]
  cw_all <- cw
  cw <- cw[is.na(cw$components) | !nzchar(cw$components), , drop = FALSE]
  comps <- sh_extdata("finance_components.csv")
  ro4_cache <- list()

  # Modern data sets -------------------------------------------------------
  modern_start <- c(revenue = NA_integer_, capital = NA_integer_)
  modern_file <- c(revenue = NA_character_, capital = NA_character_)
  for (src in c("revenue", "capital")) {
    rows <- cw[cw$modern_source == src, , drop = FALSE]
    if (nrow(rows) == 0L) next
    fn <- if (src == "revenue") sh_revenue else sh_capital
    file <- if (src == "revenue") revenue_file else capital_file
    spec <- if (src == "revenue") revenue_spec() else capital_spec()
    got <- outturn_read(spec$id, file, refresh)
    have <- names(got$data)
    modern_file[[src]] <- finance_file_name(got$url, file)
    rows <- rows[tolower(rows$modern_item) %in% tolower(have), , drop = FALSE]
    if (nrow(rows) == 0L) next
    x <- withr_quiet(fn(rows$modern_item, file = file, refresh = refresh,
                        authorities = authorities, format = "long", drop = "missing"))
    modern_start[[src]] <- min(x$year_start)
    m <- match(tolower(x$code), tolower(rows$modern_item))
    parts[[length(parts) + 1L]] <- data.frame(
      la_code = x$la_code, la_name = x$la_name, year_start = x$year_start,
      concept = rows$concept[m], value = x$value,
      source = "multi-year", source_item = x$code, source_file = modern_file[[src]],
      stringsAsFactors = FALSE
    )
  }

  if (nrow(composite)) {
    got <- outturn_read("revenue", revenue_file, refresh)
    have <- names(got$data)
    modern_file[["revenue"]] <- finance_file_name(got$url, revenue_file)
    for (i in seq_len(nrow(composite))) {
      r <- composite[i, ]
      stems <- finance_component_set(comps, r$components, "modern")
      # Before 2020-21 the homelessness total is the sum of its lines.
      until_2019 <- comps$pattern[comps$kind == "modern" & grepl("to 2019-20", comps$note)]
      if (r$components == "hml") stems <- c(intersect(finance_component_set(comps, "ta", "modern"), until_2019), stems)
      items <- paste0("RO4_housgfcfhml_", stems, "_", r$component_measure)
      items <- have[match(tolower(items), tolower(have))]
      items <- items[!is.na(items)]
      if (length(items) == 0L) next
      x <- withr_quiet(sh_revenue(items, file = revenue_file, refresh = refresh,
                                  authorities = authorities))
      vals <- as.matrix(as.data.frame(x[items]))
      total <- rowSums(vals, na.rm = TRUE)
      total[rowSums(!is.na(vals)) == 0L] <- NA
      modern_start[["revenue"]] <- min(c(modern_start[["revenue"]], x$year_start), na.rm = TRUE)
      parts[[length(parts) + 1L]] <- data.frame(
        la_code = x$la_code, la_name = x$la_name, year_start = x$year_start,
        concept = r$concept, value = total, source = "multi-year",
        source_item = paste0("sum of ", r$components, " lines (", r$component_measure, ")"),
        source_file = modern_file[["revenue"]], stringsAsFactors = FALSE
      )
    }
  }

  # Earlier years -----------------------------------------------------------
  # Taken from the series shipped with the package, or rebuilt from annual
  # workbooks when the caller supplies them.
  if (identical(annual_files, "download")) {
    annual_files <- sh_finance_workbooks(download = TRUE, refresh = refresh)$path
    annual_files <- annual_files[!is.na(annual_files)]
  }
  files <- finance_files(annual_files)
  if (length(files)) {
    parts <- c(parts, finance_annual_parts(files, cw, composite, comps, modern_start, authorities))
  } else if (isTRUE(history)) {
    hist <- finance_history()
    hist <- hist[hist$concept %in% cw_all$concept, , drop = FALSE]
    src <- ifelse(cw_all$account[match(hist$concept, cw_all$concept)] == "capital", "capital", "revenue")
    cut <- unname(modern_start[src])
    hist <- hist[is.na(cut) | hist$year_start < cut, , drop = FALSE]
    if (authorities == "housing") hist <- hist[finance_is_housing(hist$la_class), , drop = FALSE]
    if (nrow(hist)) {
      parts[[length(parts) + 1L]] <- data.frame(
        la_code = hist$la_code, la_name = hist$la_name, year_start = hist$year_start,
        concept = hist$concept, value = hist$value,
        source = "annual workbook", source_item = hist$source_item,
        source_file = hist$source_file, stringsAsFactors = FALSE
      )
    }
  }
  if (length(parts) == 0L) cli::cli_abort("No data found for the requested measures.")
  parts <- lapply(parts, function(p) {
    p[c("la_code", "la_name", "year_start", "concept", "value", "source", "source_item", "source_file")]
  })
  out <- do.call(rbind, parts)
  out <- out[!is.na(out$value), , drop = FALSE]
  out$la_name <- finance_names(out$la_code, out$la_name)
  if (!is.null(years)) {
    check_years_found(years, out$year_start, "housing finance")
    out <- out[out$year_start %in% years, , drop = FALSE]
  }

  # A year can have the same measure from two summary forms; keep one.
  summary_src <- grepl("^Housing services \\(GFRA only\\)|/ Housing services \\(GFRA only\\)", out$source_item)
  out <- out[!(summary_src & duplicated(out[, c("la_code", "year_start", "concept")])), , drop = FALSE]
  dup <- duplicated(out[, c("la_code", "year_start", "concept")])
  if (any(dup)) {
    which_dup <- unique(out[dup, c("year_start", "concept")])
    n <- nrow(which_dup)
    shown <- utils::head(paste0(which_dup$concept, " in ", fy_label(which_dup$year_start)), 5)
    cli::cli_warn(c(
      "{n} year and measure combination{?s} had more than one figure for the same authority; the first was kept.",
      "i" = "{.val {shown}}{if (n > 5) ' and others'}.",
      "i" = "This means two rows of a source file share one area code. Please report it."
    ), class = "socialhousingR_duplicate_rows")
    out <- out[!dup, , drop = FALSE]
  }

  out$flag <- NA_character_
  if (geography %in% c("current", "year")) {
    out <- finance_regroup(out, if (geography == "year") geo$year_start else NULL)
    n_inc <- sum(out$flag %in% "[incomplete]")
    if (n_inc) {
      cli::cli_warn(c(
        "{n_inc} total{?s} for merged authorities could not be completed and {?is/are} {.code NA}.",
        "i" = "At least one of the former authorities had no figure for that year. The {.field flag} column marks them {.val [incomplete]}.",
        "i" = "{.code geography = \"as_published\"} shows the figures each authority reported."
      ), class = "socialhousingR_incomplete")
    }
  }

  cw <- cw_all
  out <- out[order(out$concept, out$la_code, out$year_start), ]
  k <- match(out$concept, cw$concept)
  res <- tibble::tibble(
    nation = "England",
    la_code = out$la_code,
    la_name = out$la_name,
    year_start = out$year_start,
    year = fy_label(out$year_start),
    period_start = fy_start(out$year_start),
    period_end = fy_end(out$year_start),
    frequency = "annual",
    measure = out$concept,
    label = cw$label[k],
    landlord = cw$landlord[k],
    scope = cw$scope[k],
    value = out$value,
    flag = out$flag,
    source = out$source,
    source_item = out$source_item,
    source_file = out$source_file
  )
  attr(res, "sh_unit") <- "GBP thousands, cash terms"
  used <- cw[cw$concept %in% unique(res$measure), , drop = FALSE]
  res <- set_notes(res, data.frame(name = used$concept, code = NA_character_,
                                   meaning = used$label, stringsAsFactors = FALSE))
  set_provenance(
    res,
    "Revenue outturn (RO4, RS) and capital outturn (COR) returns (MHCLG)",
    "https://www.gov.uk/government/collections/local-authority-revenue-expenditure-and-financing",
    Sys.Date()
  )
}

# Read annual workbooks and pull out the requested measures. Returns a
# list of data frames, one per workbook and measure, each with la_class
# so the caller can choose which kinds of authority to keep.
finance_annual_parts <- function(files, cw, composite, comps, modern_start, authorities) {
  withr_quiet <- function(expr) suppressMessages(expr)
  parts <- list()
  unmatched <- character()
  for (f in files) {
    kind <- finance_kind(f)
    if (is.na(kind)) next
    rows <- if (kind %in% c("RS", "RSX")) finance_summary_rules(kind, cw) else
      cw[cw$annual_form == kind, , drop = FALSE]
    comp_rows <- if (kind == "RO4") composite else composite[0, ]
    if (nrow(rows) == 0L && nrow(comp_rows) == 0L) next
    src <- if (kind == "COR") "capital" else "revenue"
    x <- withr_quiet(if (kind == "RO4") sh_ro4_annual(f) else cor_annual_read(f, "all", check_kind = FALSE))
    yr <- unique(x$year_start)
    if (is.na(yr) || (!is.na(modern_start[[src]]) && yr >= modern_start[[src]])) next
    x <- x[!is.na(x$la_code), ]
    if (authorities == "housing") x <- x[finance_is_housing(x$la_class), ]
    found <- FALSE
    for (i in seq_len(nrow(rows))) {
      r <- rows[i, ]
      hit <- finance_match(x, r, kind)
      if (!any(hit)) next
      found <- TRUE
      h <- x[hit, ]
      desc <- if (kind == "RO4") paste(h$line, h$measure, sep = " / ") else
        ifelse(!is.na(h$item) & nzchar(h$item), h$item, paste(h$group, h$measure, sep = " / "))
      parts[[length(parts) + 1L]] <- data.frame(
        la_code = h$la_code, la_name = h$la_name, la_class = h$la_class, year_start = h$year_start,
        concept = r$concept, value = h$value,
        source = "annual workbook", source_item = desc, source_file = basename(f),
        stringsAsFactors = FALSE
      )
    }
    for (i in seq_len(nrow(comp_rows))) {
      r <- comp_rows[i, ]
      pats <- finance_component_set(comps, r$components, "annual")
      if (r$components == "hml") pats <- c(finance_component_set(comps, "ta", "annual"), pats)
      hit <- x$measure == r$component_measure &
        Reduce(`|`, lapply(pats, function(p) grepl(p, x$line, ignore.case = TRUE)))
      if (!any(hit)) next
      found <- TRUE
      h <- x[hit, ]
      total <- rowsum(h$value, h$la_code)
      n_lines <- length(unique(h$line))
      parts[[length(parts) + 1L]] <- data.frame(
        la_code = rownames(total), la_name = h$la_name[match(rownames(total), h$la_code)],
        la_class = h$la_class[match(rownames(total), h$la_code)],
        year_start = yr, concept = r$concept, value = as.numeric(total),
        source = "annual workbook",
        source_item = paste0("sum of ", n_lines, " ", r$components, " lines (", r$component_measure, ")"),
        source_file = basename(f), stringsAsFactors = FALSE
      )
    }
    if (!found) unmatched <- c(unmatched, basename(f))
  }
  if (length(unmatched)) {
    cli::cli_inform(c("i" = "No requested measure was found in {length(unmatched)} workbook{?s}:",
                      rlang::set_names(unmatched, rep("*", length(unmatched)))))
  }
  parts
}

finance_is_housing <- function(la_class) {
  toupper(la_class) %in% c("SD", "UA", "MD", "L", "LB")
}

finance_memo <- new.env(parent = emptyenv())

# The pre-2017 series built from the annual workbooks and shipped with
# the package (see data-raw/build_finance_history.R).
finance_history <- function() {
  if (is.null(finance_memo$history)) {
    path <- system.file("extdata", "finance_history.csv.gz", package = "socialhousingR")
    if (!nzchar(path)) {
      finance_memo$history <- data.frame(la_code = character(), la_name = character(),
                                         la_class = character(), year_start = integer(),
                                         concept = character(), value = numeric(),
                                         source_item = character(),
                                         source_file = character(), stringsAsFactors = FALSE)
    } else {
      con <- gzfile(path, encoding = "UTF-8")
      h <- utils::read.csv(con, stringsAsFactors = FALSE, check.names = FALSE)
      names(h)[names(h) == "year"] <- "year_start"
      h$year_start <- as.integer(h$year_start)
      if (is.null(h$source_file)) h$source_file <- NA_character_
      finance_memo$history <- h
    }
  }
  finance_memo$history
}

# The measures, as sh_housing_finance() returns them with nothing asked for.
finance_measures_list <- function() {
  out <- sh_extdata("finance_concepts.csv")
  names(out)[names(out) == "concept"] <- "measure"
  tibble::as_tibble(out)
}

finance_component_set <- function(comps, set, kind) {
  comps$pattern[comps$set == set & comps$kind == kind]
}

finance_files <- function(x) {
  if (is.null(x)) return(character())
  if (!is.character(x) || anyNA(x)) {
    cli::cli_abort("{.arg annual_files} must be paths to workbooks or folders.",
                   class = "socialhousingR_bad_argument")
  }
  named <- x[!dir.exists(x)]
  out <- unlist(lapply(x, function(p) {
    if (dir.exists(p)) list.files(p, pattern = "\\.xlsx?$", full.names = TRUE, ignore.case = TRUE) else p
  }))
  missing <- out[!file.exists(out)]
  if (length(missing)) cli::cli_abort("File not found: {.file {missing}}")
  not_wb <- out[!grepl("\\.xlsx?$", out, ignore.case = TRUE)]
  if (length(not_wb)) {
    cli::cli_abort(c(
      "{.arg annual_files} must be Excel workbooks ({.file .xls} or {.file .xlsx}).",
      "x" = "Not a workbook: {.file {basename(not_wb)}}."
    ), class = "socialhousingR_bad_argument")
  }
  # Workbooks named one by one should all be usable; a folder may hold
  # other files, which are passed over quietly.
  unknown <- named[is.na(vapply(named, finance_kind, character(1)))]
  if (length(unknown)) {
    cli::cli_warn(c(
      "{length(unknown)} workbook{?s} skipped: the file name does not say whether it is a revenue (RO4, RS) or capital (COR) return.",
      "i" = "{.file {basename(unknown)}}"
    ))
  }
  out
}

# Is a workbook an RO4 or a COR return? Decided from its name.
finance_kind <- function(file) {
  b <- basename(file)
  if (grepl("RO4", b, ignore.case = TRUE)) return("RO4")
  if (grepl("(^|[^A-Za-z])RSX([^A-Za-z]|$)", b, ignore.case = TRUE)) return("RSX")
  if (grepl("(^|[^A-Za-z])RS([^A-Za-z]|$)", b, ignore.case = TRUE)) return("RS")
  if (grepl("COR|capital", b, ignore.case = TRUE)) return("COR")
  NA_character_
}

# The summary forms (RS and RSX) give General Fund housing as one service.
# They are used for years with no RO4 workbook.
finance_summary_rules <- function(kind, cw) {
  rules <- if (kind == "RS") {
    data.frame(concept = "gf_housing_net", annual_sheet = "^Net current expenditure",
               annual_group = "", annual_measure = "^Housing services \\(GFRA only\\)$")
  } else {
    data.frame(concept = c("gf_housing_net", "gf_housing_gross"),
               annual_sheet = "", annual_group = "^Housing services \\(GFRA only\\)$",
               annual_measure = c("^Net Current Expenditure$", "^Total Expenditure$"))
  }
  rules$annual_line <- ""
  rules$modern_item <- ""
  rules[rules$concept %in% cw$concept, , drop = FALSE]
}

finance_match <- function(x, r, kind) {
  na_or <- function(v) is.na(v) || !nzchar(v)
  if (kind %in% c("RS", "RSX")) {
    grp <- ifelse(is.na(x$group), "", x$group)
    hit <- grepl(r$annual_measure, x$measure, ignore.case = TRUE)
    if (nzchar(r$annual_group)) hit <- hit & grepl(r$annual_group, grp, ignore.case = TRUE)
    if (nzchar(r$annual_sheet)) hit <- hit & grepl(r$annual_sheet, x$sheet, ignore.case = TRUE)
    return(hit)
  }
  if (kind == "RO4") {
    if (na_or(r$annual_line)) return(rep(FALSE, nrow(x)))
    return(grepl(r$annual_line, x$line, ignore.case = TRUE) & x$measure == r$annual_measure)
  }
  by_item <- !is.na(x$item) & tolower(x$item) == tolower(r$modern_item)
  if (any(by_item)) return(by_item)
  if (na_or(r$annual_measure)) return(rep(FALSE, nrow(x)))
  grp <- ifelse(is.na(x$group), "", x$group)
  if (!na_or(r$annual_group)) {
    return(grepl(r$annual_measure, x$measure, ignore.case = TRUE) &
             grepl(r$annual_group, grp, ignore.case = TRUE))
  }
  # With no service to match, the wanted heading can sit in either of the
  # two heading rows, depending on the year.
  grepl(r$annual_measure, x$measure, ignore.case = TRUE) |
    grepl(r$annual_measure, grp, ignore.case = TRUE)
}

# The published name of a modern data file: from its link, or the name of
# the local copy the caller passed.
finance_file_name <- function(url, file) {
  if (!is.null(file)) return(basename(file))
  if (is.null(url) || is.na(url)) return(NA_character_)
  utils::URLdecode(basename(url))
}

#' Annual finance workbooks and where they come from
#'
#' Lists the yearly revenue and capital outturn workbooks behind the years
#' of [sh_housing_finance()] that come before the multi-year data sets:
#' each workbook's form and year, the link it was downloaded from and the
#' GOV.UK page that publishes it. With `download = TRUE` the workbooks are
#' fetched and kept in the cache.
#'
#' @param download Download the workbooks. They total about 110 MB.
#' @param refresh Download again even if cached copies exist.
#'
#' @details
#' You do not need these files to use [sh_housing_finance()]: the headline
#' measures for the earlier years were read from them once and are shipped
#' with the package. Each row of that series names its workbook in the
#' `source_file` column, which matches `file` here.
#'
#' Download them to read a line that is not one of the headline measures,
#' with [sh_ro4_annual()] and [sh_cor_annual()], or to rebuild the series
#' yourself with `sh_housing_finance("all", annual_files = "download")`.
#'
#' Capital outturn for 2000-01 to 2006-07 is published as one zip file,
#' named in `archive`. Links were read from GOV.UK in November 2026.
#'
#' @return A tibble with `file`, `form`, `year_start`, `year`, `url`,
#'   `page`, `archive`, `in_series` and `path`. `in_series` says whether
#'   the shipped series takes any figure from the workbook. `path` is `NA`
#'   for workbooks that are not in the cache.
#' @export
#' @examples
#' # Where each year's finance figures came from
#' books <- sh_finance_workbooks()
#' books[books$form == "RO4", c("year", "file", "page")]
#' @examplesIf interactive()
#' # Fetch the workbooks themselves (110 MB) and read one in full
#' books <- sh_finance_workbooks(download = TRUE)
#' sh_ro4_annual(books$path[books$form == "RO4" & books$year_start == 2009])
sh_finance_workbooks <- function(download = FALSE, refresh = FALSE) {
  check_flag(download, "download")
  check_flag(refresh, "refresh")
  reg <- sh_extdata("finance_workbooks.csv")
  reg$year_start <- as.integer(reg$year_start)
  reg$archive[!nzchar(reg$archive)] <- NA_character_
  dir <- file.path(sh_cache_dir(), "finance_workbooks")
  dest <- file.path(dir, reg$file)

  if (download) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    todo <- which(refresh | !file.exists(dest))
    failed <- character()
    if (length(todo)) {
      cli::cli_inform("Downloading {length(todo)} annual workbook{?s} from GOV.UK.")
    }
    # Fetch each link once: the zip holds fourteen workbooks.
    for (u in unique(reg$url[todo])) {
      rows <- todo[reg$url[todo] == u]
      zipped <- !is.na(reg$archive[rows[1]])
      target <- if (zipped) file.path(dir, reg$archive[rows[1]]) else dest[rows[1]]
      ok <- tryCatch({
        httr2::req_perform(
          httr2::req_retry(httr2::req_user_agent(httr2::request(u), sh_user_agent()),
                           max_tries = 3),
          path = target
        )
        TRUE
      }, error = function(e) FALSE)
      if (ok && zipped) {
        members <- tryCatch(utils::unzip(target, list = TRUE)$Name, error = function(e) character())
        for (r in rows) {
          m <- members[basename(members) == reg$file[r]]
          if (length(m)) {
            utils::unzip(target, files = m[1], exdir = dir, junkpaths = TRUE)
          }
        }
      }
      right <- vapply(dest[rows], function(d) download_looks_right(d, tools::file_ext(d)), logical(1))
      failed <- c(failed, reg$file[rows][!file.exists(dest[rows]) | file.size(dest[rows]) < 1000 | !right])
      if (zipped && !download_looks_right(target, "zip")) unlink(target)
    }
    if (length(failed)) {
      unlink(file.path(dir, failed))
      cli::cli_warn(c(
        "{length(failed)} workbook{?s} could not be downloaded.",
        "i" = "{.file {utils::head(failed, 5)}}",
        "i" = "The {.field page} column gives the GOV.UK page for each."
      ), class = "socialhousingR_network_error")
    }
  }

  have <- file.exists(dest)
  tibble::tibble(
    file = reg$file, form = reg$form, year_start = reg$year_start, year = fy_label(reg$year_start),
    url = reg$url, page = reg$page, archive = reg$archive,
    in_series = reg$file %in% unique(finance_history()$source_file),
    path = ifelse(have, dest, NA_character_)
  )
}

# Add the finance figures of former authorities into the authorities of
# today (`year` NULL) or of a chosen year. Money is only added when every
# former authority that existed that year has a figure: otherwise the
# total would be part of the area passed off as the whole, so it is left
# empty and flagged "[incomplete]", as in sh_lahs().
finance_regroup <- function(out, year = NULL) {
  lk <- sh_extdata("la_lookup.csv")
  first_year <- as.integer(lk$first_year)
  last_year <- as.integer(lk$last_year)
  if (is.null(year)) {
    to_code <- lk$current_code
    to_name <- lk$current_name
  } else {
    map <- boundary_map(year)
    to_code <- ifelse(is.na(map$to_code), lk$la_code, map$to_code)
    to_name <- ifelse(is.na(map$to_name), lk$la_name, map$to_name)
    later <- unique(out$la_name[out$la_code %in% map$la_code[map$later]])
    if (length(later)) {
      cli::cli_inform(c(
        "!" = "{length(later)} authorit{?y was/ies were} created after {fy_label(year)} and cannot be split back{if (length(later) > 4) ', among them' else ':'} {.val {utils::head(later, 4)}}.",
        "i" = "Their rows are left as published. Use {.code geography = \"latest\"} for areas that match across every year."
      ))
    }
  }
  m <- match(out$la_code, lk$la_code)
  new_code <- ifelse(is.na(m), out$la_code, to_code[m])
  new_name <- ifelse(is.na(m), out$la_name, to_name[m])
  g <- paste(new_code, out$year_start, out$concept, sep = "\r")
  f <- factor(g, levels = unique(g))
  first <- !duplicated(g)
  total <- as.numeric(rowsum(ifelse(is.na(out$value), 0, out$value), f, reorder = TRUE))
  have <- as.integer(tapply(ifelse(is.na(out$value), NA_character_, out$la_code), f,
                            function(v) length(unique(v[!is.na(v)]))))
  # How many authorities made up each area in each year.
  yrs <- sort(unique(out$year_start))
  expected_tab <- unlist(lapply(yrs, function(y) {
    n <- table(to_code[first_year <= y & last_year >= y])
    if (!length(n)) return(integer())
    stats::setNames(as.integer(n), paste(names(n), y, sep = "\r"))
  }))
  expected <- expected_tab[paste(new_code[first], out$year_start[first], sep = "\r")]
  expected[is.na(expected)] <- 1L
  parts <- as.integer(table(f))
  short <- expected > 1L & have < expected
  data.frame(
    la_code = new_code[first], la_name = new_name[first], year_start = out$year_start[first],
    concept = out$concept[first],
    value = ifelse(short | have == 0L, NA_real_, total),
    flag = ifelse(short, "[incomplete]", ifelse(parts > 1L, "[aggregated]", NA_character_)),
    source = out$source[first],
    source_item = out$source_item[first],
    source_file = out$source_file[first], stringsAsFactors = FALSE
  )
}

# One name for each area code. The workbooks spell an authority several
# ways over the years ("Barking & Dagenham", "Barking and Dagenham"), and
# some capital outturn workbooks give the area code, or a nought, where
# the name should be. Use the name the lookup has for the code, or
# failing that the most recent proper name the code carries in the series.
finance_names <- function(la_code, la_name) {
  bad <- is.na(la_name) | !nzchar(trimws(la_name)) | la_name == "0" |
    grepl("^[EWSNK][0-9]{8}$", la_name)
  coded <- !is.na(la_code) & grepl("^[EWSNK][0-9]{8}$", la_code)
  lk <- sh_extdata("la_lookup.csv")
  fix <- lk$la_name[match(la_code, lk$la_code)]
  ok <- !bad & coded
  last <- !duplicated(la_code[ok], fromLast = TRUE)
  elsewhere <- la_name[ok][last][match(la_code, la_code[ok][last])]
  fix <- ifelse(is.na(fix), elsewhere, fix)
  out <- ifelse(coded & !is.na(fix), fix, la_name)
  left <- is.na(out) | out == "0" | !nzchar(trimws(out))
  out[left] <- la_code[left]
  out
}
