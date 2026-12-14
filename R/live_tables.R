#' Housing live tables by local authority
#'
#' Reads one of the government's housing "live tables" that give a figure
#' for every local authority, and returns it in the package's standard
#' long layout. These tables add history that the other sources lack:
#' housing association stock from 1997, council rents from the 1990s, and
#' Right to Buy sales by quarter.
#'
#' Call `sh_live_table()` with nothing in the brackets to list the
#' tables it can read.
#'
#' @section What each table is:
#' The numbers are the government's own table numbers.
#'
#' * **104**: every dwelling in England by tenure, a national series from
#'   1801 and by tenure from 1961. One row per date and tenure, with
#'   `la_name` `"England"`. See the section on national totals.
#' * **115**: homes owned by housing associations (private registered
#'   providers) in each area, from 1997.
#' * **702**: average weekly rent of council homes, 1990s to 2022-23.
#'   Discontinued.
#' * **704**: average weekly rent of housing association homes, 1996-97
#'   to 2022-23. Discontinued.
#' * **691**: council homes sold under Right to Buy in each quarter,
#'   2006-07 to 2020-21. Discontinued as a quarterly table.
#' * **692**: money received from Right to Buy sales in each quarter, in
#'   thousands of pounds, 2012-13 to 2020-21. Discontinued as a quarterly
#'   table.
#'
#' `sh_live_table()` on its own returns the same list with units and
#' notes.
#'
#' @section Dates:
#' Stock and waiting list tables are counts on one day, 1 April. A column
#' headed 1997 in the published table is the position at 1 April 1997,
#' which is the end of financial year 1996-97, so it is returned with
#' `year_start` 1996 and both `period_start` and `period_end` set to
#' 1 April 1997. This matches [sh_lahs()], where stock for 1996-97 is the
#' stock at the end of that year. Rent tables cover a financial year.
#' Quarterly tables are returned by quarter, with `frequency` set to
#' `"quarterly"` and a `quarter` column (1 is April to June).
#'
#' @section Live tables and the Local Authority Housing Statistics:
#' Most of what councils report about their own housing is in one file,
#' the Local Authority Housing Statistics, and usually for more years
#' than the live table drawn from it. [sh_lahs()] is the first place to
#' look for figures by authority. The live tables are the right source
#' for England and regional totals, which include the publisher's
#' estimates for missing returns, for housing association stock and
#' rents, for average council rents, and for quarterly Right to Buy
#' sales. The first time a table is read in a session the console says
#' which applies; `sh_live_table()$lahs` says it for every table.
#'
#' @section National totals before 1991:
#' Adding up the authorities gives a lower figure for council stock than
#' table 104 in the early years: 4.66 million against 5.16 million at
#' the end of 1978 (9.6 per cent lower), 4.80 million against 5.12
#' million at the end of 1980 (6.3 per cent), and 3.89 million against
#' 3.94 million at the end of 1990 (1.2 per cent). From 31 March 1991 the
#' two agree to within 0.1 per cent in every year except 2001 and 2002
#' (0.8 per cent), and that is also the first year table 104 shows
#' "other public sector dwellings" as a column of its own (166,691
#' homes). Before then they are counted with homes rented from local
#' authorities. So the returns are complete for what they cover, each
#' district's own homes, and the national series is the one to use for
#' England before 1991. [sh_checks()] lists the years in which an
#' authority's stock jumped, which is how homes from another public
#' landlord show up in the returns.
#'
#' @section Housing association stock before 1997:
#' Table 115 starts in 1997 and no earlier figures by local authority
#' have been published. The Local Authority Housing Statistics open data
#' does not hold housing association stock either: its only stock
#' variables are council-owned dwellings and other public sector
#' dwellings.
#'
#' @param table Table number, for example `115` or `"702"`. Leave it
#'   out to list the supported tables.
#' @param years Financial years to keep, given as the starting year
#'   (`2006` for 2006-07). `NULL` keeps every year.
#' @param geography Which local authority boundaries to use.
#'   `"as_published"` (the default) leaves each figure with the authority
#'   that reported it. A year, such as `2015` or `"2015-16"`, puts every
#'   figure on the boundaries in place that year, adding merged
#'   authorities together. `"latest"` uses the newest boundaries the
#'   package holds. If the year asked for is newer than those, the latest
#'   are used and the console says which. See the section on boundaries
#'   in [sh_lahs()].
#' @param drop `"missing"` (the default) leaves out cells with no number.
#'   `"none"` keeps them, with the published marker in `flag`.
#' @param file Path to a copy of the table. If `NULL` the table is
#'   downloaded from GOV.UK and cached.
#' @param refresh Download again even if a cached copy exists.
#'
#' @details
#' With `geography = "latest"`, figures for authorities that have since
#' merged are added together. A total is only given when every former
#' authority has a figure for the period. Otherwise it is `NA`, flagged
#' `"[incomplete]"`, and a warning says how many totals were affected. For
#' national totals use the default, `geography = "as_published"`.
#'
#' If `file` is a different live table from the one asked for, the
#' function stops and does not relabel it.
#'
#' @return With no `table`, a tibble with one row per supported table:
#'   its number, title, the name used in the `measure` column, whose
#'   housing it describes, the unit, whether it is still updated, the
#'   years covered, a note, and `lahs` (whether the Local Authority
#'   Housing Statistics hold the same measure for longer, and when the
#'   live table is the better source).
#'
#'   With a `table`, a tibble with one row per authority and period: `nation`,
#'   `la_code`, `la_name`, `year`, `year_start`, `year_end`, `quarter` (quarterly
#'   tables only), `period_start`, `period_end`, `frequency`, `status`,
#'   `measure`, `code`, `landlord`, `unit`, `value`, `raw` and `flag`.
#' @seealso [sh_stock()] and [sh_rents()], which are shortcuts to these
#'   tables; [sh_lahs()] for council stock and waiting lists by
#'   authority; [sh_sales()]
#' @examples
#' # Which tables are supported, and when is LAHS the longer series?
#' sh_live_table()[, c("table", "title", "coverage")]
#' @examplesIf interactive()
#' # 1. England's council stock, the national series. Cole et al. (2015)
#' # give 5.1 million in 1980 and 1.7 million in 2014.
#' national <- sh_live_table(104)
#' council <- national[national$measure == "local_authority", ]
#' council[format(council$period_end, "%Y") %in% c("1980", "2014"), c("period_end", "value")]
#' #> 5,119,000 at 31 December 1980; 1,668,772 at 31 March 2014
#'
#' # 2. Housing association homes in each area since 1997
#' ha <- sh_live_table(115)
#' sh_plot(ha, la = c("Hackney", "Islington"))
#'
#' # 3. Right to Buy sales by quarter, either side of the higher discounts
#' # brought in in April 2012
#' q <- sh_live_table(691, years = 2011:2013)
#' aggregate(value ~ year + quarter, q, sum)
#' #> 443 sales in April to June 2012; 2,178 in the same quarter of 2013.
#'
#' # Housing association stock on the boundaries of 2015
#' sh_live_table(115, geography = 2015)
#' @export
sh_live_table <- function(table = NULL, years = NULL,
                          geography = "as_published",
                          drop = c("missing", "none"),
                          file = NULL, refresh = FALSE) {
  if (is.null(table) || is_blank(table)) return(live_tables_list())
  geo <- check_geography(geography)
  drop <- arg_match(drop)
  years <- check_years(years)
  check_flag(refresh, "refresh")
  if (length(table) != 1L || is.na(table)) {
    cli::cli_abort(c("{.arg table} must be one table number, for example {.code 115}.",
                     "i" = "{.code sh_live_table()} lists the tables."),
                   class = "socialhousingR_bad_argument")
  }
  reg <- sh_extdata("live_tables.csv")
  id <- gsub("[^0-9]", "", as.character(table)[1])
  spec <- reg[reg$table == id, , drop = FALSE]
  if (id %in% c("116", "600")) {
    use <- if (id == "116") c("sh_stock(\"local_authority\")", "sh_lahs(\"council_stock\")") else c("sh_waiting_lists()", "sh_lahs(\"waiting_list\")")
    cli::cli_abort(c(
      "Live table {id} is no longer read: LAHS holds the same figures for every authority.",
      "i" = "Use {.code {use[1]}} or {.code {use[2]}}."
    ), class = "socialhousingR_unknown_table")
  }
  if (nrow(spec) != 1L) {
    cli::cli_abort(c(
      "Live table {.val {table}} is not supported.",
      "i" = "Supported tables: {.val {reg$table}}. {.code sh_live_table()} lists them."
    ), class = "socialhousingR_unknown_table")
  }
  if (id == "104") return(live_table_104(years, drop, file, refresh))
  if (geo$mode == "current" || geo$regroup) {
    if (grepl("per_week", spec$unit)) cli::cli_abort(c(
      "Rents are averages, so they cannot be added together into merged authorities.",
      "i" = "Use {.code geography = \"as_published\"}."
    ), class = "socialhousingR_not_additive")
    if (geo$regroup) return(regroup_call(geo))
  }
  geography <- geo$mode

  if (is.null(file)) {
    got <- sh_fetch(paste0("live_table_", id), refresh = refresh)
  } else {
    check_file(file)
    got <- list(path = file, url = NA_character_, retrieved = as.Date(file.info(file)$mtime))
  }

  live_check_table(got$path, NULL, id)
  rows <- read_guard(live_rows(got$path, spec$sheet), got$path, "a live table workbook")
  live_check_table(got$path, rows, id)
  out <- live_parse(rows, spec)

  if (!is.null(years)) {
    check_years_found(years, out$year_start, paste("live table", id))
    out <- out[out$year_start %in% years, , drop = FALSE]
  }
  if (geography == "current") {
    # Tables 691 and 692 leave a cell empty for a council that owned no
    # homes. Where LAHS records no Right to Buy sales by that council in
    # that year the cell counts as none. Any other empty cell stays empty.
    no_sales <- if (id %in% c("691", "692")) rtb_no_sales(out) else NULL
    out <- live_to_current(out, no_sales)
    n_assumed <- sum(out$flag %in% "[assumed zero]")
    if (n_assumed) {
      cli::cli_inform(c("i" = "{n_assumed} figure{?s} rest{?s/} on an empty cell counted as none because LAHS has no sales figure and records no council homes there, or fewer than {rtb_few_homes}. They are flagged {.val [assumed zero]}."))
    }
    n_inc <- sum(out$flag %in% "[incomplete]")
    if (n_inc) {
      cli::cli_warn(c(
        "{n_inc} total{?s} for current authorities could not be completed and {?is/are} {.code NA}.",
        "i" = "At least one of the former authorities had no figure for that period.",
        "i" = "For national totals use {.code geography = \"as_published\"}."
      ), class = "socialhousingR_incomplete")
    }
  }
  if (drop == "missing") out <- out[!is.na(out$value), , drop = FALSE]
  if (spec$timing != "quarter") out$quarter <- NULL

  out <- tibble::as_tibble(out)
  if (!is.na(spec$lahs) && nzchar(spec$lahs)) {
    cli::cli_inform(c("i" = spec$lahs), .frequency = "once",
                    .frequency_id = paste0("socialhousingR_live_", id))
  }
  set_provenance(out, paste("Live Table", id), got$url, got$retrieved)
}

# The supported live tables, as sh_live_table() returns them with no table.
live_tables_list <- function() {
  reg <- sh_extdata("live_tables.csv")
  tibble::as_tibble(reg[, c("table", "title", "measure", "landlord", "unit",
                            "timing", "status", "coverage", "scope", "note", "lahs")])
}

# Table 104 is a national series by tenure, not a table by authority.
live_table_104 <- function(years, drop, file, refresh, call = rlang::caller_env()) {
  if (is.null(file)) {
    got <- sh_fetch("live_table_104", refresh = refresh)
  } else {
    check_file(file)
    got <- list(path = file, url = NA_character_, retrieved = as.Date(file.info(file)$mtime))
  }
  rows <- read_guard(ods_sheet_rows(got$path, "\"LT_104\""), got$path, "live table 104")
  head <- which(vapply(rows, function(r) length(r) >= 8L && identical(r[1], "Date") && identical(r[2], "Year"), logical(1)))
  if (length(head) != 1L) {
    cli::cli_abort(c(
      "This does not look like live table 104.",
      "i" = "It should be the file named {.file LiveTable104.ods}."
    ), class = "socialhousingR_wrong_file", call = call)
  }
  body <- rows[(head + 1L):length(rows)]
  body <- body[vapply(body, function(r) length(r) >= 8L && grepl("^[0-9]{4}$", r[2]), logical(1))]
  tenures <- c(owner_occupied = 3L, private_rented = 4L, housing_association = 5L,
               local_authority = 6L, other_public_sector = 7L, all_dwellings = 8L)
  day <- vapply(body, `[`, character(1), 1)
  yr <- as.integer(vapply(body, `[`, character(1), 2))
  when <- as.Date(paste(day, yr), format = "%d %B %Y")
  # A count at 31 March or 1 April closes the financial year before it;
  # one at 31 December falls inside the year it is named for.
  fy <- ifelse(grepl("December", day), yr, yr - 1L)
  pieces <- lapply(names(tenures), function(t) {
    raw <- vapply(body, `[`, character(1), tenures[[t]])
    value <- suppressWarnings(as.numeric(gsub(",", "", raw)))
    tibble::tibble(
      nation = "England", la_code = "E92000001", la_name = "England", year_start = fy,
      year = fy_label(fy), period_start = when, period_end = when,
      frequency = "annual", status = "final", measure = t, code = "live_table_104",
      landlord = if (t %in% c("local_authority", "housing_association")) t else NA_character_,
      unit = "dwellings", value = value, raw = raw,
      flag = ifelse(is.na(value), raw, NA_character_))
  })
  out <- do.call(rbind, pieces)
  if (!is.null(years)) {
    check_years_found(years, out$year_start, "live table 104")
    out <- out[out$year_start %in% years, , drop = FALSE]
  }
  if (drop == "missing") out <- out[!is.na(out$value), , drop = FALSE]
  out <- out[order(out$period_end, match(out$measure, names(tenures))), , drop = FALSE]
  set_provenance(out, "Live Table 104", got$url, got$retrieved)
}

# Read a sheet into a list of character vectors, one per row.
live_rows <- function(path, sheet) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "ods") return(ods_sheet_rows(path, sheet))
  if (!requireNamespace("readxl", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg readxl} is needed to read this table. Install it with {.code install.packages(\"readxl\")}.")
  }
  sheets <- readxl::excel_sheets(path)
  which_sheet <- if (grepl("^[0-9]+$", sheet) && as.integer(sheet) <= length(sheets)) {
    sheets[as.integer(sheet)]
  } else {
    hit <- grep(sheet, sheets, ignore.case = TRUE, value = TRUE)
    if (length(hit)) hit[1] else sheets[1]
  }
  x <- suppressMessages(readxl::read_excel(path, sheet = which_sheet, col_names = FALSE,
                                           col_types = "text", .name_repair = "minimal"))
  m <- as.matrix(x)
  m[is.na(m)] <- ""
  lapply(seq_len(nrow(m)), function(i) unname(trimws(m[i, ])))
}

# Which live tables does a workbook say it holds? Read from its titles.
live_file_tables <- function(path, rows) {
  txt <- if (tolower(tools::file_ext(path)) == "ods") {
    tryCatch({
      con <- unz(path, "content.xml", open = "rb")
      on.exit(close(con))
      rawToChar(readBin(con, "raw", 4e6))
    }, error = function(e) "")
  } else if (is.null(rows)) {
    ""
  } else {
    paste(unlist(utils::head(rows, 15L)), collapse = " ")
  }
  hits <- regmatches(txt, gregexpr("[Tt]able[ _]*[0-9]{3}", txt, useBytes = TRUE))[[1]]
  unique(gsub("[^0-9]", "", hits))
}

# Stop when the workbook is a different live table from the one asked for.
live_check_table <- function(path, rows, id, call = rlang::caller_env()) {
  found <- live_file_tables(path, rows)
  if (length(found) && !id %in% found) {
    cli::cli_abort(c(
      "{.file {basename(path)}} is not live table {id}.",
      "x" = "It says it is live table {.val {found}}."
    ), class = "socialhousingR_wrong_file", call = call)
  }
  invisible()
}

live_period_rx <- "^(\\d{4})(?:[-/](\\d{2}))?(?:\\s*Q([1-4]))?(\\s*[PR])?$"

live_parse <- function(rows, spec) {
  width <- max(lengths(rows))
  m <- t(vapply(rows, function(r) c(r, rep("", width - length(r))), character(width)))
  m[] <- trimws(gsub("\\s+", " ", m))

  is_period <- matrix(grepl(live_period_rx, m, perl = TRUE), nrow = nrow(m))
  header <- which(rowSums(is_period) >= 3L)[1]
  if (is.na(header)) {
    cli::cli_abort("Could not find the row of years in live table {spec$table}. The layout may have changed.",
                   class = "socialhousingR_layout_error")
  }
  period_cols <- which(is_period[header, ])

  is_code <- matrix(grepl("^E0[6-9]\\d{6}$", m), nrow = nrow(m))
  code_col <- which(colSums(is_code) >= 50L)[1]
  if (is.na(code_col)) {
    cli::cli_abort("Could not find local authority codes in live table {spec$table}.",
                   class = "socialhousingR_layout_error")
  }
  head_txt <- m[header, ]
  name_col <- which(grepl("authority", head_txt, ignore.case = TRUE) &
                      !grepl("code", head_txt, ignore.case = TRUE))
  name_col <- name_col[!name_col %in% period_cols & name_col != code_col][1]
  if (is.na(name_col)) name_col <- code_col + 1L

  keep <- which(is_code[, code_col] & seq_len(nrow(m)) > header)
  labels <- head_txt[period_cols]
  parts <- regmatches(labels, regexec(live_period_rx, labels, perl = TRUE))
  first <- as.integer(vapply(parts, `[`, "", 2))
  quarter <- suppressWarnings(as.integer(vapply(parts, `[`, "", 4)))
  provisional <- grepl("P", vapply(parts, `[`, "", 5))

  if (spec$timing == "snapshot") {
    year <- first - 1L
    start <- end <- as.Date(sprintf("%d-04-01", first))
    freq <- "annual"
  } else if (spec$timing == "quarter") {
    year <- first
    q_month <- c(4L, 7L, 10L, 1L)[quarter]
    q_year <- first + (quarter == 4L)
    start <- as.Date(sprintf("%d-%02d-01", q_year, q_month))
    end <- as.Date(sprintf("%d-%02d-01", q_year + (q_month == 10L), c(7L, 10L, 1L, 4L)[quarter])) - 1
    freq <- "quarterly"
  } else {
    year <- first
    start <- fy_start(year)
    end <- fy_end(year)
    freq <- "annual"
  }

  n_la <- length(keep)
  n_p <- length(period_cols)
  raw <- as.vector(m[keep, period_cols, drop = FALSE])
  num <- suppressWarnings(as.numeric(gsub(",", "", raw, fixed = TRUE)))
  flag <- ifelse(is.na(num) & nzchar(raw), raw, NA_character_)
  raw[!nzchar(raw)] <- NA_character_

  out <- data.frame(
    nation = "England",
    la_code = rep(m[keep, code_col], times = n_p),
    la_name = rep(gsub("\\s*\\[note[^]]*\\]|\\s+UA$", "", m[keep, name_col]), times = n_p),
    year_start = rep(year, each = n_la),
    year = rep(fy_label(year), each = n_la),
    quarter = rep(quarter, each = n_la),
    period_start = rep(start, each = n_la),
    period_end = rep(end, each = n_la),
    frequency = freq,
    status = rep(ifelse(provisional, "provisional", "final"), each = n_la),
    measure = spec$measure,
    code = paste0("live_table_", spec$table),
    landlord = spec$landlord,
    unit = spec$unit,
    value = num,
    raw = raw,
    flag = flag,
    stringsAsFactors = FALSE
  )
  out[!(is.na(out$raw) & is.na(out$value)), , drop = FALSE]
}

# Codes used in newer tables for authorities whose code changed without a
# boundary change, mapped to the code the lookup table uses.
live_code_alias <- c(E08000038 = "E08000016", E08000039 = "E08000019")

live_to_current <- function(out, no_sales = NULL) {
  # Cells marked not applicable (an authority that did not exist yet) are
  # left out so they do not blank the total for the area.
  out <- out[!(is.na(out$value) & out$flag %in% "[z]"), , drop = FALSE]
  look <- sh_la_lookup()
  code <- out$la_code
  swap <- code %in% names(live_code_alias)
  code[swap] <- unname(live_code_alias[code[swap]])
  i <- match(code, look$la_code)
  # An empty cell counts as none where LAHS records no Right to Buy sales
  # by that council in that year. Any other empty cell stays empty.
  # Where LAHS has no sales figure at all and the council owned no homes,
  # the cell is also counted as none, and flagged as an assumption.
  assumed <- rep(FALSE, nrow(out))
  if (!is.null(no_sales) && nrow(no_sales)) {
    m <- match(paste(code, out$year_start), paste(no_sales$la_code, no_sales$year_start))
    none <- is.na(out$value) & !is.na(m)
    out$value[none] <- 0
    assumed <- none & (if ("assumed" %in% names(no_sales)) no_sales$assumed[m] %in% TRUE else FALSE)
    out$flag[assumed] <- "[assumed zero]"
  }
  # The same goes for an empty cell in a year the authority did not exist,
  # however the table marks it: tables 691 and 692 use "..", not "[z]".
  ended <- look$last_year[i] < max(look$last_year)    # the rest are still in place
  absent <- !is.na(i) & is.na(out$value) &
    (out$year_start < look$first_year[i] | (ended & out$year_start > look$last_year[i]))
  if (any(absent)) {
    out <- out[!absent, , drop = FALSE]
    code <- code[!absent]
    i <- i[!absent]
    assumed <- assumed[!absent]
  }
  cur_code <- ifelse(is.na(i), code, look$current_code[i])
  cur_name <- ifelse(is.na(i), out$la_name, look$current_name[i])
  key <- paste(cur_code, out$period_start, sep = "\r")
  ukey <- unique(key)
  f <- factor(key, levels = ukey)
  first <- match(ukey, key)
  n <- as.integer(table(f))
  total <- as.numeric(rowsum(out$value, f, reorder = TRUE, na.rm = FALSE))
  res <- out[first, , drop = FALSE]
  res$la_code <- cur_code[first]
  res$la_name <- cur_name[first]
  res$value <- total
  single <- n == 1L
  res$raw <- ifelse(single, res$raw, NA_character_)
  res$flag <- ifelse(single, res$flag, ifelse(is.na(total), "[incomplete]", "[aggregated]"))
  # A total that rests on an assumed zero says so, whether or not it is merged.
  rests <- as.integer(rowsum(as.integer(assumed), f, reorder = TRUE)) > 0L
  res$flag[rests & !is.na(total)] <- "[assumed zero]"
  rownames(res) <- NULL
  res
}

# A council with fewer homes than this and no sales figure in LAHS is
# taken to have sold none. The councils concerned had transferred their
# homes and kept none or a handful (the most is 51).
rtb_few_homes <- 100

# Council-years in which an empty cell in a quarterly table counts as
# none. LAHS records no Right to Buy sales (`assumed` is FALSE), or LAHS
# has no sales figure and records that the council owned no homes, or
# fewer than `rtb_few_homes` (`assumed` is TRUE). If LAHS cannot be read the cells stay empty and
# the console says so.
rtb_no_sales <- function(out) {
  gap <- out[is.na(out$value) & !(out$flag %in% "[z]"), , drop = FALSE]
  if (!nrow(gap)) return(NULL)
  code <- gap$la_code
  swap <- code %in% names(live_code_alias)
  code[swap] <- unname(live_code_alias[code[swap]])
  lahs <- tryCatch(
    suppressWarnings(suppressMessages(
      sh_lahs(c("rtb_sales", "council_stock"), years = sort(unique(gap$year_start)),
              geography = "as_published"))),
    error = function(e) NULL)
  if (is.null(lahs) || !all(c("la_code", "year_start", "rtb_sales") %in% names(lahs))) {
    cli::cli_inform(c("i" = "LAHS could not be read, so empty cells for councils that owned no homes are left as {.code NA}."))
    return(NULL)
  }
  lahs <- as.data.frame(lahs[lahs$la_code %in% code, , drop = FALSE])
  stock <- if ("council_stock" %in% names(lahs)) lahs$council_stock else rep(NA_real_, nrow(lahs))
  recorded <- !is.na(lahs$rtb_sales) & lahs$rtb_sales == 0
  no_homes <- is.na(lahs$rtb_sales) & !is.na(stock) & stock < rtb_few_homes
  zero <- lahs[recorded | no_homes, c("la_code", "year_start"), drop = FALSE]
  zero$assumed <- no_homes[recorded | no_homes]
  zero
}
