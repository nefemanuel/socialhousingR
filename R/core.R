#' New social housing lettings (CORE summary tables)
#'
#' Reads the national summary tables from the Continuous Recording of
#' Lettings and Sales in Social Housing in England (CORE): every new
#' letting by a council or housing association, by type of letting,
#' tenancy, rent, property and tenant, mostly from 2007-08 and some from
#' 1995-96.
#'
#' These tables are for England as a whole. The publisher does not
#' release an open file by local authority: area figures are in an
#' online dashboard, and letting-level records are held by the UK Data
#' Service under licence. For lettings by authority use [sh_lahs()]
#' (`sh_find("lettings")`), which covers councils only.
#'
#' @param table The table wanted, as in the publisher's contents list,
#'   for example `"1a"` or `"Table 2c"`. Leave it out to list the tables
#'   in the release.
#' @param release `"tenancies"` (lettings, properties and rents) or
#'   `"tenants"` (who the homes were let to).
#' @param file Path to a copy of the workbook. If `NULL` it is downloaded
#'   from GOV.UK and cached.
#' @param refresh Download again even if a cached copy exists.
#'
#' @return With no `table`, a tibble with one row per table in the
#'   release: `table` and `title`.
#'
#'   Otherwise a tibble holding the table as published, one row per line of
#'   the table. Columns that are numbers are returned as numbers, with
#'   the publisher's markers such as `[nc]` (not collected) as `NA`.
#'   When the first column is a financial year, `year`, `year_start` and
#'   `year_end` are added. The table's title and the publisher's notes are
#'   attached: `sh_notes()` gives them column by column and
#'   `attr(x, "title")` is the table's title.
#' @examples
#' \dontshow{
#' # Run on the bundled sample, so that this page is checked without a download.
#' old <- options(socialhousingR.use_samples = TRUE)
#' x <- sh_core("1a")
#' stopifnot(x$total[x$year_start == 2018] == 313964)
#' options(old)
#' }
#' @examplesIf interactive()
#' # Which tables are there?
#' sh_core()                       # the tenancy tables
#' sh_core(release = "tenants")    # the tenant tables
#'
#' # 1. How many new social lettings are there each year? An MHCLG research
#' # report on allocations counted 314,000 lettings during 2018/19.
#' lets <- sh_core("1a")
#' lets[lets$year_start %in% c(2018, 2024), c("year", "total")]   # 313,964 and 262,942
#'
#' # 2. And how far have they fallen since the series began?
#' lets[c(1, nrow(lets)), c("year", "total")]
#'
#' # 3. What share of the stock is let afresh each year?
#' turnover <- sh_core("1c")
#' attr(turnover, "title")
#' turnover
#'
#' # Who the homes were let to
#' sh_core("3a", "tenants")
#' @export
sh_core <- function(table = NULL, release = c("tenancies", "tenants"), file = NULL, refresh = FALSE) {
  release <- arg_match(release)
  check_flag(refresh, "refresh")
  if (is.null(table) || is_blank(table)) return(core_tables_list(release, file, refresh))
  if (!is.character(table) && !is.numeric(table) || length(table) != 1L || is.na(table)) {
    cli::cli_abort("{.arg table} must be one table name, for example {.val 1a}.",
                   class = "socialhousingR_bad_argument")
  }
  got <- core_file(release, file, refresh)
  sheets <- core_sheets(got$path)
  want <- gsub("[^a-z0-9]", "", sub("^table", "", tolower(as.character(table))))
  have <- gsub("[^a-z0-9]", "", sub("^table", "", tolower(sheets)))
  hit <- sheets[have == want & grepl("^table", tolower(sheets))]
  if (length(hit) != 1L) {
    cli::cli_abort(c(
      "There is no table {.val {table}} in the CORE {release} summary tables.",
      "i" = "{.code sh_core(release = \"{release}\")} lists the {sum(grepl('^table', tolower(sheets)))} tables."
    ), class = "socialhousingR_bad_argument")
  }
  rows <- read_guard(ods_sheet_rows(got$path, paste0("\"", hit, "\"")), got$path, "the CORE summary tables")
  width <- vapply(rows, function(r) sum(!is.na(r) & nzchar(r)), integer(1))
  head_row <- which(width >= 2L)[1]
  if (is.na(head_row)) {
    cli::cli_abort("Table {.val {table}} is not laid out as expected.",
                   class = "socialhousingR_layout_error")
  }
  heads <- rows[[head_row]]
  heads <- heads[seq_len(max(which(!is.na(heads) & nzchar(heads))))]
  body <- rows[seq_along(rows) > head_row & width > 0L]
  mat <- t(vapply(body, function(r) { length(r) <- length(heads); r }, character(length(heads))))
  if (length(heads) == 1L) mat <- t(mat)
  clean <- trimws(gsub("\\s*\\[note [0-9]+\\]", "", heads))
  nm <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(clean)))
  nm[!nzchar(nm)] <- paste0("column_", which(!nzchar(nm)))
  nm <- make.unique(nm, sep = "_")
  out <- as.data.frame(mat, stringsAsFactors = FALSE)
  names(out) <- nm
  num <- function(x) {
    y <- gsub("[,%]", "", x)
    y[grepl("^\\[.*\\]$", y) | y %in% c("", "-", "..")] <- NA
    v <- suppressWarnings(as.numeric(y))
    if (all(is.na(v) == is.na(y))) v else NULL
  }
  for (j in seq_along(out)[-1]) {
    v <- num(out[[j]])
    if (!is.null(v)) out[[j]] <- v
  }
  if (all(grepl("^[0-9]{4}/[0-9]{2}", out[[1]]))) {
    year <- as.integer(substr(out[[1]], 1, 4))
    out <- cbind(year_start = year, year = fy_label(year), out[-1], stringsAsFactors = FALSE)
  }
  title <- sub("^Table [0-9a-z]+:\\s*", "", rows[[1]][1])
  note_text <- core_notes(got$path, sheets)
  with_notes <- vapply(heads, function(h) {
    used <- regmatches(h, gregexpr("\\[note [0-9]+\\]", h))[[1]]
    txt <- unname(note_text[used])
    paste0(trimws(gsub("\\s*\\[note [0-9]+\\]", "", h)),
           if (length(txt[!is.na(txt)])) paste0(". ", paste(txt[!is.na(txt)], collapse = " ")))
  }, character(1))
  out <- tibble::as_tibble(out)
  keep <- nm %in% names(out)
  attr(out, "sh_notes") <- data.frame(
    name = nm[keep], code = NA_character_,
    meaning = paste0(title, ": ", with_notes[keep]), stringsAsFactors = FALSE
  )
  attr(out, "title") <- title
  attr(out, "sh_core_columns") <- stats::setNames(clean, nm)
  set_provenance(out, paste0("Social housing lettings in England: ", release, " summary tables (CORE)"),
                 got$url, got$retrieved)
}

# The tables in a release, as sh_core() returns them with no table.
core_tables_list <- function(release, file, refresh) {
  got <- core_file(release, file, refresh)
  sheets <- core_sheets(got$path)
  rows <- ods_sheet_rows(got$path, "\"Contents\"")
  two <- Filter(function(r) length(r) >= 2L && grepl("^Table", r[1]), rows)
  tibble::tibble(
    table = vapply(two, function(r) tolower(sub("^Table\\s*", "", r[1])), character(1)),
    title = vapply(two, function(r) r[2], character(1))
  )
}

core_file <- function(release, file, refresh) {
  if (is.null(file)) return(sh_fetch(paste0("core_", release), refresh = refresh))
  check_file(file)
  list(path = file, url = NA_character_, retrieved = as.Date(file.info(file)$mtime))
}

core_sheets <- function(path) {
  sheets <- read_guard(ods_sheet_names(path), path, "the CORE summary tables")
  if (!any(grepl("^Table_", sheets)) || !any(grepl("^contents$", sheets, ignore.case = TRUE))) {
    cli::cli_abort(c(
      "This is not a CORE summary tables workbook.",
      "i" = "It should be the file named {.file Social_Housing_Lettings_in_England__..._Summary_Tables__....ods}."
    ), class = "socialhousingR_wrong_file")
  }
  sheets
}

core_notes <- function(path, sheets) {
  s <- sheets[grepl("^notes$", sheets, ignore.case = TRUE)]
  if (!length(s)) return(character())
  rows <- Filter(function(r) length(r) >= 2L && grepl("^\\[note", r[1]),
                 ods_sheet_rows(path, paste0("\"", s[1], "\"")))
  stats::setNames(vapply(rows, function(r) r[2], character(1)),
                  vapply(rows, function(r) r[1], character(1)))
}
