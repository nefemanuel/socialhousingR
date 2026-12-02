#' Read an annual RO4 (housing services) workbook
#'
#' Before 2017-18 revenue outturn was published as one Excel workbook per
#' form per year. `sh_ro4_annual()` reads one RO4 workbook, whatever its
#' layout, and returns one row per authority, line and column of the
#' form.
#'
#' Lines are returned under the label printed in that year's workbook.
#' Labels and the set of lines change between years, and they are not yet
#' matched to the item names used by [sh_revenue()], so check the labels
#' before joining years together. Workbooks for 2008-09 have General Fund
#' housing only; Housing Revenue Account lines appear in later years.
#'
#' Figures are in thousands of pounds, in cash terms.
#'
#' @param file Path to an RO4 workbook (`.xls` or `.xlsx`) downloaded from
#'   GOV.UK.
#' @return A tibble with the standard identifying columns, the
#'   publisher's own authority code (`la_lgf_code`), and `section`,
#'   `line_no`, `line`, `measure`, `landlord` and `value`. `measure` is
#'   one of `empl`, `run_exp`, `tot_exp`, `sfc`, `oth_inc`, `tot_inc`,
#'   `net_cur_exp`, `cap_items` or `net_tot_cst`. `la_code` is `NA` where
#'   the authority's 'ONS' code could not be found.
#' @examplesIf interactive()
#' # Read one year's housing revenue workbook, fetched with sh_finance_workbooks()
#' books <- sh_finance_workbooks(download = TRUE)
#' x <- sh_ro4_annual(books$path[books$form == "RO4" & books$year_start == 2016][1])
#' x[x$line == "Repairs and maintenance", ]
#' @export
sh_ro4_annual <- function(file) {
  check_installed("readxl", reason = "to read Excel workbooks.")
  check_file(file)
  sheets <- read_guard(readxl::excel_sheets(file), file, "an Excel workbook")
  data_sheets <- sheets[grepl("LA Data", sheets, ignore.case = TRUE)]
  if (length(data_sheets) == 0L) {
    cli::cli_abort(c(
      "No sheet named like {.val LA Data} in {.file {basename(file)}}.",
      "i" = "Sheets found: {.val {sheets}}."
    ), class = "socialhousingR_layout_error")
  }
  parts <- lapply(data_sheets, function(sh) {
    m <- as.matrix(suppressMessages(readxl::read_excel(
      file, sheet = sh, col_names = FALSE, col_types = "text", .name_repair = "minimal"
    )))
    m[is.na(m)] <- ""
    ro4_parse_sheet(trimws(gsub("\\s+", " ", m)), sh)
  })
  out <- do.call(rbind, parts)

  # The same line and column can appear more than once (merged cells and
  # repeated sheets). Keep the copy that holds the figures.
  key <- paste(out$line, out$measure, sep = "\r")
  src <- paste(out$.sheet, out$.col, sep = "\r")
  weight <- tapply(abs(out$value), list(src), sum, na.rm = TRUE)
  first_src <- tapply(src, key, function(s) {
    u <- unique(s)
    u[which.max(weight[u])]
  })
  out <- out[src == first_src[key], , drop = FALSE]

  yr <- out$year_start
  codes <- sh_extdata("lgf_codes.csv")
  from_lookup <- codes$ons_code[match(out$la_lgf_code, codes$lgf_code)]
  la_code <- ifelse(nzchar(out$.ons), out$.ons, from_lookup)
  # Authorities abolished before the code lookup begins are matched by
  # name to the housing authority lookup.
  lk <- sh_extdata("la_lookup.csv")
  by_name <- lk$la_code[match(ro4_name_key(out$la_name), ro4_name_key(lk$la_name))]
  is_housing <- toupper(out$la_class) %in% c("SD", "UA", "MD", "L", "LB")
  la_code <- ifelse(is.na(la_code) & is_housing, by_name, la_code)
  res <- tibble::tibble(
    nation = "England",
    la_code = la_code,
    la_lgf_code = out$la_lgf_code,
    la_name = out$la_name,
    la_class = out$la_class,
    year_start = yr,
    year = fy_label(yr),
    period_start = fy_start(yr),
    period_end = fy_end(yr),
    frequency = "annual",
    section = out$section,
    line_no = out$line_no,
    line = out$line,
    measure = out$measure,
    landlord = ifelse(grepl("hra|housing revenue account", paste(out$section, out$line),
                            ignore.case = TRUE) &
                        !grepl("non-hra|to hra tenants", out$line, ignore.case = TRUE),
                      "local_authority", "area"),
    value = out$value
  )
  attr(res, "sh_unit") <- "GBP thousands, cash terms"
  set_provenance(res, "Revenue Outturn RO4, annual workbook (MHCLG)",
                 normalizePath(file), as.Date(file.info(file)$mtime))
}

ro4_name_key <- function(x) {
  x <- tolower(x)
  x <- gsub("&", "and", x, fixed = TRUE)
  x <- gsub("\\b(ua|city of|city|council|borough|district|london borough of|royal borough of|the)\\b", " ", x)
  x <- gsub("[^a-z]+", " ", x)
  trimws(gsub("\\s+", " ", x))
}

ro4_measure <- function(x) {
  x <- tolower(x)
  out <- rep(NA_character_, length(x))
  rules <- c(net_tot_cst = "net total cost", net_cur_exp = "net current",
             tot_exp = "total expenditure", tot_inc = "total income",
             empl = "employees", run_exp = "running", sfc = "sales",
             oth_inc = "other income", cap_items = "capital (charges|items)")
  for (nm in names(rules)) {
    hit <- is.na(out) & grepl(rules[[nm]], x)
    out[hit] <- nm
  }
  out
}

ro4_parse_sheet <- function(m, sheet) {
  h <- which(tolower(m[, 1]) == "e-code")[1]
  if (is.na(h)) {
    cli::cli_abort("Sheet {.val {sheet}} has no {.val E-code} header row.",
                   class = "socialhousingR_layout_error")
  }
  hdr <- tolower(m[h, ])
  c_ons <- which(hdr == "ons code")[1]
  c_name <- which(grepl("^local authority", hdr))[1]
  c_class <- which(hdr == "class")[1]
  rows <- which(grepl("^E[0-9]{4}$", m[, 1]))
  cols <- seq_len(ncol(m))
  cols <- cols[cols > c_class]
  top <- seq.int(max(1L, h - 7L), h - 1L)

  long <- function(x) nchar(x) > 12 & !grepl("***", x, fixed = TRUE)
  score <- vapply(top, function(i) sum(long(m[i, cols])), integer(1))
  L <- top[which.max(score)]
  fill <- function(x) {
    x[!nzchar(x)] <- NA
    idx <- cumsum(!is.na(x))
    c(NA, x[!is.na(x)])[idx + 1L]
  }
  label <- fill(m[L, ])
  sect_rows <- setdiff(top[top < L], integer())
  section <- rep(NA_character_, ncol(m))
  for (i in sect_rows) {
    cand <- m[i, ]
    if (sum(nchar(cand[cols]) > 12) >= 1 && !all(grepl("^[0-9]*$", cand[cols]))) {
      cand <- trimws(gsub("\\s+", " ", gsub("\\*", " ", cand)))
      cand <- sub("^(.+?)( \\1)+$", "\\1", cand, perl = TRUE)
      section <- fill(cand)
      break
    }
  }
  is_int_row <- function(i) {
    v <- m[i, cols]
    v <- v[nzchar(v)]
    length(v) > 5 && mean(grepl("^[0-9]+$", v)) > 0.9
  }
  int_rows <- top[vapply(top, is_int_row, logical(1))]
  line_no <- if (length(int_rows)) m[int_rows[1], ] else rep("", ncol(m))

  between <- if (L < h) seq.int(L + 1L, h) else h
  mtext <- vapply(seq_len(ncol(m)), function(j) {
    paste(m[between, j][nzchar(m[between, j])], collapse = " ")
  }, character(1))

  use <- cols[nzchar(mtext[cols]) & !is.na(label[cols])]
  meas <- ro4_measure(mtext[use])
  # Where the column heading is not a standard column of the form, the
  # heading is the line itself and the label above it is the section.
  item_in_header <- is.na(meas)
  line <- ifelse(item_in_header, mtext[use], label[use])
  sect <- ifelse(item_in_header, label[use], section[use])
  meas[item_in_header] <- "net_tot_cst"
  line <- trimws(sub("\\s*\\*+$", "", line))

  yr <- suppressWarnings(as.integer(sub(".*((19|20)[0-9]{2})-[0-9]{2}.*", "\\1", sheet)))
  n <- length(rows)
  data.frame(
    la_lgf_code = rep(m[rows, 1], times = length(use)),
    .ons = rep(if (is.na(c_ons)) rep("", n) else m[rows, c_ons], times = length(use)),
    la_name = rep(m[rows, c_name], times = length(use)),
    la_class = rep(m[rows, c_class], times = length(use)),
    year_start = yr,
    section = rep(sect, each = n),
    line_no = rep(suppressWarnings(as.integer(line_no[use])), each = n),
    line = rep(line, each = n),
    measure = rep(meas, each = n),
    value = suppressWarnings(as.numeric(as.vector(m[rows, use, drop = FALSE]))),
    .sheet = sheet,
    .col = rep(use, each = n),
    stringsAsFactors = FALSE
  )
}
