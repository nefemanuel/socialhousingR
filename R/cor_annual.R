#' Read an annual capital outturn (COR) workbook
#'
#' Before the capital outturn time series begins in 2018-19, capital
#' outturn was published as several Excel workbooks a year (COR1 to COR5,
#' later COR A to D). `sh_cor_annual()` reads one workbook, whatever its
#' layout, and returns one row per authority and column.
#'
#' Columns are described by the headings printed in the workbook: a
#' `group` (usually the service, such as "Total Housing") and a `measure`
#' (such as "Total Expenditure"). Headings change between years and are
#' not yet matched to the item names used by [sh_capital()]. Workbooks
#' for 2017-18 also carry those item names, returned in `item`.
#'
#' Older workbooks report housing as a single service. They do not split
#' capital spending between the Housing Revenue Account and the General
#' Fund, though COR4 shows how much was financed from the Housing Revenue
#' Account and the Major Repairs Reserve.
#'
#' Figures are in thousands of pounds, in cash terms.
#'
#' @param file Path to a COR workbook (`.xls` or `.xlsx`) from GOV.UK.
#' @param items `"housing"` (default) keeps columns about housing, the
#'   Housing Revenue Account and the Major Repairs Reserve. `"all"` keeps
#'   every column.
#' @return A tibble with the standard identifying columns, the
#'   publisher's own authority code (`la_lgf_code`), and `sheet`, `group`,
#'   `measure`, `item`, `landlord` and `value`.
#' @examplesIf interactive()
#' # Read one year's capital outturn workbook, fetched with sh_finance_workbooks()
#' books <- sh_finance_workbooks(download = TRUE)
#' sh_cor_annual(books$path[books$form == "COR4" & books$year_start == 2007][1])
#' @export
sh_cor_annual <- function(file, items = c("housing", "all")) {
  items <- arg_match(items)
  cor_annual_read(file, items, check_kind = TRUE)
}

# The reader behind sh_cor_annual(). The joined finance series also uses
# it for the revenue summary forms (RS, RSX), which share the layout.
cor_annual_read <- function(file, items, check_kind = TRUE) {
  check_installed("readxl", reason = "to read Excel workbooks.")
  check_file(file)
  sheets <- read_guard(readxl::excel_sheets(file), file, "an Excel workbook")
  if (check_kind) cor_check_kind(file, sheets)
  skip <- grepl("drop|front|symbol|index|col refs|lists|by services|service breakdown",
                sheets, ignore.case = TRUE)
  parts <- lapply(sheets[!skip], function(sh) {
    m <- as.matrix(suppressMessages(readxl::read_excel(
      file, sheet = sh, col_names = FALSE, col_types = "text", .name_repair = "minimal"
    )))
    if (nrow(m) < 20L || ncol(m) < 4L) return(NULL)
    m[is.na(m)] <- ""
    cor_parse_sheet(trimws(gsub("\\s+", " ", m)), sh)
  })
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0L) {
    cli::cli_abort(c(
      "No authority-level data sheet found in {.file {basename(file)}}.",
      "i" = "Sheets found: {.val {sheets}}."
    ), class = "socialhousingR_layout_error")
  }
  out <- do.call(rbind, parts)
  if (check_kind) cor_check_kind(file, c(sheets, unique(out$.title)))

  yr <- cor_year(c(basename(file), sheets, unique(out$.title)))
  has_item <- !is.na(out$item) & nzchar(out$item)
  txt <- paste(out$group, out$measure)
  about_housing <- ifelse(has_item, capital_spec()$is_housing(out$item),
                          grepl("hous|\\bhra\\b|major repairs|\\bmrr", txt, ignore.case = TRUE))
  if (items == "housing") out <- out[about_housing, , drop = FALSE]

  codes <- sh_extdata("lgf_codes.csv")
  la_code <- ifelse(nzchar(out$.ons), out$.ons,
                    codes$ons_code[match(out$la_lgf_code, codes$lgf_code)])
  lk <- sh_extdata("la_lookup.csv")
  by_name <- lk$la_code[match(ro4_name_key(out$la_name), ro4_name_key(lk$la_name))]
  is_housing <- toupper(out$la_class) %in% c("SD", "UA", "MD", "L", "LB")
  la_code <- ifelse(is.na(la_code) & is_housing, by_name, la_code)

  has_item <- !is.na(out$item) & nzchar(out$item)
  txt <- paste(out$group, out$measure)
  hra <- grepl("\\bhra\\b|housing revenue account|major repairs|\\bmrr", txt, ignore.case = TRUE)
  hous <- grepl("hous", txt, ignore.case = TRUE)
  landlord <- ifelse(hra, "local_authority", ifelse(hous, "area", "not_applicable"))
  landlord[has_item] <- capital_landlord(out$item[has_item])
  form <- toupper(regmatches(basename(file), regexpr("COR[ _]?[A-D1-5][0-9]?", basename(file),
                                                      ignore.case = TRUE)))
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
    form = if (length(form)) gsub("COR[ _]?", "COR ", form) else NA_character_,
    sheet = out$.sheet,
    group = out$group,
    measure = out$measure,
    item = out$item,
    landlord = landlord,
    value = out$value
  )
  attr(res, "sh_unit") <- "GBP thousands, cash terms"
  set_provenance(res, "Capital Outturn Return, annual workbook (MHCLG)",
                 normalizePath(file), as.Date(file.info(file)$mtime))
}

# Financial year from a file name, sheet name or title: "2007-08",
# "201803" (year ending March 2018) or "1718".
cor_year <- function(x) {
  for (s in x) {
    if (grepl("(19|20)[0-9]{2}-[0-9]{2}", s)) {
      return(as.integer(sub(".*?((19|20)[0-9]{2})-[0-9]{2}.*", "\\1", s, perl = TRUE)))
    }
    if (grepl("(^|[^0-9])20[0-9]{2}03([^0-9]|$)", s)) {
      return(as.integer(sub(".*?(20[0-9]{2})03.*", "\\1", s, perl = TRUE)) - 1L)
    }
  }
  for (s in x) {
    if (grepl("(^|[^0-9])([0-9]{2})([0-9]{2})([^0-9]|$)", s)) {
      p <- regmatches(s, regexpr("[0-9]{4}", s))
      a <- as.integer(substr(p, 1, 2)); b <- as.integer(substr(p, 3, 4))
      if (b == (a + 1L) %% 100L) return(2000L + a)
    }
  }
  NA_integer_
}

cor_parse_sheet <- function(m, sheet) {
  # The publisher's own authority code (E0101) is usually in the first
  # column, but some years put the ONS code first.
  n_codes <- vapply(seq_len(min(4L, ncol(m))), function(j) sum(grepl("^E[0-9]{4}$", m[, j])), integer(1))
  c_lgf <- which.max(n_codes)
  rows <- which(grepl("^E[0-9]{4}$", m[, c_lgf]))
  if (length(rows) < 50L) return(NULL)
  first <- rows[1]
  if (first < 2L) return(NULL)
  top <- seq.int(max(1L, first - 9L), first - 1L)
  classes <- c("UA", "SD", "MD", "L", "LB", "SC", "O")
  is_class <- vapply(seq_len(min(8L, ncol(m))), function(j) {
    v <- m[rows, j]
    all(v[nzchar(v)] %in% classes) && any(nzchar(v))
  }, logical(1))
  c_class <- which(is_class)[1]
  if (is.na(c_class)) return(NULL)
  # A subclass column can follow the class column.
  after <- c_class + 1L
  if (after <= ncol(m)) {
    v <- m[rows, after]
    if (any(nzchar(v)) && all(nchar(v) <= 4) && !any(grepl("^-?[0-9.]+$", v[nzchar(v)]))) c_class2 <- after else c_class2 <- c_class
  } else c_class2 <- c_class
  c_ons <- which(vapply(seq_len(c_class), function(j) all(grepl("^E[0-9]{8}$", m[rows, j][nzchar(m[rows, j])])) && any(nzchar(m[rows, j])), logical(1)))[1]
  c_name <- setdiff(seq_len(c_class - 1L), c(c_lgf, c_ons))[1]
  cols <- seq_len(ncol(m))
  cols <- cols[cols > c_class2]
  if (length(cols) == 0L) return(NULL)

  filled <- function(i) nzchar(m[i, cols])
  is_numeric_row <- function(i) {
    v <- m[i, cols][filled(i)]
    length(v) > 0 && mean(grepl("^[0-9]", v)) >= 0.6
  }
  is_code_row <- function(i) {
    v <- m[i, cols][filled(i)]
    length(v) > 0 && mean(grepl("^[A-Za-z0-9]+-[A-Za-z0-9]+-[A-Za-z0-9]+", v)) >= 0.8
  }
  has_text <- vapply(top, function(i) any(filled(i)), logical(1))
  num <- vapply(top, is_numeric_row, logical(1))
  code <- vapply(top, is_code_row, logical(1))
  text_rows <- top[has_text & !num & !code]
  if (length(text_rows) == 0L) return(NULL)
  item <- if (any(code)) gsub("-", "_", m[top[code][1], ], fixed = TRUE) else rep(NA_character_, ncol(m))

  fill <- function(x) {
    x[!nzchar(x)] <- NA
    idx <- cumsum(!is.na(x))
    c(NA, x[!is.na(x)])[idx + 1L]
  }
  mrows <- if (length(text_rows) >= 2L) text_rows[-1] else text_rows
  measure <- vapply(seq_len(ncol(m)), function(j) {
    paste(m[mrows, j][nzchar(m[mrows, j])], collapse = " ")
  }, character(1))
  group <- rep(NA_character_, ncol(m))
  if (length(text_rows) >= 2L) {
    g <- m[text_rows[1], ]
    g[seq_len(c_class2)] <- ""
    vc <- cols[nzchar(measure[cols])]
    starts <- vc[measure[vc] == measure[vc[1]]]
    if (length(starts) >= 2L) {
      # The headings repeat for each service. A service label can sit on
      # any column of its block, so read it from within the block.
      block <- findInterval(seq_len(ncol(m)), starts)
      lab <- tapply(g, block, function(v) {
        v <- unique(v[nzchar(v)])
        if (length(v)) v[1] else NA_character_
      })
      lab <- fill(ifelse(is.na(lab), "", lab))
      group <- unname(lab[as.character(block)])
      group[block == 0] <- NA
    } else {
      group <- fill(g)
    }
  }
  group <- trimws(sub("\\s*\\((line )?[0-9]+\\)$", "", group))
  group[grepl("^[0-9. ()a-z]*$", group) & grepl("^[0-9]", group)] <- NA

  use <- cols[nzchar(measure[cols])]
  if (length(use) == 0L) return(NULL)
  # Some workbooks repeat a service label, or leave a block unlabelled.
  # Number the repeats so that no two columns share a description.
  key <- paste(group[use], measure[use], sep = "\r")
  occ <- stats::ave(seq_along(key), key, FUN = seq_along)
  group[use] <- ifelse(occ > 1L, paste0(ifelse(is.na(group[use]), "Unlabelled", group[use]), " (repeat ", occ, ")"), group[use])
  title <- paste(m[top, 1][nzchar(m[top, 1])], collapse = " ")
  n <- length(rows)
  data.frame(
    la_lgf_code = rep(m[rows, c_lgf], times = length(use)),
    .ons = rep(if (is.na(c_ons)) rep("", n) else m[rows, c_ons], times = length(use)),
    la_name = rep(m[rows, c_name], times = length(use)),
    la_class = rep(m[rows, c_class], times = length(use)),
    group = rep(group[use], each = n),
    measure = rep(measure[use], each = n),
    item = rep(item[use], each = n),
    value = suppressWarnings(as.numeric(as.vector(m[rows, use, drop = FALSE]))),
    .sheet = sheet,
    .title = title,
    stringsAsFactors = FALSE
  )
}

# Stop when a workbook is a revenue outturn return, not a capital one.
cor_check_kind <- function(file, titles, call = rlang::caller_env()) {
  titles <- c(basename(file), titles)
  revenue <- any(grepl("revenue outturn|(^|[^a-z])RO[0-9]([^0-9]|$)", titles, ignore.case = TRUE))
  capital <- any(grepl("capital|(^|[^a-z])COR", titles, ignore.case = TRUE))
  if (revenue && !capital) {
    cli::cli_abort(c(
      "{.file {basename(file)}} looks like a revenue outturn workbook, not a capital one.",
      "i" = "Read it with {.fn sh_ro4_annual}."
    ), class = "socialhousingR_wrong_file", call = call)
  }
  invisible()
}
