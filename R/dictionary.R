#' Data dictionary for a source
#'
#' For LAHS, returns the publisher's description of every variable
#' together with the first and last year it was collected, its scope, and
#' whose housing it describes.
#'
#' The descriptions come from the "Data_Dictionary" sheet of the
#' accessible ODS version of the open data. That file is about 21 MB and
#' holds a copy of all the data, so the first call downloads it and takes
#' a few seconds to find the sheet. The result is cached. For revenue
#' and capital outturn the descriptions come from the publisher's metadata file, and
#' the result also gives the form, row and column each item comes from.
#'
#' @section Landlord labels:
#' `landlord` is one of `"local_authority"`, `"housing_association"`
#' (private registered providers), `"other_provider"` (non-registered
#' providers and other public bodies), `"private_sector"`, `"area"` (the
#' housing register and other questions about everything in the area) or
#' `"unclassified"`. `landlord_basis` says how the label was reached:
#' from the wording of the `"description"`, from the publisher's
#' `"scope"` column, or as the default for the `"section"`. Labels with
#' the basis `"section"` are the least certain.
#'
#' @param source Source id: `"lahs"`, `"revenue"` or `"capital"`.
#' @param search Optional text to look for in the code, description or
#'   note, ignoring case.
#' @param file Optional path to a local copy of the ODS file.
#' @param refresh Download a fresh copy even if one is cached.
#' @return A tibble with one row per variable: `code`, `section`,
#'   `description`, `note`, `optional`, `scope`, `start_year`, `end_year`,
#'   `landlord` and `landlord_basis`.
#' @examplesIf interactive()
#' # The publisher's own description of every LAHS question about waiting lists
#' sh_dictionary("lahs", search = "waiting list")
#' @export
sh_dictionary <- function(source = "lahs", search = NULL, file = NULL,
                          refresh = FALSE) {
  source <- arg_match(source, c("lahs", "revenue", "capital"))
  dict <- switch(source,
    lahs = lahs_dictionary(file, refresh),
    revenue = outturn_dictionary(revenue_spec(), file, refresh),
    capital = outturn_dictionary(capital_spec(), file, refresh)
  )
  if (!is.null(search)) {
    hit <- grepl(search, dict$code, ignore.case = TRUE) |
      grepl(search, dict$description, ignore.case = TRUE) |
      grepl(search, dict$note, ignore.case = TRUE)
    dict <- dict[hit, , drop = FALSE]
  }
  dict
}

lahs_dictionary <- function(file = NULL, refresh = FALSE) {
  if (is.null(file)) {
    got <- sh_fetch("lahs_dictionary", refresh)
    cache <- file.path(sh_cache_dir(), "lahs_dictionary.rds")
    if (file.exists(cache) && !refresh &&
        file.info(cache)$mtime >= file.info(got$path)$mtime) {
      return(readRDS(cache))
    }
    cli::cli_inform("Reading the data dictionary. This takes a few seconds the first time.")
    path <- got$path
  } else {
    check_file(file)
    path <- file
    cache <- NULL
  }

  raw <- ods_sheet_rows(path, "dictionary")
  head_row <- which(vapply(raw, function(r) identical(tolower(r[1]), "column"), logical(1)))[1]
  if (is.na(head_row)) {
    cli::cli_abort("The dictionary sheet does not have the expected layout.",
                   class = "socialhousingR_layout_error")
  }
  header <- tolower(gsub("[^A-Za-z]+", "_", raw[[head_row]]))
  body <- raw[-seq_len(head_row)]
  mat <- t(vapply(body, function(r) {
    length(r) <- length(header)
    r[is.na(r)] <- ""
    r
  }, character(length(header))))
  colnames(mat) <- header
  get <- function(nm) if (nm %in% header) unname(mat[, nm]) else rep(NA_character_, nrow(mat))

  meta <- sh_extdata("lahs_variables.csv")
  code <- get("column")
  m <- match(tolower(code), tolower(meta$code))
  landlord <- meta$landlord[m]
  out <- tibble::tibble(
    code = code,
    section = sub("[0-9].*$", "", code),
    description = get("description"),
    note = get("note"),
    optional = get("optional"),
    scope = get("scope"),
    start_year = year_start(get("start_year")),
    end_year = year_start(get("end_year")),
    landlord = ifelse(is.na(landlord), "unclassified", landlord),
    landlord_basis = meta$landlord_basis[m]
  )
  # Drop the rows that describe identifying columns, not variables
  id_like <- grepl("^(local_authority|lad[0-9]{2}|region_|metropolitan_|county_|year$|status$)",
                   out$code, ignore.case = TRUE)
  out <- out[!id_like, , drop = FALSE]
  if (!is.null(cache)) saveRDS(out, cache)
  out
}

# Pull one sheet out of an ODS file without reading the rest into memory.
# The LAHS file unpacks to more than 1 GB of XML, so the content is read
# in chunks and only the wanted sheet is kept.
ods_sheet_xml <- function(path, name_pattern, chunk = 8e6) {
  con <- unz(path, "content.xml", open = "rb")
  on.exit(close(con))
  carry <- raw()
  found <- FALSE
  parts <- list()
  repeat {
    buf <- readBin(con, "raw", chunk)
    if (length(buf) == 0L) break
    x <- c(carry, buf)
    if (!found) {
      starts <- grepRaw("<table:table ", x, fixed = TRUE, all = TRUE)
      for (s in starts) {
        tag <- rawToChar(x[s:min(length(x), s + 400L)])
        nm <- regmatches(tag, regexpr('table:name="[^"]*"', tag))
        if (length(nm) && grepl(name_pattern, nm, ignore.case = TRUE)) {
          found <- TRUE
          x <- x[s:length(x)]
          break
        }
      }
      if (!found) {
        carry <- utils::tail(x, 600L)
        next
      }
    }
    end <- grepRaw("</table:table>", x, fixed = TRUE)
    if (length(end)) {
      parts[[length(parts) + 1L]] <- x[seq_len(end - 1L)]
      out <- rawToChar(unlist(parts))
      Encoding(out) <- "UTF-8"
      return(out)
    }
    keep <- max(0L, length(x) - 20L)
    parts[[length(parts) + 1L]] <- x[seq_len(keep)]
    carry <- x[seq.int(keep + 1L, length.out = length(x) - keep)]
  }
  cli::cli_abort("No sheet matching {.val {name_pattern}} was found in {.file {basename(path)}}.",
                 class = "socialhousingR_layout_error")
}

ods_sheet_rows <- function(path, name_pattern) {
  xml <- read_guard(suppressWarnings(ods_sheet_xml(path, name_pattern)), path,
                    "an OpenDocument spreadsheet (.ods)")
  rows <- regmatches(xml, gregexpr("(?s)<table:table-row[^>]*>.*?</table:table-row>", xml, perl = TRUE))[[1]]
  cell_rx <- "(?s)<table:(?:covered-)?table-cell([^>]*?)(?:/>|>(.*?)</table:(?:covered-)?table-cell>)"
  out <- lapply(rows, function(row) {
    m <- regmatches(row, gregexec(cell_rx, row, perl = TRUE))[[1]]
    if (length(m) == 0L) return(character())
    attrs <- m[2, ]
    text <- ods_text(m[3, ])
    reps <- suppressWarnings(as.integer(sub('.*number-columns-repeated="([0-9]+)".*', "\\1", attrs)))
    reps[is.na(reps)] <- 1L
    cells <- rep(text, pmin(reps, 50L))
    last <- max(c(0L, which(nzchar(cells))))
    cells[seq_len(last)]
  })
  out[lengths(out) > 0L]
}

ods_text <- function(x) {
  x <- gsub("<text:s[^>]*/>", " ", x)
  x <- gsub("<text:line-break/>", " ", x, fixed = TRUE)
  x <- gsub("</text:p>\\s*<text:p[^>]*>", " ", x)
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  trimws(x)
}

# The names of the sheets in an ODS file, in order.
ods_sheet_names <- function(path) {
  con <- unz(path, "content.xml", open = "rb")
  on.exit(close(con))
  found <- character()
  carry <- raw()
  repeat {
    buf <- readBin(con, "raw", 8e6)
    if (length(buf) == 0L) break
    x <- rawToChar(c(carry, buf))
    Encoding(x) <- "UTF-8"
    hits <- regmatches(x, gregexpr('<table:table table:name="[^"]*"', x, useBytes = TRUE))[[1]]
    found <- c(found, sub('"$', "", sub('^<table:table table:name="', "", hits)))
    carry <- utils::tail(c(carry, buf), 600L)
  }
  unique(ods_text(found))
}
