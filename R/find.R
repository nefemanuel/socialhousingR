#' Search every source for a measure
#'
#' Looks for words in the names, codes and descriptions of everything the
#' package can return, across the Local Authority Housing Statistics,
#' revenue outturn (housing form), capital outturn (housing items), the
#' joined finance series, the live tables and the sales data. Use it to
#' find what something is called before asking for it.
#'
#' @param text One or more words. A row is returned when it contains all
#'   of them, in any order; case is ignored.
#' @param source Optional: keep only `"lahs"`, `"revenue"`, `"capital"`,
#'   `"finance"`, `"live_table"` or `"sales"`.
#'
#' @section Which source comes first:
#' Matches are listed with the first place to look at the top. For money
#' that is the joined finance series ([sh_housing_finance()]). For
#' everything else councils report about their own housing (stock, empty
#' homes, waiting lists, lettings, evictions, sales) it is the Local
#' Authority Housing Statistics ([sh_lahs()]), which is one file with the
#' longest run of years by authority. The live tables follow: use them
#' for England totals, housing associations, average rents and quarterly
#' figures. `see_also` says when another source is the better choice for
#' a row.
#'
#' @return A tibble with one row per match: `source`, `name` (the plain
#'   name to ask for, when there is one), `code` (the publisher's code),
#'   `label`, `landlord`, `start_year`, `end_year`, `how` (the call that
#'   returns it) and `see_also` (when to use a different source).
#' @examples
#' sh_find("waiting list")
#' sh_find("temporary accommodation", source = "finance")
#' @export
sh_find <- function(text, source = NULL) {
  if (!is.character(text) || anyNA(text)) {
    cli::cli_abort("{.arg text} must be one or more words to look for.",
                   class = "socialhousingR_bad_argument")
  }
  cat <- sh_extdata("measures.csv")
  # Totals and rates the package works out are found the same way.
  agg <- sh_aggregates()
  cat <- rbind(cat, data.frame(
    source = "lahs", name = agg$name, code = NA_character_,
    label = paste0(agg$label, " (calculated: ", agg$calculation, ")"),
    landlord = "local_authority", start_year = as.character(agg$start_year),
    end_year = as.character(agg$end_year),
    how = sprintf('sh_lahs("%s")', agg$name), stringsAsFactors = FALSE
  )[names(cat)])
  if (!is.null(source)) {
    bad <- setdiff(source, unique(cat$source))
    if (length(bad)) {
      cli::cli_abort(c("Unknown source{?s}: {.val {bad}}.",
                       "i" = "Choose from {.val {unique(cat$source)}}."))
    }
    cat <- cat[cat$source %in% source, , drop = FALSE]
  }
  words <- unlist(strsplit(tolower(paste(text, collapse = " ")), "\\s+"))
  words <- words[nzchar(words)]
  hay <- tolower(paste(cat$name, cat$code, cat$label, sep = " "))
  hay <- gsub("_", " ", hay, fixed = TRUE)
  keep <- rep(TRUE, nrow(cat))
  # A word has to start a word in the entry: "rent" finds "rents" and
  # "rental" but not "current".
  for (w in words) {
    w <- gsub("_", " ", w, fixed = TRUE)
    w <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", w)
    keep <- keep & grepl(paste0("(^|[^a-z0-9])", w), hay)
  }
  out <- cat[keep, , drop = FALSE]
  # The first place to look comes first. For figures by authority that is
  # the Local Authority Housing Statistics; for money it is the joined
  # finance series. Entries with a plain name lead within each.
  out <- out[order(match(out$source, find_order), is.na(out$name)), , drop = FALSE]
  out$see_also <- find_see_also(out)
  out$start_year <- suppressWarnings(as.integer(out$start_year))
  out$end_year <- suppressWarnings(as.integer(out$end_year))
  tibble::as_tibble(out)
}

# The order sources are listed in: first port of call first.
find_order <- c("finance", "lahs", "live_table", "sales", "revenue", "capital")

# When another source is the better choice for a row.
find_see_also <- function(out) {
  note <- rep(NA_character_, nrow(out))
  live <- sh_extdata("live_tables.csv")
  is_live <- out$source == "live_table"
  note[is_live] <- live$lahs[match(sub("^live_table_", "", out$code[is_live]), live$table)]
  code <- ifelse(is.na(out$code), "", tolower(out$code))
  lahs <- out$source == "lahs"
  unreported <- "Counts only homes not reported to Homes England or the Greater London Authority. Live table 1008 has all affordable housing supply."
  note[lahs & grepl("^[ij][0-9]", code)] <- unreported
  note[lahs & grepl("^(newbuild|non_new|starts)_", ifelse(is.na(out$name), "", out$name)) & !nzchar(code)] <- unreported
  total <- "By authority this is the longest series. For an England total use the live table, which includes estimates for missing returns:"
  note[lahs & code == "a1a"] <- paste(total, "sh_live_table(116).")
  note[lahs & code == "cc1a"] <- paste(total, "sh_live_table(600).")
  note[lahs & code == "b2aa"] <- "Annual. For quarterly figures to 2020-21 use sh_live_table(691); for sales by scheme use sh_sales()."
  note[out$source %in% c("revenue", "capital")] <- "A single line of the return. For headline measures joined across years use sh_housing_finance()."
  note
}
