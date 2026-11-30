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
#' @return A tibble with one row per match: `source`, `name` (the plain
#'   name to ask for, when there is one), `code` (the publisher's code),
#'   `label`, `landlord`, `start_year`, `end_year` and `how`, the call
#'   that returns it.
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
  cat <- rbind(data.frame(
    source = "lahs", name = agg$name, code = NA_character_,
    label = paste0(agg$label, " (calculated: ", agg$calculation, ")"),
    landlord = "local_authority", start_year = as.character(agg$start_year),
    end_year = as.character(agg$end_year),
    how = sprintf('sh_lahs("%s")', agg$name), stringsAsFactors = FALSE
  )[names(cat)], cat)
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
  for (w in words) keep <- keep & grepl(gsub("_", " ", w, fixed = TRUE), hay, fixed = TRUE)
  out <- cat[keep, , drop = FALSE]
  # Entries with a plain name first: they are the easiest to use.
  out <- out[order(is.na(out$name), match(out$source, c("finance", "live_table", "sales", "lahs", "revenue", "capital"))), , drop = FALSE]
  out$start_year <- suppressWarnings(as.integer(out$start_year))
  out$end_year <- suppressWarnings(as.integer(out$end_year))
  tibble::as_tibble(out)
}
