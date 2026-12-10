#' Look up the definition of a social housing term
#'
#' Returns a plain-language definition, whether the term is defined in
#' statute or only in statistical guidance, the legal basis where there is
#' one, and a link to the source. Many everyday terms, "waiting list"
#' among them, have no statutory definition, and the entry says so.
#'
#' Definitions are summaries written for data users. They are not legal
#' advice and they do not replace the legislation or guidance they point
#' to. Each entry records the date it was last checked against its source.
#'
#' @param term A term, quoted or unquoted: `sh_define("waiting_list")` or
#'   `sh_define(waiting_list)`. Leave empty to list every term.
#' @param nation Nation whose definition is wanted. Definitions differ
#'   across the UK; only England is covered so far.
#' @return A tibble of class `sh_definition` with one row per matching
#'   term. Printing it shows a formatted entry.
#' @examples
#' sh_define()
#' sh_define("waiting_list")
#' sh_define(social_housing)
#' @export
sh_define <- function(term, nation = "England") {
  gl <- tibble::as_tibble(sh_extdata("glossary.csv"))
  gl$checked <- as.Date(gl$checked)
  gl <- gl[gl$nation %in% nation, , drop = FALSE]

  if (missing(term) || is_blank(tryCatch(term, error = function(e) NULL))) {
    return(gl[, c("term", "label", "nation", "landlord", "kind")])
  }

  expr <- rlang::enexpr(term)
  key <- if (rlang::is_symbol(expr)) {
    nm <- rlang::as_string(expr)
    if (nm %in% gl$term) nm else tryCatch(as.character(term), error = function(e) nm)
  } else {
    as.character(term)
  }
  if (length(key) != 1L || is.na(key) || !nzchar(key)) {
    cli::cli_abort(c("{.arg term} must be one term.",
                     "i" = "Run {.code sh_define()} to list the terms available."),
                   class = "socialhousingR_bad_argument")
  }
  key <- gsub("[ -]+", "_", tolower(trimws(key)))

  hit <- gl[gl$term %in% key, , drop = FALSE]
  if (nrow(hit) == 0L) {
    near <- near_matches(key, gl$term)
    cli::cli_abort(c(
      "No definition for {.val {key}} in {nation}.",
      "i" = if (length(near)) "Did you mean {.val {near}}?" else "Run {.code sh_define()} to list the terms available."
    ))
  }
  class(hit) <- c("sh_definition", class(hit))
  hit
}

#' @export
print.sh_definition <- function(x, ...) {
  for (i in seq_len(nrow(x))) {
    r <- x[i, ]
    cli::cli_h2("{r$label} ({r$nation})")
    cli::cli_text("{r$definition}")
    cli::cli_text("")
    cli::cli_dl(c(
      "Kind" = r$kind,
      "Whose housing" = r$landlord,
      "Legal basis" = if (is.na(r$legal_basis)) "None recorded" else r$legal_basis,
      "Source" = paste0(r$source, " <", r$source_url, ">"),
      "Note" = r$caveat,
      "Checked" = format(r$checked)
    ))
  }
  invisible(x)
}
