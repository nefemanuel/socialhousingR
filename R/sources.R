#' List the data sources the package knows about
#'
#' @return A tibble with one row per source: who publishes it, which
#'   nation and landlord type it covers, how often it is published, its
#'   licence, and whether the package can fetch it yet (`status` is
#'   `"available"` or `"planned"`).
#' @examples
#' sh_sources()
#' @export
sh_sources <- function() {
  src <- sh_extdata("sources.csv")
  tibble::as_tibble(src[, c("id", "title", "publisher", "nation", "landlord",
                            "frequency", "coverage", "licence", "status",
                            "release_page")])
}

#' How to cite the package and the data
#'
#' The Open Government Licence requires users to acknowledge the source of
#' the data. `sh_cite()` prints the attribution statement for a table and
#' the citation for the package.
#'
#' @param data Optional. A table returned by a `sh_*()` function. When
#'   given, the statement names the exact file and retrieval date.
#' @return A character vector of citation lines, invisibly.
#' @examples
#' # How to cite the package
#' sh_cite()
#' @examplesIf interactive()
#' # How to cite the source of a table
#' stock <- sh_lahs("council stock")
#' sh_cite(stock)
#' @export
sh_cite <- function(data = NULL) {
  prov <- attr(data, "sh_source")
  lines <- character()
  if (!is.null(prov)) {
    lines <- c(lines, sprintf(
      "Data: %s. Retrieved %s from %s.",
      prov$source, format(prov$retrieved), prov$url
    ))
  }
  lines <- c(
    lines,
    "Contains public sector information licensed under the Open Government Licence v3.0.",
    sprintf("Software: socialhousingR R package, version %s.",
            utils::packageVersion("socialhousingR"))
  )
  cli::cli_bullets(rlang::set_names(lines, rep("*", length(lines))))
  invisible(lines)
}
