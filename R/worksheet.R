#' Open the worksheet
#'
#' A case study that goes from loading a table to fixed effects and
#' multilevel models in about an hour. A research lead asks whether
#' councils that build more social rent homes have shorter waiting lists,
#' two analysts disagree, and each scenario tests one of their ideas, states
#' what the model assumes and ends with a task. The tests and packages
#' used are listed with references, and the answers are at the bottom.
#'
#' It is an 'R Markdown' file. Copy it somewhere, open it and run it a
#' part at a time, or knit it. It needs the 'dplyr', 'ggplot2', 'plm',
#' 'lmtest' and 'lme4' packages and an internet connection the first
#' time.
#'
#' @param dir A folder to copy the worksheet into. Left as `NULL`, nothing
#'   is copied and the path to the copy inside the package is returned.
#' @param overwrite `TRUE` replaces a copy already in `dir`.
#' @return The path to the worksheet, invisibly when it was copied.
#' @examples
#' # Where the worksheet is
#' sh_worksheet()
#'
#' # Copy it to a folder to work on
#' sh_worksheet(tempdir())
#' @export
sh_worksheet <- function(dir = NULL, overwrite = FALSE) {
  from <- system.file("worksheet", "worksheet.Rmd", package = "socialhousingR")
  if (!nzchar(from)) {
    cli::cli_abort("The worksheet was not found. Reinstalling the package should restore it.",
                   class = "socialhousingR_no_data")
  }
  if (is.null(dir)) return(from)
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir)) {
    cli::cli_abort("{.arg dir} must be a folder that exists.", class = "socialhousingR_bad_argument")
  }
  check_flag(overwrite, "overwrite")
  to <- file.path(dir, "socialhousingR-worksheet.Rmd")
  if (file.exists(to) && !overwrite) {
    cli::cli_abort(c("{.file {to}} is already there.",
                     "i" = "Use {.code overwrite = TRUE} to replace it. Any work in it will be lost."),
                   class = "socialhousingR_bad_argument")
  }
  file.copy(from, to, overwrite = TRUE)
  cli::cli_inform(c("v" = "Worksheet copied to {.file {to}}.", "i" = "Open it and run it a part at a time."))
  invisible(to)
}
