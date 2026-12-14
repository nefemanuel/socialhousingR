#' Load tables into your workspace to look through
#'
#' Reads some or all of the sources and puts each one in your workspace
#' as an ordinary table, so it appears in the Environment pane of
#' 'RStudio' and can be opened, sorted and filtered there. It is a quick
#' way to see what the package holds before deciding what you need.
#'
#' Nothing is loaded unless you ask: `sh_load()` with nothing in the
#' brackets lists the tables, `sh_load("all")` loads every one of them and
#' `sh_load(c("lahs", "sales"))` loads those two. A table that cannot be
#' read (no connection, say) is skipped and named in the console, and the
#' rest are still loaded.
#'
#' The first use downloads each file, as the readers do. Everything
#' together is about 60 MB on disk, and the full LAHS table has more than
#' 600 columns. For analysis, ask for the measures you need with the
#' readers themselves.
#'
#' @param tables Which tables: `"all"`, or any of the names listed by
#'   `sh_load()`. Leave empty to list them.
#' @param years Financial years to keep, by their starting year. `NULL`
#'   keeps every year.
#' @param geography Boundaries, as in [sh_lahs()]. Used for the tables by
#'   local authority that can be added up. Rents are averages and stay as
#'   published.
#' @param prefix Text put in front of each object's name, for example
#'   `"sh_"` to get `sh_lahs` and `sh_sales`.
#' @param view `TRUE` also opens each table in the data viewer.
#' @param envir Where the tables are put. The default is where the
#'   function is called from, which at the console is your workspace.
#' @return Invisibly, a tibble with a row for each table: its `name`, the
#'   `object` it was loaded as, `rows`, `columns` and the function that
#'   reads it. With no `tables`, the list of tables that can be loaded.
#' @seealso [sh_find()] to look for one measure; [sh_sources()] for the
#'   files behind the tables.
#' @examples
#' # What can be loaded
#' sh_load()
#'
#' # Two tables from the samples that ship with the package
#' old <- options(socialhousingR.use_samples = TRUE)
#' sh_load(c("lahs", "sales"))
#' head(sales)
#' options(old)
#' @examplesIf interactive()
#' # Everything, on today's boundaries
#' sh_load("all", geography = "latest")
#' @export
sh_load <- function(tables = NULL, years = NULL, geography = "as_published",
                    prefix = "", view = FALSE, envir = parent.frame()) {
  reg <- load_tables()
  listing <- tibble::tibble(name = names(reg),
                            holds = vapply(reg, function(r) r$holds, character(1)),
                            reads = vapply(reg, function(r) r$reads, character(1)))
  if (is.null(tables)) return(listing)
  if (!is.character(tables) || !length(tables) || anyNA(tables)) {
    cli::cli_abort(c("{.arg tables} must be {.val all} or names of tables.",
                     "i" = "{.code sh_load()} lists them."),
                   class = "socialhousingR_bad_argument")
  }
  tables <- tolower(trimws(tables))
  if (identical(tables, "all")) tables <- names(reg)
  bad <- setdiff(tables, names(reg))
  if (length(bad)) {
    cli::cli_abort(c("Unknown table{?s}: {.val {bad}}.",
                     "i" = "Choose from {.val {names(reg)}}, or {.val all}."),
                   class = "socialhousingR_bad_argument")
  }
  tables <- unique(tables)
  years <- check_years(years)
  check_flag(view, "view")
  if (!is.character(prefix) || length(prefix) != 1L || is.na(prefix) ||
      (nzchar(prefix) && make.names(prefix) != prefix)) {
    cli::cli_abort("{.arg prefix} must be text that can start a name, for example {.val sh_}.",
                   class = "socialhousingR_bad_argument")
  }
  if (!is.environment(envir)) {
    cli::cli_abort("{.arg envir} must be an environment.", class = "socialhousingR_bad_argument")
  }

  done <- list()
  failed <- character()
  for (t in tables) {
    got <- tryCatch(
      suppressWarnings(suppressMessages(reg[[t]]$read(years, geography))),
      error = function(e) e)
    if (inherits(got, "error")) {
      failed <- c(failed, stats::setNames(conditionMessage(got)[1], t))
      next
    }
    if (t == "rtb" && !"rtb_sales_q1" %in% names(got)) {
      cli::cli_inform(c("i" = "The quarterly Right to Buy tables could not be read, so {.field rtb} has the annual figures only."))
    }
    object <- paste0(prefix, t)
    assign(object, got, envir = envir)
    if (view && interactive()) utils::View(got, title = object)
    done[[t]] <- tibble::tibble(name = t, object = object, rows = nrow(got),
                                columns = ncol(got), reads = reg[[t]]$reads)
  }
  out <- if (length(done)) do.call(rbind, done) else
    tibble::tibble(name = character(), object = character(), rows = integer(),
                   columns = integer(), reads = character())
  if (nrow(out)) {
    cli::cli_inform(c(
      "v" = "Loaded {nrow(out)} table{?s}:",
      stats::setNames(sprintf("%s: %s rows, %s columns, from %s",
                              out$object, format(out$rows, big.mark = ",", trim = TRUE),
                              out$columns, out$reads), rep("*", nrow(out))),
      "i" = "Open one with {.code View({out$object[1]})}, or click it in the Environment pane."
    ))
  }
  if (length(failed)) {
    cli::cli_warn(c(
      "{length(failed)} table{?s} could not be read and {?was/were} left out: {.val {names(failed)}}.",
      stats::setNames(sprintf("%s: %s", names(failed), substr(failed, 1, 200)), rep("x", length(failed)))
    ))
  }
  invisible(out)
}

# The tables sh_load() knows, with how each is read in full.
load_tables <- function() {
  list(
    lahs = list(
      holds = "Local Authority Housing Statistics: every measure, by council and year",
      reads = "sh_lahs()",
      read = function(years, geography) sh_lahs(years = years, geography = geography)),
    finance = list(
      holds = "Council housing finance: every headline measure, for every authority and year",
      reads = "sh_housing_finance()",
      read = function(years, geography) {
        every <- sh_housing_finance()[[1]]
        sh_housing_finance(every, authorities = "all", years = years, geography = geography)
      }),
    sales = list(
      holds = "Sales and demolitions of social housing by scheme",
      reads = "sh_sales()",
      read = function(years, geography) sh_sales(type = c("sale", "demolition"), years = years, geography = geography)),
    supply = list(
      holds = "New affordable homes started and completed, by tenure and landlord",
      reads = "sh_supply()",
      read = function(years, geography) sh_supply(activity = c("completions", "starts"),
                                                  by = c("tenure", "landlord"),
                                                  years = years, geography = geography)),
    rtb = list(
      holds = "Right to Buy by council and year: annual figures with the quarters beside them",
      reads = "sh_rtb()",
      read = function(years, geography) sh_rtb(years = years, geography = geography)),
    rsh = list(
      holds = "Regulator of Social Housing: housing association stock and rents by area",
      reads = "sh_rsh()",
      read = function(years, geography) sh_rsh(sh_rsh()$name, years = years, geography = geography)),
    ha_homes = list(
      holds = "Housing association homes by area (live table 115)",
      reads = "sh_ha_homes()",
      read = function(years, geography) sh_ha_homes(years = years, geography = geography)),
    hbt = list(
      holds = "Homes by tenure, England (live table 104)",
      reads = "sh_hbt()",
      read = function(years, geography) sh_hbt(years = years)),
    rents = list(
      holds = "Average weekly rents, council and housing association (live tables 702 and 704)",
      reads = "sh_rents()",
      read = function(years, geography) sh_rents(years = years)),
    core = list(
      holds = "CORE: new social lettings in England by letting type (table 1a)",
      reads = "sh_core(\"1a\")",
      read = function(years, geography) {
        x <- sh_core("1a")
        if (!is.null(years) && "year_start" %in% names(x)) x <- x[x$year_start %in% years, , drop = FALSE]
        x
      })
  )
}
