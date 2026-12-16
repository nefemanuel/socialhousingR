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
#' Every table has the same shape: a row for each place and period, and
#' a column for each variable. The year is in `year`, `year_start` and
#' `year_end`, never spread across columns. Years are financial years,
#' April to March: `year` is the label, such as `"2012-13"`, and
#' `year_start` is the year it begins in as a number, so 2012 means
#' 2012-13. Wherever a function takes years as numbers, such as
#' `years = 2010:2024`, the same holds. The readers for supply, sales,
#' finance and the live tables give one figure to a row, with what it is
#' in other columns, and `sh_load()` turns those into columns:
#'
#' * `finance` has a column for each measure, such as `ta_gross`. It
#'   covers the bodies that spend on housing: every housing authority,
#'   and the county councils, combined authorities and Greater London
#'   Authority that have reported housing spending. Police, fire,
#'   national park and waste bodies file the same returns with nothing
#'   under housing and are left out, as is a county or combined authority
#'   that has never reported any. `sh_housing_finance(authorities =
#'   "all")` has them all.
#' * `supply` has a column for each activity, landlord and tenure, such as
#'   `completions_la_social_rent`. Landlords are `la`, `ha`,
#'   `non_registered` and `unknown`. The published file lists only what
#'   was built, so every council and year has a row and a missing figure
#'   is 0.
#' * `sales` has a column for each landlord and scheme, such as
#'   `la_rtb_sales` and `ha_demolitions`.
#' * `rents` has `council_rent` and `ha_rent`, `ha_homes` has `ha_homes`,
#'   and `hbt` has a column for each tenure and one row a year. (For
#'   1970-71, 1980-81 and 1990-91 the source has a December figure and a
#'   census figure the next April; the later one is kept.)
#'
#' Tables by local authority have a `region` column after `la_name`, so
#' they can be grouped or filtered by region. A county council or a
#' combined authority has the region of its districts, and so do county
#' councils and districts that no longer exist.
#'
#' `finance` also has a `class` column saying what kind of authority each
#' row is: `"London Borough"`, `"Metropolitan District"`, `"Shire
#' District"`, `"Unitary Authority"`, `"Shire County"`, `"Combined
#' Authority"` or `"Greater London Authority"`. County councils are named
#' as such, for example "Somerset County Council", so that they are not
#' taken for the unitary council of the same name.
#'
#' [sh_notes()] on a loaded table says what each column is. Flags and the
#' published wording of each figure stay with the readers.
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
    if (all(c("la_code", "la_name") %in% names(got))) {
      got$la_name <- finance_names(got$la_code, got$la_name)
    }
    got <- load_region(got)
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
      holds = "Council housing finance: a column for each headline measure, by council and year",
      reads = "sh_housing_finance()",
      read = function(years, geography) {
        every <- sh_housing_finance()[[1]]
        x <- sh_housing_finance(every, authorities = "all", years = years, geography = geography)
        notes <- attr(x, "sh_notes")
        # One 2015-16 return gives North Yorkshire county the code
        # E10000022, which no authority has; its own code is E10000023.
        x$la_code[!is.na(x$la_code) & x$la_code == "E10000022"] <- "E10000023"
        out <- load_wide(finance_spenders(x), x$measure[finance_spenders(x, rows = TRUE)], notes)
        finance_class(out)
      }),
    sales = list(
      holds = "Sales and demolitions of social housing, a column for each landlord and scheme",
      reads = "sh_sales()",
      read = function(years, geography) {
        x <- sh_sales(type = c("sale", "demolition"), years = years, geography = geography)
        who <- c(local_authority = "la", housing_association = "ha")[x$landlord]
        what <- c("Right to Buy" = "rtb_sales", "LCHO sales" = "lcho_sales", "Other Sales" = "other_sales",
                  "Other Sales to sitting tenants" = "sitting_tenant_sales",
                  "Demolition" = "demolitions")[x$disposal_scheme]
        col <- ifelse(is.na(who) | is.na(what), NA_character_, paste(who, what, sep = "_"))
        owner <- c(local_authority = "council", housing_association = "housing association")[x$landlord]
        meaning <- ifelse(x$disposal_type == "demolition",
                          paste0("Social homes demolished, ", owner, "."),
                          paste0("Social homes sold, ", owner, ": ", x$disposal_scheme, "."))
        load_wide(x, col, load_notes(col, meaning))
      }),
    supply = list(
      holds = "New affordable homes started and completed, a column for each landlord and tenure",
      reads = "sh_supply()",
      read = function(years, geography) {
        x <- sh_supply(activity = c("completions", "starts"), by = c("tenure", "landlord"),
                       years = years, geography = geography)
        who <- c(local_authority = "la", housing_association = "ha",
                 non_registered = "non_registered", unknown = "unknown")[x$landlord]
        col <- paste(x$activity, who, load_slug(x$tenure), sep = "_")
        col[is.na(who) | is.na(x$tenure)] <- NA_character_
        owner <- c(local_authority = "council", housing_association = "housing association",
                   non_registered = "non-registered provider", unknown = "landlord not known")[x$landlord]
        meaning <- paste0("Affordable homes ", ifelse(x$activity == "starts", "started", "completed"),
                          ": ", x$tenure, ", ", owner, ".")
        # The file lists only what was built, so a missing figure is none,
        # and a council that built nothing in a year still gets its row.
        out <- load_wide(x, col, load_notes(col, meaning), fill = 0)
        every <- sh_supply(by = "none", years = years, geography = geography, complete = TRUE)
        load_rows(out, every)
      }),
    rtb = list(
      holds = "Right to Buy by council and year: annual figures with the quarters beside them",
      reads = "sh_rtb()",
      read = function(years, geography) {
        x <- sh_rtb(years = years, geography = geography)
        # LAHS begins in 1978-79 and Right to Buy in 1980-81, so the first
        # two years have no figure and are left out.
        figures <- grep("^rtb_", names(x), value = TRUE)
        keep <- rowSums(!is.na(as.data.frame(x)[figures])) > 0L
        at <- attributes(x)[c("sh_source", "sh_notes", "class")]
        x <- x[keep, , drop = FALSE]
        for (a in names(at)) if (!is.null(at[[a]])) attr(x, a) <- at[[a]]
        x
      }),
    rsh = list(
      holds = "Regulator of Social Housing: housing association stock and rents by area",
      reads = "sh_rsh()",
      read = function(years, geography) sh_rsh(sh_rsh()$name, years = years, geography = geography)),
    ha_homes = list(
      holds = "Housing association homes by area (live table 115)",
      reads = "sh_ha_homes()",
      read = function(years, geography) {
        x <- sh_ha_homes(years = years, geography = geography)
        load_wide(x, rep("ha_homes", nrow(x)),
                  load_notes("ha_homes", "Housing association homes at 1 April."))
      }),
    hbt = list(
      holds = "Homes by tenure, England (live table 104)",
      reads = "sh_hbt()",
      read = function(years, geography) {
        x <- sh_hbt(years = years)
        # Three years have a December figure and a census one the next
        # April. One row a year: the later of the two.
        x <- x[order(x$measure, x$year_start, x$period_end), , drop = FALSE]
        x <- x[!duplicated(x[c("measure", "year_start")], fromLast = TRUE), , drop = FALSE]
        meaning <- paste0("Dwellings by tenure: ", gsub("_", " ", x$measure), ".")
        load_wide(x, x$measure, load_notes(x$measure, meaning))
      }),
    rents = list(
      holds = "Average weekly rents, council and housing association (live tables 702 and 704)",
      reads = "sh_rents()",
      read = function(years, geography) {
        x <- sh_rents(years = years)
        # A rent of nought is a blank in the table, not a rent: the Isles of
        # Scilly carry one under their present code for years before 2009.
        x <- x[is.na(x$value) | x$value != 0, , drop = FALSE]
        # Where a council is listed twice in a year, under its old code and
        # its new one, keep the code it had that year.
        lk <- sh_extdata("la_lookup.csv")
        at <- match(x$la_code, lk$la_code)
        in_life <- is.na(at) | (x$year_start >= lk$first_year[at] & x$year_start <= lk$last_year[at])
        key <- paste(x$la_name, x$year_start, x$landlord)
        x <- x[in_life | !key %in% key[in_life], , drop = FALSE]
        col <- c(local_authority = "council_rent", housing_association = "ha_rent")[x$landlord]
        meaning <- c(council_rent = "Average weekly rent, council homes, in pounds per week.",
                     ha_rent = "Average weekly rent, housing association homes, in pounds per week.")[col]
        load_wide(x, unname(col), load_notes(unname(col), unname(meaning)))
      }),
    core = list(
      holds = "CORE: new social lettings in England by letting type (table 1a)",
      reads = "sh_core(\"1a\")",
      read = function(years, geography) {
        x <- sh_core("1a")
        if (!is.null(years) && "year_start" %in% names(x)) x <- x[x$year_start %in% years, , drop = FALSE]
        # The published table has a notes column with nothing in it.
        if ("notes" %in% names(x) && all(is.na(x$notes))) x$notes <- NULL
        x
      })
  )
}

# The bodies that spend on housing. Police, fire, national park and waste
# bodies file the same returns with nothing under housing and are left
# out. So is a county council or combined authority that has never
# reported a housing figure other than nought. Housing authorities
# (districts, unitaries, metropolitan districts and London boroughs) are
# always kept.
finance_spenders <- function(x, rows = FALSE) {
  code <- x$la_code
  coded <- !is.na(code) & grepl("^E[0-9]{8}$", code)
  housing <- coded & grepl("^E0[6-9]", code)
  other <- coded & grepl("^E(10|12|47)", code)
  spent <- unique(code[other & !is.na(x$value) & x$value != 0])
  keep <- housing | (other & code %in% spent)
  if (rows) keep else x[keep, , drop = FALSE]
}

# The kind of authority each row of the finance table is, in a `class`
# column after the name, as the outturn files give one. It is read from
# the code, since the files spell the classes more than one way. A county
# council is named as one, so that it is not taken for the unitary council
# of the same name that replaced it.
finance_class <- function(x) {
  kinds <- c(E06 = "Unitary Authority", E07 = "Shire District", E08 = "Metropolitan District",
             E09 = "London Borough", E10 = "Shire County", E12 = "Greater London Authority",
             E47 = "Combined Authority")
  class <- unname(kinds[substr(x$la_code, 1, 3)])
  county <- !is.na(class) & class == "Shire County" & !grepl("County Council$", x$la_name)
  x$la_name[county] <- paste(x$la_name[county], "County Council")
  keep <- attributes(x)[c("sh_source", "sh_notes", "class")]
  out <- as.data.frame(x, stringsAsFactors = FALSE)
  at <- match("la_name", names(out))
  out <- tibble::as_tibble(cbind(out[seq_len(at)], class = class, out[-seq_len(at)],
                                 stringsAsFactors = FALSE))
  attr(out, "sh_source") <- keep$sh_source
  attr(out, "sh_notes") <- keep$sh_notes
  class(out) <- keep$class
  out
}

# "Social Rent" -> "social_rent", for a column name.
load_slug <- function(x) gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(x)))

# What each column of a wide table is, as sh_notes() reports it.
load_notes <- function(name, meaning) {
  keep <- !is.na(name) & !duplicated(name)
  out <- data.frame(name = name[keep], code = NA_character_, meaning = meaning[keep],
                    stringsAsFactors = FALSE)
  out[order(out$name), , drop = FALSE]
}

# Turn a table with one figure to a row into one with a column for each
# variable, like the LAHS table: a row for each place and period, and
# `col` naming the column each figure goes to. Figures that share a place,
# period and column are added together. `fill` is what an absent figure
# becomes.
load_wide <- function(x, col, notes, fill = NA_real_) {
  src <- attr(x, "sh_source")
  ids <- intersect(c("nation", "la_code", "la_name", "year", "year_start", "year_end",
                     "period_start", "period_end", "frequency"), names(x))
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  ok <- !is.na(col)
  x <- x[ok, , drop = FALSE]; col <- col[ok]
  # One name to a code, or two spellings of a council would make two rows.
  if (all(c("la_code", "la_name") %in% names(x))) x$la_name <- finance_names(x$la_code, x$la_name)
  key <- do.call(paste, c(lapply(x[ids], function(v) ifelse(is.na(v), "", as.character(v))), sep = "\r"))
  first <- !duplicated(key)
  out <- x[first, ids, drop = FALSE]
  k <- key[first]
  cell <- paste(key, col, sep = "\n")
  total <- rowsum(ifelse(is.na(x$value), 0, x$value), cell)
  seen <- rowsum(as.integer(!is.na(x$value)), cell)
  total[seen == 0L] <- NA_real_
  cols <- notes$name[notes$name %in% col]
  for (cc in cols) {
    at <- match(paste(k, cc, sep = "\n"), rownames(total))
    v <- total[at, 1]
    v[is.na(at)] <- fill
    out[[cc]] <- unname(v)
  }
  # A place and period with no figure at all, such as a council after it
  # was abolished, is left out.
  if (is.na(fill)) out <- out[rowSums(!is.na(out[cols])) > 0L, , drop = FALSE]
  ord <- order(out$la_name, if ("period_start" %in% names(out)) out$period_start else out$year_start)
  out <- tibble::as_tibble(out[ord, , drop = FALSE])
  attr(out, "sh_source") <- src
  if (!inherits(out, "sh_tbl")) class(out) <- c("sh_tbl", class(out))
  set_notes(out, notes[notes$name %in% cols, , drop = FALSE])
}

# Add a row of zeros for each place and year in `every` that `wide` lacks.
load_rows <- function(wide, every) {
  ids <- intersect(c("nation", "la_code", "la_name", "year", "year_start", "year_end",
                     "period_start", "period_end", "frequency"), names(wide))
  # Matched on the code where there is one, since names are spelled
  # more than one way.
  key <- function(d) paste(ifelse(is.na(d$la_code), d$la_name, d$la_code), d$year_start, sep = "\r")
  add <- as.data.frame(every, stringsAsFactors = FALSE)
  add$la_name <- finance_names(add$la_code, add$la_name)
  add <- add[!key(add) %in% key(wide) & !duplicated(key(add)), ids, drop = FALSE]
  if (!nrow(add)) return(wide)
  keep <- attributes(wide)[c("sh_source", "sh_notes", "class")]
  for (cc in setdiff(names(wide), ids)) add[[cc]] <- 0
  out <- rbind(as.data.frame(wide, stringsAsFactors = FALSE), add[names(wide)])
  out <- tibble::as_tibble(out[order(out$la_name, out$year_start), , drop = FALSE])
  attr(out, "sh_source") <- keep$sh_source
  attr(out, "sh_notes") <- keep$sh_notes
  class(out) <- keep$class
  out
}

# Put each authority's region in a `region` column after its name. Tables
# for England as a whole, and areas that sit in no one region, have none.
load_region <- function(x) {
  if (!all(c("la_code", "la_name") %in% names(x)) || "region" %in% names(x)) return(x)
  lk <- sh_extdata("la_lookup.csv")
  reg <- unique(lk[c("region_code", "region_name")])
  region <- reg$region_name[match(region_of(x$la_code), reg$region_code)]
  # A county council takes the region of its districts, and the Greater
  # London Authority has the code of the London region itself.
  by_county <- lk$region_name[match(x$la_code, lk$county_code)]
  region <- ifelse(is.na(region), by_county, region)
  region <- ifelse(is.na(region), reg$region_name[match(x$la_code, reg$region_code)], region)
  region <- ifelse(is.na(region), unname(region_others()[x$la_code]), region)
  if (all(is.na(region))) return(x)
  keep <- attributes(x)[c("sh_source", "sh_notes", "class")]
  out <- as.data.frame(x, stringsAsFactors = FALSE)
  at <- match("la_name", names(out))
  out <- cbind(out[seq_len(at)], region = region, out[-seq_len(at)], stringsAsFactors = FALSE)
  out <- tibble::as_tibble(out)
  attr(out, "sh_source") <- keep$sh_source
  attr(out, "sh_notes") <- keep$sh_notes
  class(out) <- keep$class
  out
}

# Regions of bodies the lookup does not hold: county councils that have
# been abolished, combined authorities, and districts abolished in the
# 1990s that the supply file gives under codes of its own.
region_others <- function() {
  c(E10000002 = "South East", E10000006 = "North West", E10000009 = "South West",
    E10000023 = "Yorkshire and The Humber", E10000027 = "South West",
    E47000001 = "North West", E47000002 = "Yorkshire and The Humber",
    E47000004 = "North West", E47000006 = "North East", E47000007 = "West Midlands",
    E47000008 = "East of England", E47000009 = "South West",
    E47000012 = "Yorkshire and The Humber", E47000013 = "East Midlands",
    E47000015 = "South West", E47000016 = "Yorkshire and The Humber",
    E07AHS255 = "South East", E07AHS258 = "South East", E07AHS265 = "South East",
    E07AHS268 = "South East", E07AHS292 = "South East", E07AHS293 = "South East",
    E07AHS435 = "South West", E07AHS437 = "South West", E07AHS438 = "South West",
    E07AHS439 = "South West", E07AHS440 = "South West", E07AHS502 = "West Midlands",
    E07AHS503 = "West Midlands", E07AHS506 = "West Midlands",
    E07AHS568 = "Yorkshire and The Humber", E07AHS569 = "Yorkshire and The Humber",
    E07AHS570 = "Yorkshire and The Humber", E07AHS571 = "Yorkshire and The Humber",
    E07AHS572 = "Yorkshire and The Humber", E07AHS573 = "Yorkshire and The Humber",
    E07AHS575 = "Yorkshire and The Humber", E07AHS576 = "Yorkshire and The Humber")
}
