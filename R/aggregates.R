#' Totals and rates this package works out for you
#'
#' The publishers give several hundred separate figures, and some useful
#' ones have to be put together: a total the return stopped asking for
#' when it split a question in two, a count added across kinds of owner,
#' or a rate such as the share of council homes standing empty.
#' `sh_aggregates()` lists the ones this package calculates and says
#' exactly how each is made. Ask for them by name in [sh_lahs()], like
#' any other measure.
#'
#' @section How they are calculated:
#' Each aggregate is a sum, difference or ratio of published variables,
#' given in `calculation` with the publisher's codes. Where the return
#' changed, the calculation changes with it and each period is listed.
#' The result is missing for an authority and year when any of the
#' figures it needs is missing, and a rate is missing when the figure it
#' is divided by is zero. Nothing is estimated or filled in. With
#' `geography = "latest"` the parts are added into current districts
#' first and the calculation is done afterwards, so rates are correct for
#' merged authorities.
#'
#' Totals that the publisher already gives, such as all vacant council
#' homes (`vacant_council_total`) or all sales (`total_sales`), are not
#' repeated here: use the published figure.
#'
#' @param search Optional words to look for in the names and descriptions.
#'
#' @return A tibble with one row per aggregate: `name`, `label` (what it
#'   is), `unit`, `start_year`, `end_year`, `calculation` (the formula,
#'   with the years each version applies to) and `method` (why it is done
#'   that way).
#' @seealso [sh_notes()], which gives the same explanation for the
#'   aggregates in a table you already have.
#' @examples
#' # What can the package work out, and how?
#' sh_aggregates()
#' sh_aggregates("vacant")[, c("name", "start_year", "calculation")]
#' @examplesIf interactive()
#' # 1. Empty council homes in England rose from 25,226 at 31 March 2015 to
#' # 33,368 at 31 March 2025.
#' empty <- sh_lahs(c("vacant_council_total", "vacancy_rate"))
#' aggregate(vacant_council_total ~ year, empty[empty$year_start %in% c(2014, 2024), ], sum)
#'
#' # 2. The series on homes unavailable for letting was split in two in 2022-23.
#' # The aggregate carries it across the break; the columns show it adds up.
#' u <- sh_lahs(c("vacant_unavailable_all", "e2db", "e2dd", "e2de"), years = 2020:2023)
#' sh_areas(u, la = "Southwark")[, c("year", "vacant_unavailable_all", "e2db", "e2dd", "e2de")]
#'
#' # How a figure was worked out travels with the table
#' sh_notes(u)$note[1]
#' @export
sh_aggregates <- function(search = NULL) {
  spec <- aggregate_spec()
  one <- !duplicated(spec$name)
  out <- tibble::tibble(
    name = spec$name[one],
    label = spec$label[one],
    unit = spec$unit[one],
    start_year = as.integer(tapply(spec$from_year, spec$name, min)[spec$name[one]]),
    end_year = as.integer(tapply(spec$to_year, spec$name, function(x) if (anyNA(x)) NA else max(x))[spec$name[one]]),
    calculation = vapply(spec$name[one], aggregate_calculation, character(1), spec = spec),
    method = spec$method[one]
  )
  if (!is.null(search)) {
    if (!is.character(search) || anyNA(search)) {
      cli::cli_abort("{.arg search} must be one or more words to look for.",
                     class = "socialhousingR_bad_argument")
    }
    words <- unlist(strsplit(tolower(paste(search, collapse = " ")), "[\\s_]+", perl = TRUE))
    hay <- gsub("_", " ", tolower(paste(out$name, out$label, out$method)), fixed = TRUE)
    keep <- rep(TRUE, nrow(out))
    for (w in words[nzchar(words)]) keep <- keep & grepl(w, hay, fixed = TRUE)
    out <- out[keep, , drop = FALSE]
  }
  out
}

# Internals ----------------------------------------------------------------

aggregate_spec <- function(source = "lahs") {
  spec <- sh_extdata("aggregates.csv")
  spec <- spec[spec$source == source, , drop = FALSE]
  spec$from_year <- as.integer(spec$from_year)
  spec$to_year <- as.integer(spec$to_year)
  spec
}

# "2022-23 onwards: e2dd + e2de; 1985-86 to 2021-22: e2db"
aggregate_calculation <- function(name, spec) {
  s <- spec[spec$name == name, , drop = FALSE]
  if (nrow(s) == 1L) return(s$formula)
  s <- s[order(s$from_year), , drop = FALSE]
  when <- ifelse(is.na(s$to_year), paste(fy_label(s$from_year), "onwards"),
                 paste(fy_label(s$from_year), "to", fy_label(s$to_year)))
  paste(paste0(when, ": ", s$formula), collapse = "; ")
}

aggregate_codes <- function(formula) {
  unique(unlist(lapply(formula, function(f) all.vars(parse(text = f)[[1]]))))
}

is_aggregate <- function(measures, source = "lahs") {
  if (is.null(measures)) return(logical())
  tolower(measures) %in% unique(aggregate_spec(source)$name)
}

# Work out each requested aggregate from a table of its parts (one column
# per publisher code). Missing parts, and division by zero, give NA.
aggregate_values <- function(parts, year, names, spec) {
  env <- lapply(parts, function(x) suppressWarnings(as.numeric(x)))
  names(env) <- tolower(names(env))
  out <- lapply(names, function(nm) {
    s <- spec[spec$name == nm, , drop = FALSE]
    value <- rep(NA_real_, length(year))
    for (i in seq_len(nrow(s))) {
      rows <- !is.na(year) & year >= s$from_year[i] & (is.na(s$to_year[i]) | year <= s$to_year[i])
      if (!any(rows)) next
      v <- eval(parse(text = s$formula[i])[[1]], lapply(env, function(x) x[rows]), baseenv())
      v[!is.finite(v)] <- NA_real_
      value[rows] <- v
    }
    value
  })
  stats::setNames(out, names)
}

aggregate_notes <- function(names, spec) {
  one <- spec[match(names, spec$name), , drop = FALSE]
  calc <- vapply(names, aggregate_calculation, character(1), spec = spec)
  data.frame(
    name = names,
    code = NA_character_,
    meaning = paste0(one$label, ". Calculated by socialhousingR: ", calc, ". ", one$method),
    parts = vapply(names, function(nm) {
      paste(aggregate_codes(spec$formula[spec$name == nm]), collapse = ", ")
    }, character(1)),
    stringsAsFactors = FALSE
  )
}

# sh_lahs() when some of the measures asked for are aggregates: read the
# parts by code, work the aggregates out, and return them next to any
# published measures that were asked for, in the order asked.
lahs_with_aggregates <- function(measures, years, geography, format, drop, names, file, refresh) {
  # The boundaries were announced once by sh_lahs(); do not repeat it.
  rlang::local_options(socialhousingR.quiet_geography = TRUE)
  spec <- aggregate_spec("lahs")
  agg <- is_aggregate(measures)
  agg_names <- tolower(measures[agg])
  plain <- measures[!agg]
  plain_codes <- resolve_names(plain, "lahs")
  need <- aggregate_codes(spec$formula[spec$name %in% agg_names])
  # The second count of vacant homes, read only to compare with the first.
  extra <- if ("vacancy_rate" %in% agg_names && (is.null(years) || any(years >= 1985))) "e2dc" else character()

  base <- sh_lahs(unique(c(plain_codes, need, extra)), years = years, geography = geography,
                  format = "wide", names = "code", file = file, refresh = refresh)
  key <- stats::setNames(names(base), tolower(names(base)))
  values <- aggregate_values(base[key[tolower(need)]], base$year_start, agg_names, spec)
  # A calculated measure asked for in years before its parts were
  # collected is empty there: say when it starts.
  starts <- vapply(agg_names, function(nm) min(spec$from_year[spec$name == nm]), numeric(1))
  early <- starts > min(base$year_start)
  if (!is.null(years) && any(early)) {
    cli::cli_inform(c("!" = paste0("{.val ", agg_names[early], "} starts in ", fy_label(starts[early]),
                                   ", so it is {.code NA} before then.")))
  }
  plain_as <- measure_names(names, unname(key[tolower(plain_codes)]), plain, "lahs")

  id_cols <- c("nation", "la_code", "la_name", "year", "year_start", "year_end", "period_start",
               "period_end", "frequency", "status")
  notes <- aggregate_notes(agg_names, spec)
  if (length(plain)) {
    pn <- measure_notes(plain_as, unname(key[tolower(plain_codes)]), "lahs")
    pn$parts <- NA_character_
    notes <- rbind(pn, notes)
  }

  if (format == "wide") {
    cols <- vector("list", length(measures))
    cols[agg] <- values
    cols[!agg] <- lapply(unname(key[tolower(plain_codes)]), function(k) base[[k]])
    names(cols) <- ifelse(agg, tolower(measures), NA)
    names(cols)[!agg] <- plain_as
    out <- tibble::as_tibble(c(as.list(base[id_cols]), cols))
  } else {
    covered <- function(nm) {
      s <- spec[spec$name == nm, , drop = FALSE]
      base$year_start >= min(s$from_year) & (anyNA(s$to_year) | base$year_start <= suppressWarnings(max(s$to_year, na.rm = TRUE)))
    }
    pieces <- lapply(agg_names, function(nm) {
      keep <- covered(nm) & (drop != "missing" | !is.na(values[[nm]]))
      tibble::as_tibble(c(as.list(base[keep, id_cols]), list(
        measure = rep(nm, sum(keep)), code = rep(NA_character_, sum(keep)),
        landlord = rep(spec$landlord[match(nm, spec$name)], sum(keep)),
        value = values[[nm]][keep], raw = rep(NA_character_, sum(keep)),
        flag = rep("[calculated]", sum(keep)))))
    })
    if (length(plain)) {
      pieces <- c(list(sh_lahs(plain, years = years, geography = geography, format = "long",
                               drop = drop, names = names, file = file, refresh = refresh)), pieces)
    }
    out <- do.call(rbind, pieces)
  }
  attributes(out)[c("sh_source")] <- attributes(base)["sh_source"]
  out <- set_notes(out, notes)
  if (!inherits(out, "sh_tbl")) class(out) <- c("sh_tbl", class(out))
  if (format == "wide") {
    attr(out, "sh_checks") <- checks_at_read(base, values, agg_names)
    doubt <- sh_checks(out)
    impossible <- sum(doubt$problem == "outside 0 to 100 per cent")
    if (nrow(doubt)) {
      cli::cli_inform(c(
        "!" = if (impossible) "{impossible} rate{?s} in this result {?is/are} above 100 per cent, which cannot be right.",
        "i" = "{nrow(doubt)} figure{?s} {?is/are} doubtful in all (very small bases, or two counts that disagree). They are as published.",
        " " = "{.code sh_checks()} on the result lists them."
      ))
    }
  }
  cli::cli_inform(c(
    "i" = "{.val {agg_names}} {?is/are} calculated by this package from published figures.",
    " " = "{.code sh_notes()} on the result, or {.code sh_aggregates()}, says how."
  ), .frequency = "regularly", .frequency_id = "socialhousingR_aggregates")
  out
}
