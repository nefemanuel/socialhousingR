# Which boundaries a table is put on --------------------------------------

# Local authorities have been merged several times. `geography` says which
# set of boundaries a table should use: the ones each figure was published
# on, or the ones in place in a given year.
#
# Returns list(mode, year, regroup):
#   mode "as_published": leave every row with the authority that reported.
#   mode "current":      the latest boundaries held (done by each reader,
#                        using the mapping the publisher supplies).
#   regroup TRUE:        an earlier year; done by regroup_areas().
check_geography <- function(geography, call = rlang::caller_env()) {
  say <- if (isTRUE(getOption("socialhousingR.quiet_geography"))) function(...) invisible() else cli::cli_inform
  if (is.null(geography) || identical(geography, "as_published")) {
    return(list(mode = "as_published", year_start = NA_integer_, regroup = FALSE))
  }
  lk <- sh_extdata("la_lookup.csv")
  first <- as.integer(lk$first_year)
  latest <- max(as.integer(lk$last_year))
  changes <- sort(unique(first))               # years a new set of boundaries began
  bad <- function() {
    cli::cli_abort(c(
      "{.arg geography} must be {.val as_published}, {.val latest}, or a year such as {.code 2015} or {.val 2015-16}.",
      "i" = "A year puts every figure on the local authority boundaries in place that year."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  if (length(geography) != 1L || is.na(geography)) bad()
  if (is.character(geography) && tolower(geography) %in% c("current", "latest")) {
    return(list(mode = "current", year_start = latest, regroup = FALSE))
  }
  year <- tryCatch(check_years(geography), error = function(e) NULL)
  if (is.null(year) || length(year) != 1L) bad()
  if (year < min(changes)) {
    cli::cli_abort(c(
      "The package holds boundaries from {fy_label(min(changes))} onwards.",
      "x" = "{.arg geography} was {.val {geography}}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  set_start <- max(changes[changes <= min(year, latest)])
  later <- changes[changes > set_start]
  set_end <- if (length(later)) min(later) - 1L else latest
  span <- if (set_start == set_end) fy_label(set_start) else
    paste(fy_label(set_start), "to", fy_label(set_end))
  if (year > latest) {
    say(c(
      "i" = "Boundaries for {fy_label(year)} are not held yet. Using the latest: those of {span}."
    ))
    return(list(mode = "current", year_start = latest, regroup = FALSE))
  }
  say(c("i" = "Using the local authority boundaries of {fy_label(year)} (the set in place {span})."))
  if (set_end == latest) return(list(mode = "current", year_start = latest, regroup = FALSE))
  list(mode = "as_published", year_start = year, regroup = TRUE)
}

# Run the calling function again with figures as published, then put the
# result on the boundaries of the chosen year.
regroup_call <- function(geo) {
  cl <- match.call(sys.function(sys.parent()), sys.call(sys.parent()), envir = parent.frame(2L))
  cl$geography <- "as_published"
  out <- eval(cl, parent.frame(2L))
  regroup_areas(out, geo$year_start)
}

# For every area code, the code and name it had on the boundaries of
# `year`. An authority that ended before that year is followed forward
# through `next_code`, one merger at a time, until it reaches the
# authority in place that year: Taunton Deane (to 2018-19) goes to
# Somerset West and Taunton for 2019 to 2022 and to Somerset from 2023.
# `later` marks authorities created after that year, which cannot be
# split back.
boundary_map <- function(year) {
  lk <- sh_extdata("la_lookup.csv")
  f <- as.integer(lk$first_year)
  l <- as.integer(lk$last_year)
  valid <- f <= year & l >= year
  to <- ifelse(valid, lk$la_code, NA_character_)
  at <- seq_len(nrow(lk))
  walking <- !valid & l < year
  for (step in seq_len(10L)) {
    if (!any(walking)) break
    at[walking] <- match(lk$next_code[at[walking]], lk$la_code)
    lost <- walking & is.na(at)
    arrived <- walking & !lost & valid[at]
    to[arrived] <- lk$la_code[at[arrived]]
    walking <- walking & !lost & !arrived & l[at] < year
  }
  data.frame(la_code = lk$la_code, to_code = to,
             to_name = lk$la_name[match(to, lk$la_code)],
             later = !valid & f > year, stringsAsFactors = FALSE)
}

# Add rows together into the authorities of `year`. Counts and money are
# added; a total is missing when any part is missing. Text answers are
# kept only when there is one part.
regroup_areas <- function(out, year) {
  keep_attr <- attributes(out)[c("sh_source", "sh_notes", "title")]
  cls <- class(out)
  map <- boundary_map(year)
  m <- match(out$la_code, map$la_code)
  new_code <- ifelse(is.na(m) | is.na(map$to_code[m]), out$la_code, map$to_code[m])
  new_name <- ifelse(is.na(m) | is.na(map$to_name[m]), out$la_name, map$to_name[m])
  later <- !is.na(m) & map$later[m]
  if (any(later)) {
    nm <- unique(out$la_name[later])
    cli::cli_inform(c(
      "!" = "{length(nm)} authorit{?y was/ies were} created after {fy_label(year)} and cannot be split back{if (length(nm) > 4) ', among them' else ':'} {.val {utils::head(nm, 4)}}.",
      "i" = "Their rows are left as published. Use {.code geography = \"latest\"} for areas that match across every year."
    ))
  }
  d <- as.data.frame(out, stringsAsFactors = FALSE)
  d$la_code <- new_code
  d$la_name <- new_name
  long <- "value" %in% names(d)
  never_key <- c("la_name", "status", "raw", "flag", "value", "value_real", "per_person",
                 "source_file", "county_name", "region_name")
  is_text <- vapply(d, function(x) is.character(x) || is.factor(x) || inherits(x, "Date"), logical(1))
  key_cols <- if (long) setdiff(names(d)[is_text | names(d) %in% c("year_start", "year_end", "quarter")], never_key) else
    intersect(c("la_code", "year_start", "year", "year_end", "period_start", "period_end", "frequency",
                "nation", "quarter"), names(d))
  key <- do.call(paste, c(lapply(d[key_cols], function(x) ifelse(is.na(x), "", as.character(x))), sep = "\r"))
  if (!anyDuplicated(key)) {
    res <- d
  } else {
    f <- factor(key, levels = unique(key))
    n <- as.integer(table(f))
    res <- d[match(levels(f), key), , drop = FALSE]
    merged <- n > 1L
    # Counts and money are added. Averages and rates cannot be: where
    # authorities were merged they are left empty and flagged.
    notes <- keep_attr$sh_notes
    code_of <- function(nm) {
      if (is.null(notes) || !all(c("name", "code") %in% names(notes))) return(rep(NA_character_, length(nm)))
      notes$code[match(nm, notes$name)]
    }
    addable <- function(nm, unit = NULL, code = NULL) {
      ok <- is_additive(nm, unit)
      has <- !is.null(code) & !is.na(code) & nzchar(code)
      if (any(has)) ok[has] <- ok[has] & is_additive(code[has])
      ok
    }
    row_ok <- rep(TRUE, nrow(res))
    if (long) {
      m1 <- if ("measure" %in% names(res)) as.character(res$measure) else rep("value", nrow(res))
      u1 <- if ("unit" %in% names(res)) as.character(res$unit) else NULL
      c1 <- if ("code" %in% names(res)) as.character(res$code) else NULL
      row_ok <- addable(m1, u1, c1)
    }
    left <- character()
    for (col in setdiff(names(d), c(key_cols, "la_name"))) {
      x <- d[[col]]
      if (is.numeric(x) && !col %in% c("year_start", "year_end")) {
        total <- as.numeric(rowsum(ifelse(is.na(x), 0, x), f, reorder = TRUE))
        gaps <- as.numeric(rowsum(as.integer(is.na(x)), f, reorder = TRUE))
        col_ok <- if (long) row_ok else rep(addable(col, code = code_of(col)), nrow(res))
        blank <- merged & !col_ok
        if (any(blank)) left <- c(left, if (long) m1[blank] else col)
        res[[col]] <- ifelse(blank, NA_real_, ifelse(gaps > 0, NA_real_, total))
      } else if (col == "status") {
        res[[col]] <- as.character(tapply(as.character(x), f, function(v) paste(unique(v[!is.na(v)]), collapse = "; ")))
      } else if (col == "flag") {
        res[[col]][merged] <- ifelse(row_ok[merged], "[merged]", "[not additive]")
      } else {
        res[[col]][merged] <- NA
      }
    }
    left <- unique(left)
    if (length(left)) {
      cli::cli_inform(c(
        "!" = "Not added, because {?it is an average or rate/they are averages or rates}: {.val {left}}.",
        "i" = "Merged authorities have {.code NA} there. Work the figure out again from its parts."
      ))
    }
  }
  res <- res[order(res$la_name, res$year_start), , drop = FALSE]
  rownames(res) <- NULL
  res <- tibble::as_tibble(res)
  for (a in names(keep_attr)) if (!is.null(keep_attr[[a]])) attr(res, a) <- keep_attr[[a]]
  class(res) <- cls
  res
}
