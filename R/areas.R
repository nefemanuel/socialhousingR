#' Keep chosen places: local authorities, counties, regions
#'
#' Filters any table returned by this package to the places you name.
#' Each kind of place has its own argument: `la` for local authorities,
#' `region`, `county` and `combined_authority` for the larger places,
#' which keep every local authority inside them. Names are matched
#' without regard to case or punctuation, and ONS codes work too.
#'
#' Call `sh_areas()` with nothing in the brackets to list the regions,
#' counties and combined authorities. [sh_la_lookup()] lists the local
#' authorities.
#'
#' @param data A table returned by this package. Leave it out to list
#'   the larger places that can be named.
#' @param la Local authorities to keep, by name or ONS code. Only local
#'   authorities: a county or region named here stops with a note saying
#'   which argument takes it. Put a minus sign in front to leave places
#'   out instead: `la = -c("Hackney", "Islington")`. The same works for
#'   `region`, `county` and `combined_authority`, and in [sh_plot()] and
#'   [sh_map()].
#' @param region Regions to keep, for example `"London"` or
#'   `"South East"`.
#' @param county Counties to keep: the shire counties, the six
#'   metropolitan counties, and Inner and Outer London. `"London"` means
#'   Inner and Outer London together.
#' @param combined_authority Combined authorities to keep, for example
#'   `"Greater Manchester"`.
#'
#' @details
#' When more than one kind of place is given, an authority is kept if it
#' is in any of them. All groupings follow today's boundaries: an
#' authority that has since been merged is placed with its successor.
#' Unitary authorities outside the metropolitan counties and London
#' belong to no county and are named with `la`. Most authorities belong
#' to no combined authority.
#'
#' Tables keep one row per local authority. [sh_totals()] adds them up
#' into a figure for each region, county or combined authority, or for
#' England.
#'
#' @return `data`, with fewer rows. With no `data`, a tibble of the
#'   regions, counties and combined authorities: `kind`, `code`, `name`
#'   and how many of today's `authorities` each holds.
#' @seealso [sh_totals()] to add the authorities in a place together;
#'   [sh_plot()] and [sh_map()], which take the same arguments.
#' @export
#' @examples
#' \dontshow{
#' # Run on the bundled sample, so that this page is checked without a download.
#' old <- options(socialhousingR.use_samples = TRUE)
#' x <- sh_areas(sh_lahs("council stock", years = 2023), county = "London")
#' stopifnot(nrow(x) == 33)
#' stopifnot(nrow(sh_areas(x, la = -c("Hackney", "Islington"))) == 31)
#' options(old)
#' }
#' # The larger places that can be named
#' sh_areas()
#' @examplesIf interactive()
#' lists <- sh_waiting_lists()
#'
#' # One authority, several, or a code
#' sh_areas(lists, la = "Hackney")
#' sh_areas(lists, la = c("hackney", "E09000019"))
#'
#' # A minus sign leaves places out: every authority but these two,
#' # then London without the City
#' sh_areas(lists, la = -c("Hackney", "Islington"))
#' sh_areas(lists, region = "London", la = -"City of London")
#'
#' # A larger place has its own argument. London's waiting lists fell from 380,301 in 2012
#' # to 255,729 in 2014 (The Guardian), after the Localism Act 2011 let councils
#' # decide who may join.
#' london <- sh_areas(lists, region = "London")
#' aggregate(value ~ period_end, london[london$year_start %in% c(2011, 2013), ], sum)
#'
#' # Counties and combined authorities
#' kent <- sh_areas(lists, county = "Kent")
#' gm <- sh_areas(lists, combined_authority = "Greater Manchester")
#' all_london <- sh_areas(lists, county = "London")    # Inner and Outer together
#'
#' # `la` is for local authorities only; a larger place there is explained
#' try(sh_areas(lists, la = "Kent"))
sh_areas <- function(data = NULL, la = NULL, region = NULL, county = NULL,
                     combined_authority = NULL) {
  if (is.null(data)) return(areas_list())
  check_frame(data)
  given <- list(la = place_arg(rlang::enquo(la)), region = place_arg(rlang::enquo(region)),
                county = place_arg(rlang::enquo(county)),
                combined_authority = place_arg(rlang::enquo(combined_authority)))
  # A minus sign in front, as in la = -c("Hackney"), means every place but these.
  leave_out <- lapply(given, function(x) if (is_not(x)) as.character(unclass(x)))
  given <- lapply(given, function(x) if (is_not(x)) NULL else x)
  for (kind in names(given)) {
    given[kind] <- list(check_names(given[[kind]], kind))
    leave_out[kind] <- list(check_names(leave_out[[kind]], kind))
  }
  check_la_only(given$la, data)
  check_la_only(leave_out$la, data)
  if (all(vapply(given, is.null, logical(1))) && all(vapply(leave_out, is.null, logical(1)))) return(data)

  matches <- function(set) {
    hit <- rep(FALSE, nrow(data))
    if (!is.null(set$la)) hit <- hit | (!is.na(data$la_name) & data$la_name %in% resolve_la(set$la, data))
    if (!is.null(set$region)) hit <- hit | (region_of(data$la_code) %in% resolve_region(set$region))
    if (!is.null(set$county)) hit <- hit | (group_of(data$la_code, "county") %in% resolve_group(set$county, "county"))
    if (!is.null(set$combined_authority)) {
      hit <- hit | (group_of(data$la_code, "combined_authority") %in%
                      resolve_group(set$combined_authority, "combined_authority"))
    }
    hit
  }
  keep <- if (all(vapply(given, is.null, logical(1)))) rep(TRUE, nrow(data)) else matches(given)
  keep <- keep & !matches(leave_out)
  out <- data[keep, , drop = FALSE]
  if (!nrow(out)) {
    cli::cli_abort("No rows are left for the chosen areas.", class = "socialhousingR_no_data")
  }
  out
}

# Reads a place argument as the user typed it. A minus sign in front,
# la = -c("Hackney", "Islington"), marks the places to leave out.
place_arg <- function(quo) {
  expr <- rlang::quo_get_expr(quo)
  if (rlang::is_call(expr, "-", n = 1)) {
    val <- rlang::eval_tidy(expr[[2]], env = rlang::quo_get_env(quo))
    if (is.null(val)) return(NULL)
    if (is_not(val)) return(as.character(unclass(val)))
    return(structure(val, class = c("sh_not", class(val))))
  }
  rlang::eval_tidy(quo)
}

is_not <- function(x) inherits(x, "sh_not")

# For the chart functions: takes the places marked with a minus sign out
# of the table, and returns what is left to choose from.
leave_places_out <- function(data, la, region, county, combined_authority) {
  set <- list(la = la, region = region, county = county, combined_authority = combined_authority)
  neg <- vapply(set, is_not, logical(1))
  left <- 0L
  names_out <- character()
  if (any(neg)) {
    was <- unique(data[c("la_code", "la_name")])
    data <- sh_areas(data, la = if (neg[["la"]]) la, region = if (neg[["region"]]) region,
                     county = if (neg[["county"]]) county,
                     combined_authority = if (neg[["combined_authority"]]) combined_authority)
    gone <- was[!was$la_code %in% unique(data$la_code), , drop = FALSE]
    left <- length(unique(gone$la_code))
    names_out <- sort(unique(gone$la_name[!duplicated(gone$la_code, fromLast = TRUE)]))
    set[neg] <- list(NULL)
  }
  c(list(data = data, left_out = left, left_names = names_out), set)
}

# "Leaving out Hackney and Islington." A chart or map that leaves places
# out names them in its caption.
left_caption <- function(names) {
  n <- length(names)
  if (!n) return(NULL)
  shown <- if (n > 8L) c(names[1:6], paste(n - 6L, "more")) else names
  listed <- if (length(shown) == 1L) shown else
    paste0(paste(shown[-length(shown)], collapse = ", "), " and ", shown[length(shown)])
  paste(strwrap(paste0("Leaving out ", listed, "."), 105), collapse = "\n")
}

# The nine regions and how many of today's authorities each holds.
regions_list <- function() {
  lk <- sh_extdata("la_lookup.csv")
  cur <- unique(lk[c("current_code", "region_code", "region_name")])
  n <- table(cur$region_code)
  out <- unique(cur[c("region_code", "region_name")])
  out <- out[order(out$region_code), ]
  tibble::tibble(region_code = out$region_code, region_name = out$region_name,
                 authorities = as.integer(n[out$region_code]))
}

# Every region, county and combined authority, as sh_areas() lists them.
areas_list <- function() {
  reg <- regions_list()
  cty <- list_groups("county")
  ca <- list_groups("combined_authority")
  tibble::tibble(
    kind = rep(c("region", "county", "combined_authority"), c(nrow(reg), nrow(cty), nrow(ca))),
    code = c(reg$region_code, cty$county_code, ca$combined_authority_code),
    name = c(reg$region_name, cty$county_name, ca$combined_authority_name),
    authorities = c(reg$authorities, cty$authorities, ca$authorities)
  )
}

# `la` is for local authorities only. A name there that is not a local
# authority but is the exact name of a region, county or combined
# authority stops with a pointer to the argument that takes it.
check_la_only <- function(la, data, call = rlang::caller_env()) {
  if (is.null(la)) return(invisible(la))
  plain <- function(x) trimws(gsub("[^a-z0-9]+", " ", gsub("&", " and ", tolower(x), fixed = TRUE)))
  known <- unique(data[!is.na(data$la_name), c("la_code", "la_name")])
  lk <- sh_extdata("la_lookup.csv")
  la_names <- plain(c(known$la_name, lk$la_name, lk$current_name))
  la_codes <- toupper(c(known$la_code, lk$la_code))
  groups <- areas_list()
  gkey <- plain(sub(" combined authority$", "", plain(groups$name)))
  for (a in la) {
    k <- plain(a)
    if (toupper(a) %in% la_codes || k %in% la_names) next
    k <- sub(" (region|county|combined authority)$", "", k)
    if (k %in% c("london", "greater london")) {
      cli::cli_abort(c(
        "{.val {a}} is a region, not a local authority.",
        "i" = "Use {.code region = \"London\"} for all 33 London authorities, or name a borough in {.arg la}."
      ), class = "socialhousingR_bad_argument", call = call)
    }
    hit <- which(gkey == k | gkey == sub(" england$", "", k) | toupper(groups$code) == toupper(a))
    if (!length(hit)) next
    kinds <- unique(groups$kind[hit])
    words <- gsub("_", " ", kinds)
    cli::cli_abort(c(
      "{.val {a}} is a {.or {words}}, not a local authority.",
      "i" = "Name it with {.or {.arg {kinds}}}: {.code {kinds[1]} = \"{groups$name[hit[1]]}\"}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  invisible(la)
}

list_groups <- function(kind) {
  lk <- sh_extdata("la_lookup.csv")
  cols <- paste0(kind, c("_code", "_name"))
  cur <- unique(lk[c("current_code", cols)])
  cur <- cur[!is.na(cur[[cols[1]]]), , drop = FALSE]
  n <- table(cur[[cols[1]]])
  out <- unique(cur[cols])
  out <- out[order(out[[cols[2]]]), , drop = FALSE]
  res <- tibble::tibble(code = out[[cols[1]]], name = out[[cols[2]]],
                        authorities = as.integer(n[out[[cols[1]]]]))
  names(res)[1:2] <- cols
  res
}

# County or combined authority code for each area code, on today's
# boundaries. NA when the authority is in none.
group_of <- function(la_code, kind) {
  lk <- sh_extdata("la_lookup.csv")
  col <- paste0(kind, "_code")
  m <- match(la_code, lk$la_code)
  m[is.na(m)] <- match(la_code[is.na(m)], lk$current_code)
  lk[[col]][m]
}

# Turn what the user typed into county or combined authority codes.
resolve_group <- function(x, kind, call = rlang::caller_env()) {
  all <- list_groups(kind)
  codes <- all[[1]]
  label <- c(county = "county", combined_authority = "combined authority")[[kind]]
  squash <- function(v) {
    v <- gsub("&", " and ", tolower(v), fixed = TRUE)
    v <- gsub("[^a-z ]", " ", v)
    v <- gsub("\\b(combined|authority|mayoral|county|council|the|of|and|city region)\\b", " ", v)
    gsub("\\s+", " ", trimws(v))
  }
  key <- squash(all[[2]])
  if (kind == "county") {
    # "London" is the two London counties together.
    is_london <- squash(x) %in% c("london", "greater london")
    x <- c(x[!is_london], if (any(is_london)) c("Inner London", "Outer London"))
  }
  one <- function(r) {
    if (toupper(r) %in% codes) return(toupper(r))
    k <- squash(r)
    hit <- which(key == k)
    if (!length(hit) && nzchar(k)) hit <- which(startsWith(key, k))
    if (length(hit) != 1L) {
      near <- near_matches(r, all[[2]], 4)
      cli::cli_abort(c(
        "{.val {r}} is not one {label} of England.",
        "i" = if (length(hit) > 1L) "It could be {.val {all[[2]][hit]}}." else
          if (length(near)) "Did you mean {.val {near}}?",
        "i" = if (kind == "county") {
          "{.code sh_areas()} lists them. A unitary authority is not in a county: name it with {.arg la}."
        } else {
          "{.code sh_areas()} lists them."
        }
      ), class = "socialhousingR_bad_argument", call = call)
    }
    codes[hit]
  }
  unique(vapply(x, one, character(1), USE.NAMES = FALSE))
}

# A table from this package has these three columns.
check_frame <- function(data, call = rlang::caller_env()) {
  if (!is.data.frame(data) || !all(c("la_code", "la_name", "year_start") %in% names(data))) {
    cli::cli_abort(c(
      "{.arg data} must be a table returned by this package.",
      "i" = "It needs the columns {.field la_code}, {.field la_name} and {.field year}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  invisible(data)
}

# Region code for each area code, on today's boundaries. NA when unknown.
region_of <- function(la_code) {
  lk <- sh_extdata("la_lookup.csv")
  code <- lk$region_code[match(la_code, lk$la_code)]
  miss <- is.na(code)
  code[miss] <- lk$region_code[match(la_code[miss], lk$current_code)]
  code
}

squash_region <- function(x) {
  x <- tolower(x)
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[^a-z ]", " ", x)
  x <- gsub("\\b(england|region|the|of|and)\\b", " ", x)
  gsub("\\s+", " ", trimws(x))
}

# Turn what the user typed into region codes.
resolve_region <- function(region, call = rlang::caller_env()) {
  reg <- regions_list()
  key <- squash_region(reg$region_name)
  one <- function(r) {
    if (toupper(r) %in% reg$region_code) return(toupper(r))
    k <- squash_region(r)
    hit <- which(key == k)
    if (!length(hit) && nzchar(k)) hit <- which(startsWith(key, k))
    if (length(hit) != 1L) {
      cli::cli_abort(c(
        "{.val {r}} is not one region of England.",
        "i" = "The regions are {.val {reg$region_name}}."
      ), class = "socialhousingR_bad_argument", call = call)
    }
    reg$region_code[hit]
  }
  unique(vapply(region, one, character(1), USE.NAMES = FALSE))
}

# Turn what the user typed into authority names found in the table.
resolve_la <- function(la, data, call = rlang::caller_env()) {
  known <- unique(data[!is.na(data$la_name), c("la_code", "la_name")])
  one <- function(a) {
    hit <- known$la_name[!is.na(known$la_code) & toupper(known$la_code) == toupper(a)]
    # Names are compared without punctuation or case, so "St Helens",
    # "st. helens" and "Kingston-upon-Hull" all work. A whole-word match
    # ("Hull" in "Kingston upon Hull") beats one inside a word ("Solihull").
    plain <- function(x) trimws(gsub("[^a-z0-9]+", " ", gsub("&", " and ", tolower(x), fixed = TRUE)))
    if (!length(hit)) hit <- known$la_name[plain(known$la_name) == plain(a)]
    if (!length(hit)) hit <- known$la_name[grepl(paste0("(^| )", plain(a), "( |$)"), plain(known$la_name))]
    if (!length(hit)) hit <- known$la_name[grepl(plain(a), plain(known$la_name), fixed = TRUE)]
    hit <- unique(hit)
    if (length(hit) == 0L) {
      near <- near_matches(a, unique(known$la_name))
      cli::cli_abort(c(
        "No local authority in the table matches {.val {a}}.",
        "i" = if (length(near)) "Did you mean {.val {near}}?",
        "i" = "For a county, combined authority or region use {.arg county}, {.arg combined_authority} or {.arg region}; {.code sh_areas()} lists them."
      ), class = "socialhousingR_bad_argument", call = call)
    }
    if (length(hit) > 1L) {
      cli::cli_abort(c(
        "{.val {a}} matches more than one local authority.",
        "i" = "Be more specific: {.val {utils::head(hit, 6)}}."
      ), class = "socialhousingR_bad_argument", call = call)
    }
    hit
  }
  unique(vapply(la, one, character(1), USE.NAMES = FALSE))
}


#' Totals for England, regions, counties or combined authorities
#'
#' Adds the local authorities in a table together. Counts and money are
#' summed. Rents, prices, rates and other averages cannot be added, so
#' they are left out and the console says which.
#'
#' @param data A table returned by this package, with one row per local
#'   authority.
#' @param by What to total by: `"england"` (the default), `"region"`,
#'   `"county"`, `"combined_authority"` or `"la"`. `"la"` keeps one row
#'   for each local authority and period. Use it for a table that has
#'   several rows for each, such as sales by scheme from [sh_sales()] or
#'   stock by landlord from [sh_rsh()]. A table that already has one row
#'   for each authority and period comes back with its figures unchanged,
#'   averages and rates included.
#'
#' @details
#' A total is the sum of the authorities that have a figure. The
#' `authorities` column says how many that was, so a total built from
#' fewer authorities than usual is easy to spot. A wide table with more
#' than one measure gets a count for each, named `authorities_` and the
#' measure, because measures start in different years.
#'
#' Two cautions. The publisher's own England and regional totals include
#' estimates for missing returns, so they can be a little higher than
#' the sum of authorities. And before 1991 the authorities' returns hold
#' only the homes each district owned itself, while the national series
#' (live table 104) counts other public sector homes with them. The sum
#' of authorities is 9.6 per cent below the national figure at the end
#' of 1978, 6.3 per cent below in 1980, 1.2 per cent below in 1990, and
#' in line with it from 31 March 1991, the first year the national table
#' shows other public sector homes separately. For England's council
#' stock before 1991 use `sh_hbt()`.
#'
#' Unitary authorities outside the metropolitan counties and London are
#' in no county, and most authorities are in no combined authority, so
#' totals by those do not add up to England.
#'
#' @return A tibble with one row per place and period. `la_code` and
#'   `la_name` hold the code and name of the place, so the result can go
#'   straight into [sh_plot()] and [sh_compare()]; `area_type` says what
#'   kind of place it is and `authorities` how many were added.
#' @param variable Which variables to total, when the table holds more
#'   than you want: column names, such as `variable = "rtb_sales"` for
#'   the full LAHS table from [sh_load()]. (For a reader's table with one
#'   figure to a row, values of its `measure` column.) `NULL` totals
#'   everything that can be added.
#' @param measure The earlier name of `variable`. Still accepted.
#' @seealso [sh_areas()] to keep the authorities in a place without
#'   adding them.
#' @examples
#' \dontshow{
#' # Run on the bundled sample, so that this page is checked without a download.
#' old <- options(socialhousingR.use_samples = TRUE)
#' x <- sh_totals(sh_lahs("waiting list", years = c(2011, 2013)), by = "region")
#' stopifnot(x$waiting_list == c(380301, 255729))
#' options(old)
#' }
#' @examplesIf interactive()
#' # 1. England's waiting lists either side of the Localism Act 2011: 1.85
#' # million on 1 April 2012, 1.18 million on 1 April 2016 (MHCLG)
#' lists <- sh_lahs("waiting list", years = 2009:2016)
#' sh_totals(lists)
#'
#' # 2. By region. London's lists fell from 380,301 to 255,729 between 2012
#' # and 2014 (The Guardian).
#' regions <- sh_totals(lists, by = "region")
#' regions[regions$la_name == "London", c("la_name", "year", "waiting_list")]
#' sh_plot(regions, variable = "waiting_list")
#'
#' # 3. Social rent homes completed in each combined authority, 2024-25
#' social <- sh_supply(tenure = "social rent", by = "none", years = 2024)
#' sh_totals(social, by = "combined_authority")[, c("la_name", "value", "authorities")]
#'
#' # 4. Averages are not added: the rate is left out, the count is kept
#' empty <- sh_lahs(c("vacant_council", "vacancy_rate"), years = 2024)
#' sh_totals(empty, by = "region")
#' @export
sh_totals <- function(data, by = c("england", "region", "county", "combined_authority", "la"),
                      variable = NULL, measure = NULL) {
  measure <- use_variable(variable, measure)
  check_frame(data)
  by <- arg_match(by)
  keep_attr <- attributes(data)[c("sh_source", "sh_notes", "title")]
  d <- as.data.frame(data, stringsAsFactors = FALSE)
  if (!is.null(measure)) d <- totals_pick(d, measure_as_named(check_names(measure, "variable"), data))
  d <- d[!is.na(d$la_code), , drop = FALSE]
  if (!nrow(d)) {
    cli::cli_abort(c(
      "This table has no local authorities to total.",
      "i" = "It is already a total, for England or for regions. Ask for the figures by local authority first, for example with {.code level = \"la\"}."
    ), class = "socialhousingR_no_data")
  }

  if (by == "england") {
    code <- rep("E92000001", nrow(d)); name <- rep("England", nrow(d))
  } else if (by == "la") {
    # One row per authority and period: adds up a table that has several
    # rows for each, such as sales by scheme.
    code <- d$la_code
    name <- rev(d$la_name)[match(code, rev(d$la_code))]
  } else if (by == "region") {
    reg <- regions_list()
    code <- region_of(d$la_code); name <- reg$region_name[match(code, reg$region_code)]
  } else {
    grp <- list_groups(by)
    code <- group_of(d$la_code, by); name <- grp[[2]][match(code, grp[[1]])]
  }
  outside <- is.na(code) | is.na(name)
  if (any(outside)) {
    n_out <- length(unique(d$la_code[outside]))
    if (by != "england") {
      kind <- gsub("_", " ", by)
      cli::cli_inform(c("i" = "{n_out} authorit{?y/ies} in no {kind} {?is/are} left out."))
    }
    d <- d[!outside, , drop = FALSE]; code <- code[!outside]; name <- name[!outside]
  }
  if (!nrow(d)) cli::cli_abort("No rows are left to total.", class = "socialhousingR_no_data")

  long <- "value" %in% names(d)
  notes <- attr(data, "sh_notes")
  # Averages, rates and percentages are never added. A measure is looked
  # up by its name and by the publisher's code, so a column called "g1a"
  # is treated the same as "relet_days".
  code_of <- function(nm) {
    if (is.null(notes) || !all(c("name", "code") %in% names(notes))) return(rep(NA_character_, length(nm)))
    notes$code[match(nm, notes$name)]
  }
  not_added <- function(nm, unit = NA_character_, code = NA_character_) {
    ok <- is_additive(nm, unit)
    has_code <- !is.na(code) & nzchar(code)
    ok[has_code] <- ok[has_code] & is_additive(code[has_code])
    !ok
  }
  skip_cols <- c("year_start", "year_end", "quarter")
  never_key <- c("la_code", "la_name", "status", "raw", "flag", "source_file", "source_item",
                 "county_name", "region_name")
  long_keys <- function(d) {
    is_text <- vapply(d, function(x) is.character(x) || is.factor(x) || inherits(x, "Date"), logical(1))
    setdiff(names(d)[is_text | names(d) %in% skip_cols], never_key)
  }
  wide_keys <- function(d) intersect(c("nation", "year_start", "year", "year_end", "quarter", "period_start", "period_end", "frequency"), names(d))
  # With by = "la", a table that already has one row for each authority
  # and period is not added to anything, so averages and rates are kept.
  one_each <- FALSE
  if (by == "la") {
    kc <- if (long) long_keys(d) else wide_keys(d)
    k <- do.call(paste, c(list(code), lapply(d[kc], function(x) ifelse(is.na(x), "", as.character(x))), sep = "\r"))
    one_each <- !anyDuplicated(k)
  }
  if (long) {
    unit <- if ("unit" %in% names(d)) d$unit else rep(NA_character_, nrow(d))
    mname <- if ("measure" %in% names(d)) d$measure else rep("value", nrow(d))
    mcode <- if ("code" %in% names(d)) as.character(d$code) else rep(NA_character_, nrow(d))
    bad <- if (one_each) rep(FALSE, nrow(d)) else not_added(mname, unit, mcode)
    if (any(bad)) {
      left <- unique(mname[bad])
      if (all(bad)) {
        cli::cli_abort(c(
          "{.val {left}} {?is an average or rate/are averages or rates}, so {?it/they} cannot be added together.",
          "i" = "Work the figure out again from its parts, or use the publisher's own total."
        ), class = "socialhousingR_not_additive")
      }
      cli::cli_inform(c("!" = "Not added, because {?it is an average or rate/they are averages or rates}: {.val {left}}."))
      d <- d[!bad, , drop = FALSE]; code <- code[!bad]; name <- name[!bad]
    }
    key_cols <- long_keys(d)
    num_cols <- intersect(c("value", "value_real"), names(d))
  } else {
    key_cols <- wide_keys(d)
    num_cols <- setdiff(names(d)[vapply(d, is.numeric, logical(1))], skip_cols)
    num_cols <- num_cols[!grepl("^authorities(_|$)", num_cols)]   # counts left by an earlier total
    bad <- if (one_each) rep(FALSE, length(num_cols)) else not_added(num_cols, code = code_of(num_cols))
    if (any(bad)) {
      if (all(bad)) {
        cli::cli_abort(c(
          "{.val {num_cols}} {?is an average or rate/are averages or rates}, so {?it/they} cannot be added together.",
          "i" = "Work the figure out again from its parts, or use the publisher's own total."
        ), class = "socialhousingR_not_additive")
      }
      cli::cli_inform(c("!" = "Not added, because {?it is an average or rate/they are averages or rates}: {.val {num_cols[bad]}}."))
      d[num_cols[bad]] <- NULL
      num_cols <- num_cols[!bad]
    }
  }

  key <- do.call(paste, c(list(code), lapply(d[key_cols], function(x) ifelse(is.na(x), "", as.character(x))), sep = "\r"))
  f <- factor(key, levels = unique(key))
  first <- match(levels(f), key)
  res <- d[first, key_cols, drop = FALSE]
  res$la_code <- code[first]; res$la_name <- name[first]; res$area_type <- by
  for (col in num_cols) {
    x <- d[[col]]
    total <- as.numeric(rowsum(ifelse(is.na(x), 0, x), f, reorder = TRUE))
    have <- as.numeric(rowsum(as.integer(!is.na(x)), f, reorder = TRUE))
    res[[col]] <- ifelse(have == 0, NA_real_, total)
  }
  # How many authorities each total is made of. A long table has one
  # measure to a row, so one count does. A wide table with several
  # measures gets a count for each, because they can differ: waiting
  # lists start in 1986-87 and council stock in 1978-79.
  count_for <- function(has) as.integer(tapply(ifelse(has, d$la_code, NA_character_), f,
                                               function(v) length(unique(v[!is.na(v)]))))
  if (long || length(num_cols) == 1L) {
    res$authorities <- count_for(if (long) !is.na(d$value) else !is.na(d[[num_cols]]))
  } else {
    for (col in num_cols) res[[paste0("authorities_", col)]] <- count_for(!is.na(d[[col]]))
  }
  front <- intersect(c("nation", "la_code", "la_name", "area_type", "year", "year_start", "year_end", "quarter",
                       "period_start", "period_end", "frequency"), names(res))
  res <- res[c(front, setdiff(names(res), front))]
  res <- res[order(res$la_name, res$year_start), , drop = FALSE]
  rownames(res) <- NULL
  res <- tibble::as_tibble(res)
  for (a in names(keep_attr)) if (!is.null(keep_attr[[a]])) attr(res, a) <- keep_attr[[a]]
  if (!inherits(res, "sh_tbl")) class(res) <- c("sh_tbl", class(res))
  if (any(res$year_start < 1990, na.rm = TRUE) && by %in% c("england", "region")) {
    cli::cli_inform(c(
      "i" = "Before 1991 the sum of authorities is below the national series for council stock, by up to 10 per cent.",
      " " = "{.code sh_hbt()} is the national series. {.code ?sh_totals} explains."
    ), .frequency = "once", .frequency_id = "socialhousingR_early_totals")
  }
  res
}

# Keep only the measures asked for before totalling: columns of a wide
# table, or rows of a long one.
totals_pick <- function(d, measure, call = rlang::caller_env()) {
  if ("value" %in% names(d)) {
    keys <- intersect(c("measure", "code"), names(d))
    if (!length(keys)) {
      cli::cli_abort("This table has no {.field measure} column to choose {.arg measure} from.",
                     class = "socialhousingR_bad_argument", call = call)
    }
    hit <- Reduce(`|`, lapply(keys, function(k) tolower(d[[k]]) %in% tolower(measure)))
    have <- unique(unlist(lapply(keys, function(k) d[[k]])))
  } else {
    num <- names(d)[vapply(d, is.numeric, logical(1))]
    have <- setdiff(num, c("year_start", "year_end", "quarter"))
    hit <- measure %in% have
  }
  if (!any(hit) || (!"value" %in% names(d) && !all(hit))) {
    missing <- if ("value" %in% names(d)) measure else measure[!hit]
    near <- near_matches(missing, have)
    cli::cli_abort(c(
      "{.val {missing}} {?is/are} not in this table.",
      "i" = if (length(near)) "Did you mean {.val {near}}?" else "It holds {.val {utils::head(have, 6)}}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  if ("value" %in% names(d)) return(d[hit, , drop = FALSE])
  d[, setdiff(names(d), setdiff(have, measure)), drop = FALSE]
}
