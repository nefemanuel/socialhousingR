#' Keep chosen places: local authorities, counties, regions
#'
#' Filters any table returned by this package to the places you name.
#' Name them in `la`, whatever kind of place they are: `"Hackney"`,
#' `"Kent"`, `"London"` and `"Greater Manchester"` all work, and a larger
#' place keeps every local authority inside it. Names are matched without
#' regard to case or punctuation, and ONS codes work too.
#'
#' Call `sh_areas()` with nothing in the brackets to list the regions,
#' counties and combined authorities. [sh_la_lookup()] lists the local
#' authorities.
#'
#' @param data A table returned by this package. Leave it out to list
#'   the larger places that can be named.
#' @param la Places to keep, by name or ONS code. Usually local
#'   authorities, but the name of a county, combined authority or region
#'   works as well: `la = "London"` keeps the 33 London authorities.
#' @param region,county,combined_authority Say which kind of place you
#'   mean. Only needed when a name is shared: `"West Midlands"` is a
#'   region and also a county, so `region = "West Midlands"` or
#'   `county = "West Midlands"`. `county = "London"` means Inner and
#'   Outer London together.
#'
#' @details
#' A name in `la` is tried as a local authority first, so `"Manchester"`
#' is the city and `"Greater Manchester"` the county. The console says
#' when a name was read as a larger place.
#'
#' All groupings follow today's boundaries: an authority that has since
#' been merged is placed with its successor. Counties are the shire
#' counties, the six metropolitan counties, and Inner and Outer London.
#' Unitary authorities outside those belong to no county, and most
#' authorities belong to no combined authority.
#'
#' Tables keep one row per local authority. To get a figure for the
#' whole place, add up the authorities yourself; that is right for
#' counts and money and wrong for rents, rates and averages.
#'
#' @return `data`, with fewer rows. With no `data`, a tibble of the
#'   regions, counties and combined authorities: `kind`, `code`, `name`
#'   and how many of today's `authorities` each holds.
#' @seealso [sh_plot()] and [sh_map()], which take the same arguments.
#' @export
#' @examples
#' # The larger places that can be named
#' sh_areas()
#' @examplesIf interactive()
#' lists <- sh_waiting_lists()
#'
#' # One authority, several, or a code
#' sh_areas(lists, la = "Hackney")
#' sh_areas(lists, la = c("hackney", "E09000019"))
#'
#' # A larger place by name. London's waiting lists fell from 380,301 in 2012
#' # to 255,729 in 2014 (The Guardian), after the Localism Act 2011 let councils
#' # decide who may join.
#' london <- sh_areas(lists, la = "London")
#' aggregate(value ~ period_end, london[london$year %in% c(2011, 2013), ], sum)
#'
#' # Counties and combined authorities the same way
#' kent <- sh_areas(lists, la = "Kent")
#' gm <- sh_areas(lists, la = "Greater Manchester")
#'
#' # A name shared by two kinds of place needs you to say which
#' try(sh_areas(lists, la = "West Midlands"))
#' sh_areas(lists, region = "West Midlands")
sh_areas <- function(data = NULL, la = NULL, region = NULL, county = NULL,
                     combined_authority = NULL) {
  if (is.null(data)) return(areas_list())
  check_frame(data)
  la <- check_names(la, "la")
  region <- check_names(region, "region")
  county <- check_names(county, "county")
  combined_authority <- check_names(combined_authority, "combined_authority")
  placed <- sort_places(la, region, county, combined_authority, data)
  la <- placed$la; region <- placed$region; county <- placed$county
  combined_authority <- placed$combined_authority
  if (is.null(la) && is.null(region) && is.null(county) && is.null(combined_authority)) return(data)
  keep <- rep(FALSE, nrow(data))
  if (!is.null(la)) {
    keep <- keep | (!is.na(data$la_name) & data$la_name %in% resolve_la(la, data))
  }
  if (!is.null(region)) {
    keep <- keep | (region_of(data$la_code) %in% resolve_region(region))
  }
  if (!is.null(county)) {
    keep <- keep | (group_of(data$la_code, "county") %in% resolve_group(county, "county"))
  }
  if (!is.null(combined_authority)) {
    keep <- keep | (group_of(data$la_code, "combined_authority") %in%
                      resolve_group(combined_authority, "combined_authority"))
  }
  out <- data[keep, , drop = FALSE]
  if (!nrow(out)) {
    cli::cli_abort("No rows are left for the chosen areas.", class = "socialhousingR_no_data")
  }
  out
}

#' Regions of England
#'
#' Lists the nine regions and how many of today's local authorities each
#' holds. `sh_areas()` with nothing in the brackets lists these together
#' with the counties and combined authorities.
#'
#' @return A tibble with `region_code`, `region_name` and `authorities`.
#' @export
#' @examples
#' sh_regions()
#' @examplesIf interactive()
#' # A region is named like any other place
#' lists <- sh_waiting_lists()
#' london <- sh_areas(lists, la = "London")
#'
#' # Households on the waiting list for every social rent home completed, by
#' # region, 2024-25. Shelter found between 61 and 237; the revised files give
#' # 61 (West Midlands) to 231 (North West).
#' lists <- sh_lahs("waiting list", years = 2024)
#' social <- sh_supply(tenure = "social rent", by = "none", years = 2024)
#' lk <- sh_la_lookup()
#' lists$region <- lk$region_name[match(lists$la_code, lk$la_code)]
#' by_region <- merge(aggregate(waiting_list ~ region, lists, sum),
#'                    aggregate(value ~ region_name, social, sum),
#'                    by.x = "region", by.y = "region_name")
#' by_region$households_per_home <- round(by_region$waiting_list / by_region$value)
#' by_region[order(by_region$households_per_home), ]
sh_regions <- function() {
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
  reg <- sh_regions()
  cty <- list_groups("county")
  ca <- list_groups("combined_authority")
  tibble::tibble(
    kind = rep(c("region", "county", "combined_authority"), c(nrow(reg), nrow(cty), nrow(ca))),
    code = c(reg$region_code, cty$county_code, ca$combined_authority_code),
    name = c(reg$region_name, cty$county_name, ca$combined_authority_name),
    authorities = c(reg$authorities, cty$authorities, ca$authorities)
  )
}

# A place typed into `la` that is not a local authority but is the exact
# name of a region, county or combined authority is moved to the right
# argument, so la = "Kent" or la = "London" does what was meant.
sort_places <- function(la, region, county, combined_authority, data,
                        quiet = FALSE, call = rlang::caller_env()) {
  out <- list(la = NULL, region = region, county = county, combined_authority = combined_authority)
  if (is.null(la)) return(out)
  plain <- function(x) trimws(gsub("[^a-z0-9]+", " ", gsub("&", " and ", tolower(x), fixed = TRUE)))
  known <- unique(data[!is.na(data$la_name), c("la_code", "la_name")])
  lk <- sh_extdata("la_lookup.csv")
  la_names <- plain(c(known$la_name, lk$la_name, lk$current_name))
  la_codes <- toupper(c(known$la_code, lk$la_code))
  groups <- areas_list()
  gkey <- plain(sub(" combined authority$", "", plain(groups$name)))
  for (a in la) {
    k <- plain(a)
    if (toupper(a) %in% la_codes || k %in% la_names) { out$la <- c(out$la, a); next }
    k <- sub("^greater london$", "london", sub(" (region|county|combined authority)$", "", k))
    hit <- which(gkey == k | gkey == sub(" england$", "", k) | toupper(groups$code) == toupper(a))
    if (!length(hit)) { out$la <- c(out$la, a); next }
    members <- lapply(hit, function(i) {
      col <- paste0(groups$kind[i], "_code")
      sort(unique(lk$current_code[lk[[col]] %in% groups$code[i]]))
    })
    same <- all(vapply(members, identical, logical(1), members[[1]]))
    if (!same) {
      kinds <- gsub("_", " ", groups$kind[hit])
      args <- groups$kind[hit]
      cli::cli_abort(c(
        "{.val {a}} is the name of a {kinds}, and they cover different places.",
        "i" = "Say which with {.or {.arg {args}}}."
      ), class = "socialhousingR_bad_argument", call = call)
    }
    i <- hit[1]
    out[[groups$kind[i]]] <- c(out[[groups$kind[i]]], groups$code[i])
    if (!quiet) {
      cli::cli_inform(c("i" = "{.val {a}} is a {gsub('_', ' ', groups$kind[i])}: keeping its {length(members[[1]])} local authorities."))
    }
  }
  out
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
  if (!is.data.frame(data) || !all(c("la_code", "la_name", "year") %in% names(data))) {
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
  reg <- sh_regions()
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
        "i" = "{.code sh_areas()} lists the regions, counties and combined authorities, which can be named here too."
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
