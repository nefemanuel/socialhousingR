#' Keep chosen local authorities, counties, combined authorities or regions
#'
#' Filters any table returned by this package to the places you name.
#' Names are matched without regard to case or punctuation, and can be
#' written loosely: `"south east"`, `"South East England"` and
#' `"E12000008"` all mean the South East; `"greater manchester"` and
#' `"Greater Manchester Combined Authority"` mean the same.
#'
#' @param data A table returned by this package.
#' @param la Local authorities to keep, by name or ONS code.
#' @param region Regions to keep, by name or ONS code. See [sh_regions()].
#' @param county Counties to keep, by name or ONS code: the shire
#'   counties, the metropolitan counties, and Inner and Outer London.
#'   See [sh_counties()].
#' @param combined_authority Combined authorities to keep, by name or
#'   ONS code. See [sh_combined_authorities()].
#'
#' @details
#' When more than one kind of area is given, an authority is kept if it
#' matches any of them. All groupings follow today's boundaries: an
#' authority that has since been merged is placed with its successor.
#' Unitary authorities outside the metropolitan counties and London
#' belong to no county, and most authorities belong to no combined
#' authority.
#'
#' Tables keep one row per local authority. To get a figure for the
#' whole county or combined authority, add up the authorities yourself;
#' that is right for counts and money and wrong for rents, rates and
#' averages.
#'
#' @return `data`, with fewer rows.
#' @seealso [sh_plot()] and [sh_map()], which take the same arguments.
#' @export
#' @examples
#' stock <- sh_lahs("council stock", years = 2023, file = sh_example("lahs"))
#'
#' # Pick places by name, typed loosely, or by ONS code
#' sh_areas(stock, la = c("hackney", "E09000019"))[, c("la_code", "la_name", "council_stock")]
#'
#' # Or a whole county, combined authority or region
#' nrow(sh_areas(stock, county = "Inner London"))
#' nrow(sh_areas(stock, region = "london"))
#'
#' # A name that could be two places, or is a county, is explained
#' try(sh_areas(stock, la = "Kent"))
sh_areas <- function(data, la = NULL, region = NULL, county = NULL,
                     combined_authority = NULL) {
  check_frame(data)
  la <- check_names(la, "la")
  region <- check_names(region, "region")
  county <- check_names(county, "county")
  combined_authority <- check_names(combined_authority, "combined_authority")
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
#' holds.
#'
#' @return A tibble with `region_code`, `region_name` and `authorities`.
#' @export
#' @examples
#' sh_regions()
sh_regions <- function() {
  lk <- sh_extdata("la_lookup.csv")
  cur <- unique(lk[c("current_code", "region_code", "region_name")])
  n <- table(cur$region_code)
  out <- unique(cur[c("region_code", "region_name")])
  out <- out[order(out$region_code), ]
  tibble::tibble(region_code = out$region_code, region_name = out$region_name,
                 authorities = as.integer(n[out$region_code]))
}

#' Counties and combined authorities of England
#'
#' Lists the counties and the combined authorities, with how many of
#' today's local authorities each holds. Counties are the shire
#' counties, the six metropolitan counties, and Inner and Outer London
#' (April 2024). Combined authorities are those in place in May 2025.
#' Both come from the Office for National Statistics.
#'
#' @return A tibble with the code, the name and `authorities`.
#' @seealso [sh_areas()], [sh_plot()] and [sh_map()], which take
#'   `county` and `combined_authority`.
#' @export
#' @examples
#' sh_counties()
#' sh_combined_authorities()
sh_counties <- function() list_groups("county")

#' @rdname sh_counties
#' @export
sh_combined_authorities <- function() list_groups("combined_authority")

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
  one <- function(r) {
    if (toupper(r) %in% codes) return(toupper(r))
    k <- squash(r)
    hit <- which(key == k)
    if (!length(hit) && nzchar(k)) hit <- which(startsWith(key, k))
    if (length(hit) != 1L) {
      near <- near_matches(r, all[[2]], 4)
      lister <- if (kind == "county") "sh_counties" else "sh_combined_authorities"
      cli::cli_abort(c(
        "{.val {r}} is not one {label} of England.",
        "i" = if (length(hit) > 1L) "It could be {.val {all[[2]][hit]}}." else
          if (length(near)) "Did you mean {.val {near}}?",
        "i" = if (kind == "county") {
          "{.fn sh_counties} lists them. A unitary authority is not in a county: name it with {.arg la}."
        } else {
          "{.fn sh_combined_authorities} lists them."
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
        "i" = if (tolower(trimws(a)) %in% tolower(sh_counties()$county_name)) {
          "{.val {a}} is a county, not a district. Use {.arg county} for all its districts."
        } else {
          "Areas are local authority districts, not counties. For a county, combined authority or region use {.arg county}, {.arg combined_authority} or {.arg region}."
        }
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
