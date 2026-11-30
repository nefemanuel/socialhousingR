#' Keep chosen local authorities or regions
#'
#' Filters any table returned by this package to the authorities or
#' regions you name. Names are matched without regard to case, and a
#' region can be written loosely: `"south east"`, `"South East England"`
#' and `"E12000008"` all mean the South East.
#'
#' @param data A table returned by this package.
#' @param la Local authorities to keep, by name or ONS code.
#' @param region Regions to keep, by name or ONS code. See [sh_regions()].
#'
#' @details
#' When both `la` and `region` are given, an authority is kept if it
#' matches either. Regions follow today's boundaries: an authority that
#' has since been merged is placed in the region of its successor.
#'
#' @return `data`, with fewer rows.
#' @seealso [sh_plot()] and [sh_map()], which take the same arguments.
#' @export
#' @examples
#' stock <- data.frame(
#'   la_code = c("E09000012", "E09000019", "E08000035"),
#'   la_name = c("Hackney", "Islington", "Leeds"),
#'   year = 2020L, value = c(22000, 25000, 54000)
#' )
#' sh_areas(stock, la = c("Hackney", "Islington"))
#' sh_areas(stock, region = "London")
sh_areas <- function(data, la = NULL, region = NULL) {
  check_frame(data)
  la <- check_names(la, "la")
  region <- check_names(region, "region")
  if (is.null(la) && is.null(region)) return(data)
  keep <- rep(FALSE, nrow(data))
  if (!is.null(la)) {
    keep <- keep | (!is.na(data$la_name) & data$la_name %in% resolve_la(la, data))
  }
  if (!is.null(region)) {
    keep <- keep | (region_of(data$la_code) %in% resolve_region(region))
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
        "i" = "Areas are local authority districts, not counties. For a region use {.arg region}; {.fn sh_regions} lists them."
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
