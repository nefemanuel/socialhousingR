#' Affordable housing supply
#'
#' Reads the government's open data on new affordable homes: every home
#' completed or started, by local authority area and year from 1991-92,
#' with its tenure, who provides it, whether it was newly built or
#' acquired, and how it was funded. This is the full count behind live
#' tables 1000 to 1011. It brings together homes reported by Homes
#' England, the Greater London Authority and local authorities.
#'
#' The Local Authority Housing Statistics also count new affordable homes
#' (sections I and J), but only those not reported to Homes England or
#' the Greater London Authority. Use this function for supply.
#'
#' @param activity `"completions"` (the default), `"starts"`, or both.
#'   Starts are published from 2015-16.
#' @param tenure Keep only these tenures, for example `"social rent"` or
#'   `c("social rent", "affordable rent")`. `NULL` keeps all. Typed
#'   loosely: case and punctuation are ignored.
#' @param provider Keep only homes provided by `"housing_association"`,
#'   `"local_authority"`, `"non_registered"` or `"unknown"`. `NULL`
#'   keeps all.
#' @param by What each row is split by, any of `"tenure"`, `"provider"`,
#'   `"build"` (new build or acquisition), `"s106"` (delivered through a
#'   developer contribution) and `"funding"`. Homes are added up over
#'   everything not named. The default is `"tenure"`. Use `"none"` for
#'   one total per area and year.
#' @param years Financial years to keep, given as the starting year.
#' @param geography Which local authority boundaries to use.
#'   `"as_published"` (the default) leaves each figure with the authority
#'   that reported it. A year, such as `2015` or `"2015-16"`, puts every
#'   figure on the boundaries in place that year, adding merged
#'   authorities together. `"latest"` uses the newest boundaries the
#'   package holds. If the year asked for is newer than those, the latest
#'   are used and the console says which. See the section on boundaries
#'   in [sh_lahs()].
#' @param file Path to a copy of the CSV. If `NULL` it is downloaded from
#'   GOV.UK and cached.
#' @param refresh Download again even if a cached copy exists.
#'
#' @return A tibble with the standard identifying columns, then
#'   `activity`, the columns named in `by`, and `value` (number of
#'   homes). `county_name` and `region_name` are included so the result
#'   can be added up further.
#'
#' @details
#' Tenures are as published: Social Rent, London Affordable Rent,
#' Affordable Rent, Intermediate Rent, Shared Ownership, Affordable Home
#' Ownership, First Homes and Unknown. Shared ownership was not a
#' separate category before 2014-15 and is inside Affordable Home
#' Ownership until then. A few homes each year are not assigned to an
#' authority; they are kept, with `la_code` `NA`, so national totals are
#' right.
#'
#' @seealso [sh_lahs()] sections I and J for the homes authorities
#'   report that the funding bodies do not.
#' @examples
#' \dontshow{
#' # Run on the bundled sample, so that this page is checked without a download.
#' old <- options(socialhousingR.use_samples = TRUE)
#' x <- sh_supply(tenure = "social rent", by = "none", years = 2024)
#' stopifnot(nrow(x) > 0, all(x$year_start == 2024))
#' options(old)
#' }
#' @examplesIf interactive()
#' # 1. Social rent homes completed in England. Shelter counted 12,198 delivered
#' # in 2024-25 from this file; it has since been revised.
#' social <- sh_supply(tenure = "social rent", by = "none")
#' aggregate(value ~ year, social[social$year_start >= 2022, ], sum)   # 2024-25: 12,267
#'
#' # 2. Shelter: 84,215 social rent homes delivered between 2012-13 and 2021-22
#' sum(social$value[social$year_start %in% 2012:2021])                       # 84,355
#'
#' # 3. Affordable Rent was introduced in 2011 and took over much of the grant
#' # programme. Completions in England by tenure, three years apart:
#' ten <- sh_supply(years = c(2011, 2014, 2017, 2020, 2023))
#' xtabs(value ~ tenure + year, ten)
#'
#' # 4. One place: who provided the new affordable homes in Hackney?
#' who <- sh_supply(by = "provider", years = 2022:2024)
#' sh_areas(who, la = "Hackney")[, c("year", "provider", "value")]
#'
#' # Completions against starts, and a map of London
#' both <- sh_supply(activity = c("completions", "starts"), years = 2024)
#' aggregate(value ~ activity + tenure, both, sum)
#' sh_map(social, year = 2024, region = "London")
#' @export
sh_supply <- function(activity = "completions", tenure = NULL, provider = NULL,
                      by = "tenure", years = NULL,
                      geography = "as_published",
                      file = NULL, refresh = FALSE) {
  activity <- arg_match(activity, c("completions", "starts"), multiple = TRUE)
  by_all <- c("tenure", "provider", "build", "s106", "funding")
  if (identical(by, "none")) by <- character() else by <- arg_match(by, by_all, multiple = TRUE)
  geo <- check_geography(geography)
  if (geo$regroup) return(regroup_call(geo))
  geography <- geo$mode
  years <- check_years(years)
  check_flag(refresh, "refresh")

  if (is.null(file)) {
    got <- sh_fetch("supply", refresh = refresh)
  } else {
    check_file(file)
    got <- list(path = file, url = NA_character_, retrieved = as.Date(file.info(file)$mtime))
  }
  dat <- read_guard(read_csv_chr(got$path), got$path, "the affordable housing supply open data")
  dat[] <- lapply(dat, function(x) ifelse(nzchar(x) & x != "NULL", x, NA_character_))
  need <- c("LA code", "LA name", "Year", "Tenure", "Completions", "s106", "Type",
            "Provider", "LT1000", "Units")
  miss <- setdiff(need, names(dat))
  if (length(miss)) {
    cli::cli_abort(c("This is not the affordable housing supply open data file.",
                     "x" = "Missing column{?s}: {.val {miss}}."),
                   class = "socialhousingR_wrong_file")
  }
  col <- function(pattern) {
    hit <- grep(pattern, names(dat), value = TRUE)
    if (length(hit)) dat[[hit[1]]] else rep(NA_character_, nrow(dat))
  }
  cur_code <- col("^(LA code [0-9]{6}|LAD[0-9]{2}CD)$")
  cur_name <- col("^(LA name [0-9]{6}|LAD[0-9]{2}NM)$")
  if (geography == "current" && all(is.na(cur_code))) {
    cli::cli_abort("The file has no current-authority columns, so {.code geography = \"latest\"} is not available.",
                   class = "socialhousingR_layout_error")
  }
  year <- year_start(dat$Year)
  county <- col("^District name$")
  metro <- col("^Metropolitan name$")
  out <- data.frame(
    nation = "England",
    la_code = if (geography == "current") cur_code else dat[["LA code"]],
    la_name = if (geography == "current") cur_name else dat[["LA name"]],
    year_start = year, year = fy_label(year),
    period_start = fy_start(year), period_end = fy_end(year),
    frequency = "annual", status = "final",
    county_name = ifelse(is.na(county), metro, county),
    region_name = col("^Region name$"),
    activity = c(Completion = "completions", Start = "starts")[dat$Completions],
    tenure = dat$Tenure,
    provider = c(RP = "housing_association", LA = "local_authority",
                 NR = "non_registered", U = "unknown")[dat$Provider],
    build = c(NB = "new build", AQ = "acquisition", U = "unknown")[dat$Type],
    s106 = c(Y = "yes", N = "no")[dat$s106],
    funding = dat$LT1000,
    value = suppressWarnings(as.numeric(gsub(",", "", dat$Units, fixed = TRUE))),
    stringsAsFactors = FALSE
  )
  if (geography == "current") {
    # County and region go with the authority as it is now.
    out$county_name <- NA_character_
  }
  placed <- grepl("^E[0-9]{2}", out$la_code)
  out$la_code[!placed] <- NA_character_
  out$la_name[!placed] <- "Unknown local authority"
  out$region_name[out$region_name %in% "Region Unknown"] <- NA_character_

  out <- out[out$activity %in% activity, , drop = FALSE]
  squash <- function(x) gsub("[^a-z0-9]+", " ", tolower(trimws(x)))
  if (!is.null(tenure)) {
    have <- unique(out$tenure)
    want <- have[match(squash(tenure), squash(have))]
    if (anyNA(want)) {
      cli::cli_abort(c(
        "{.val {tenure[is.na(want)]}} {?is/are} not {?a tenure/tenures} in the supply data.",
        "i" = "Choose from {.val {sort(have)}}."
      ), class = "socialhousingR_bad_argument")
    }
    out <- out[out$tenure %in% want, , drop = FALSE]
  }
  if (!is.null(provider)) {
    provider <- arg_match(provider, c("housing_association", "local_authority",
                                      "non_registered", "unknown"), multiple = TRUE)
    out <- out[out$provider %in% provider, , drop = FALSE]
  }
  if (!is.null(years)) {
    check_years_found(years, out$year_start, "affordable housing supply")
    out <- out[out$year_start %in% years, , drop = FALSE]
  }

  keys <- c("la_code", "la_name", "year_start", "activity", by)
  key <- do.call(paste, c(lapply(out[keys], function(x) ifelse(is.na(x), "", x)), sep = "\r"))
  f <- factor(key, levels = unique(key))
  res <- out[match(levels(f), key), c("nation", "la_code", "la_name", "year_start", "year",
                                      "period_start", "period_end", "frequency", "status",
                                      "county_name", "region_name", "activity", by), drop = FALSE]
  res$value <- as.numeric(rowsum(out$value, f, reorder = TRUE, na.rm = TRUE))
  res$measure <- if (length(activity) == 1L && !"tenure" %in% by && !is.null(tenure) && length(tenure) == 1L) {
    paste(gsub(" ", "_", squash(tenure)), activity, sep = "_")
  } else {
    paste0("affordable_", res$activity)
  }
  res <- res[order(res$la_name, res$year_start), , drop = FALSE]
  rownames(res) <- NULL
  out <- tibble::as_tibble(res)
  what <- unique(out$measure)
  notes <- data.frame(
    name = what, code = NA_character_,
    meaning = paste0(
      "Affordable homes ", ifelse(grepl("starts$", what), "started", "completed"),
      if (!is.null(tenure)) paste0(" (", paste(sort(want), collapse = ", "), ")"),
      if (!is.null(provider)) paste0(", provided by ", paste(gsub("_", " ", provider), collapse = " and ")),
      ". All homes reported by Homes England, the Greater London Authority and local authorities"
    ),
    stringsAsFactors = FALSE
  )
  out <- set_notes(out, notes)
  set_provenance(out, "Affordable housing supply open data (MHCLG)", got$url, got$retrieved)
}
