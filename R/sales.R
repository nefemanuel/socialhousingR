#' Social housing sales and demolitions
#'
#' Reads the government's open data on sales and demolitions of social
#' housing, by local authority area and year from 1980-81. Each row says
#' whether the homes belonged to a local authority or a housing
#' association, and what kind of disposal it was (Right to Buy, other
#' sales to sitting tenants, low cost home ownership sales, other sales,
#' demolition).
#'
#' Housing association figures start much later than council figures:
#' the first rows are for 1999-00 and coverage is thin until the 2010s.
#'
#' @param landlord Keep `"local_authority"`, `"housing_association"`, or
#'   both (the default).
#' @param type Keep `"sale"`, `"demolition"`, or both (the default).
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
#'   `landlord`, `disposal_type`, `disposal_group`, `disposal_scheme`,
#'   `disposal_detail` and `value` (number of dwellings).
#' @details
#' About one sale in ten in the published file is not assigned to a local
#' authority, mostly before 2000. Those rows are kept so that national
#' totals are right: they have `la_code` `NA` and `la_name`
#' `"Unknown local authority"`.
#'
#' @seealso [sh_live_table()] for quarterly Right to Buy sales.
#' @examples
#' \dontshow{
#' # Run on the bundled sample, so that this page is checked without a download.
#' old <- options(socialhousingR.use_samples = TRUE)
#' x <- sh_sales(landlord = "local_authority", type = "sale", years = 2020:2024)
#' stopifnot(nrow(x) > 0, all(x$landlord == "local_authority"))
#' options(old)
#' }
#' @examplesIf interactive()
#' # Council sales in every authority in England since 1980-81
#' sales <- sh_sales(landlord = "local_authority", type = "sale")
#' rtb <- sales[sales$disposal_scheme == "Right to Buy", ]
#' by_year <- aggregate(value ~ year, rtb, sum)
#'
#' # 1. Tunstall (2020, The Fall and Rise of Social Housing) has sales peaking at
#' # 167,000 in 1982/83, and 1.9 million council homes bought in England
#' # between 1980/81 and 2017/18
#' by_year[which.max(by_year$value), ]              # 1982-83: 167,123
#' sum(sales$value[sales$year_start %in% 1980:2017])      # 1,882,682, all council sales
#' sum(rtb$value[rtb$year_start %in% 1980:2017])          # 1,843,801, Right to Buy alone
#'
#' # 2. Cole et al. (2015): 1.8 million bought under Right to Buy in England
#' # between 1980/81 and 2013/14
#' sum(rtb$value[rtb$year_start %in% 1980:2013])          # 1,793,166
#'
#' # 3. MHCLG: over 130,000 sold in each of 1988-89 and 1989-90
#' by_year[by_year$year %in% c("1988-89", "1989-90"), ]   # 135,701 and 133,804
#'
#' # 4. MHCLG: 19,941 social housing sales in 2024-25, 7,950 by councils and
#' # 11,991 by housing associations
#' aggregate(value ~ landlord, sh_sales(type = "sale", years = 2024), sum)   # 7,990 and 11,991
#'
#' # 5. The same for one place: Right to Buy in London by decade
#' lon <- sh_areas(rtb, region = "London")
#' aggregate(value ~ decade, transform(lon, decade = 10 * (year_start %/% 10)), sum)
#'
#' # Demolitions, and the kinds of sale there are
#' aggregate(value ~ year, sh_sales(type = "demolition", years = 2015:2024), sum)
#' table(sh_sales()$disposal_scheme)
#' @export
sh_sales <- function(landlord = c("local_authority", "housing_association"),
                     type = c("sale", "demolition"), years = NULL,
                     geography = "as_published",
                     file = NULL, refresh = FALSE) {
  landlord <- arg_match(landlord, multiple = TRUE)
  type <- arg_match(type, multiple = TRUE)
  geo <- check_geography(geography)
  if (geo$regroup) return(regroup_call(geo))
  geography <- geo$mode
  years <- check_years(years)
  check_flag(refresh, "refresh")

  if (is.null(file)) {
    got <- sh_fetch("sales", refresh = refresh)
  } else {
    check_file(file)
    got <- list(path = file, url = NA_character_, retrieved = as.Date(file.info(file)$mtime))
  }
  dat <- read_csv_chr(got$path)
  dat[] <- lapply(dat, function(x) ifelse(nzchar(x), x, NA_character_))
  need <- c("LA_Code", "LA_Name", "Year", "Provider", "Disposal Type",
            "Disposal Detail Tier 1", "Disposal Detail Tier 2",
            "Disposal Detail Tier 3", "Units")
  miss <- setdiff(need, names(dat))
  if (length(miss)) {
    cli::cli_abort(c("The sales file does not have the expected columns.",
                     "x" = "Missing: {.val {miss}}.", layout_hint()),
                   class = "socialhousingR_layout_error")
  }

  who <- c(LA = "local_authority", PRP = "housing_association")[dat$Provider]
  who[is.na(who)] <- "unclassified"
  year <- year_start(dat$Year)
  cur <- geography == "current" && all(c("LAD24CD", "LAD24NM") %in% names(dat))
  if (geography == "current" && !cur) {
    cur_cols <- grep("^LAD\\d{2}(CD|NM)$", names(dat), value = TRUE)
    if (length(cur_cols) >= 2L) {
      dat$LAD24CD <- dat[[grep("CD$", cur_cols, value = TRUE)[1]]]
      dat$LAD24NM <- dat[[grep("NM$", cur_cols, value = TRUE)[1]]]
      cur <- TRUE
    } else {
      cli::cli_abort("The sales file has no current-authority columns, so {.code geography = \"latest\"} is not available.")
    }
  }

  out <- data.frame(
    nation = "England",
    la_code = if (cur) dat$LAD24CD else dat$LA_Code,
    la_name = if (cur) dat$LAD24NM else sub("\\s+UA$", "", dat$LA_Name),
    year_start = year,
    year = fy_label(year),
    period_start = fy_start(year),
    period_end = fy_end(year),
    frequency = "annual",
    status = "final",
    landlord = unname(who),
    disposal_type = tolower(dat[["Disposal Type"]]),
    disposal_group = dat[["Disposal Detail Tier 1"]],
    disposal_scheme = dat[["Disposal Detail Tier 2"]],
    disposal_detail = dat[["Disposal Detail Tier 3"]],
    value = suppressWarnings(as.numeric(gsub(",", "", dat$Units, fixed = TRUE))),
    stringsAsFactors = FALSE
  )
  # Sales the publisher could not place in an authority carry no code.
  unplaced <- !grepl("^[EWSN][0-9]{8}$", out$la_code)
  out$la_code[unplaced] <- NA_character_
  out$la_name[unplaced] <- "Unknown local authority"
  # The publisher leaves the name blank for some newer authorities.
  blank <- is.na(out$la_name) & !is.na(out$la_code)
  if (any(blank)) {
    lk <- sh_extdata("la_lookup.csv")
    out$la_name[blank] <- lk$la_name[match(out$la_code[blank], lk$la_code)]
  }
  out <- out[out$landlord %in% landlord & out$disposal_type %in% type, , drop = FALSE]
  if (!is.null(years)) {
    check_years_found(years, out$year_start, "sales")
    out <- out[out$year_start %in% years, , drop = FALSE]
  }

  if (cur && nrow(out)) {
    # The publisher's current codes stop short of the latest mergers.
    now <- current_codes(out$la_code, out$la_name)
    out$la_code <- now$code
    out$la_name <- now$name
    by <- c("la_code", "year_start", "landlord", "disposal_type", "disposal_group",
            "disposal_scheme", "disposal_detail")
    key <- do.call(paste, c(out[by], sep = "\r"))
    f <- factor(key, levels = unique(key))
    res <- out[match(levels(f), key), , drop = FALSE]
    res$value <- as.numeric(rowsum(out$value, f, reorder = TRUE))
    out <- res
  }
  rownames(out) <- NULL
  set_provenance(tibble::as_tibble(out), "Social housing sales and demolitions open data",
                 got$url, got$retrieved)
}
