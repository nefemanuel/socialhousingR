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
#' @param geography `"as_published"` keeps the authority that reported.
#'   `"current"` adds figures into the current authorities given in the
#'   file.
#' @param file Path to a copy of the CSV. If `NULL` it is downloaded from
#'   GOV.UK and cached.
#' @param refresh Download again even if a cached copy exists.
#'
#' @return A tibble with the standard identifying columns, then
#'   `landlord`, `disposal_type`, `disposal_group`, `disposal_scheme`,
#'   `disposal_detail` and `value` (number of dwellings).
#' @examples
#' \dontrun{
#' # Right to Buy sales of council homes in each area since 1980-81
#' rtb <- sh_sales(landlord = "local_authority", type = "sale")
#' rtb[rtb$disposal_scheme == "Right to Buy", ]
#' }
#' @details
#' About one sale in ten in the published file is not assigned to a local
#' authority, mostly before 2000. Those rows are kept so that national
#' totals are right: they have `la_code` `NA` and `la_name`
#' `"Unknown local authority"`.
#'
#' @seealso [sh_live_table()] for quarterly Right to Buy sales.
#' @export
sh_sales <- function(landlord = c("local_authority", "housing_association"),
                     type = c("sale", "demolition"), years = NULL,
                     geography = c("as_published", "current"),
                     file = NULL, refresh = FALSE) {
  landlord <- arg_match(landlord, multiple = TRUE)
  type <- arg_match(type, multiple = TRUE)
  geography <- arg_match(geography)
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
                     "x" = "Missing: {.val {miss}}."),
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
      cli::cli_abort("The sales file has no current-authority columns, so {.code geography = \"current\"} is not available.")
    }
  }

  out <- data.frame(
    nation = "England",
    la_code = if (cur) dat$LAD24CD else dat$LA_Code,
    la_name = if (cur) dat$LAD24NM else sub("\\s+UA$", "", dat$LA_Name),
    year = year,
    year_label = year_label(year),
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
    check_years_found(years, out$year, "sales")
    out <- out[out$year %in% years, , drop = FALSE]
  }

  if (cur && nrow(out)) {
    by <- c("la_code", "year", "landlord", "disposal_type", "disposal_group",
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
