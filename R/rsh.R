#' Housing association stock, rents, sales and empty homes by area
#'
#' Reads the Regulator of Social Housing's local authority trend tool,
#' which draws on the Statistical Data Return every housing association
#' (private registered provider) makes each year. It gives, for every
#' local authority area in England at 31 March from 2017, the homes
#' housing associations own by type, how many fail the Decent Homes
#' Standard, average weekly rents, sales, and empty homes.
#'
#' This is the fullest open source on housing associations by area.
#' Figures count homes located in the area, whoever owns them, so a
#' landlord based elsewhere is counted where its homes are.
#'
#' @param measures Plain names such as `"ha_social_stock"` or
#'   `"ha_rent_net"`, typed loosely. Leave it out to list the measures
#'   there are. `"all"` returns every one.
#' @param years Financial years to keep, given as the starting year: the
#'   position at 31 March 2026 is `2025` (2025-26).
#' @param level `"la"` for local authority areas (the default),
#'   `"region"` or `"england"`. `"landlord"` gives one row for each
#'   housing association in each area, for the latest year only; see the
#'   section below.
#' @param file Path to a copy of the workbook. If `NULL` it is downloaded
#'   from GOV.UK and cached.
#' @param refresh Download again even if a cached copy exists.
#'
#' @return With no `measures`, a tibble listing every measure: `name`,
#'   `label`, `unit` and `note`. No file is read.
#'
#'   Otherwise a tibble with the standard identifying columns and one column
#'   per measure. `sh_notes()` gives the meaning of each, with the
#'   Regulator's own column name in brackets.
#'
#' @section By landlord:
#' `level = "landlord"` reads the Regulator's geographic look-up tool: the
#' homes each housing association owns in each local authority area at
#' the latest 31 March, about 10,000 rows for 1,200 landlords. Seven
#' stock measures are available this way: `ha_social_stock`,
#' `ha_general_needs`, `ha_general_needs_bedspaces`,
#' `ha_supported_housing`, `ha_older_people_housing`,
#' `ha_low_cost_home_ownership` and `ha_nondecent_homes`. The result has
#' `landlord_name`, `landlord_code` (the Regulator's registration number)
#' and `landlord_size` (large providers own 1,000 homes or more). Rents
#' by landlord and earlier years are in the Regulator's full data
#' release, which this package does not read.
#'
#' @details
#' Stock counts cover all providers. Rents, sales and vacancies come
#' from the longer return made by large providers (those owning 1,000
#' homes or more), which own about 95 per cent of the stock; the notes
#' on each measure say so. Two rates are worked out for convenience:
#' `ha_vacancy_rate` (vacant general needs homes as a percentage of
#' large providers' general needs homes) and `ha_nondecent_share`
#' (units failing the Decent Homes Standard as a percentage of rental
#' stock).
#'
#' The Regulator publishes a new workbook each October on a new page. If
#' the package has not caught up, download the latest "trend look-up
#' tool" from the Regulator's statistics pages and pass it with `file`.
#'
#' @seealso [sh_stock()] and [sh_rents()] for the older live tables,
#'   which go back to 1997 but stopped in 2022-23 for rents.
#' @examples
#' \dontshow{
#' # Run on the bundled sample, so that this page is checked without a download.
#' old <- options(socialhousingR.use_samples = TRUE)
#' if (requireNamespace("readxl", quietly = TRUE)) {
#'   x <- sh_rsh("rent net", level = "england")
#'   stopifnot(x$ha_rent_net[x$year == 2025] == 121.72)
#' }
#' options(old)
#' }
#' # What can be asked for? Nothing is downloaded for the list.
#' sh_rsh()
#' @examplesIf interactive()
#' # 1. The four years of rent cuts. From April 2016 social landlords had to cut
#' # rents by 1 per cent a year for four years (Welfare Reform and Work Act
#' # 2016). The Regulator's England average for general needs net rent falls
#' # from 96.61 pounds a week at 31 March 2017 to 94.25 at 31 March 2020, then
#' # rises to 121.72 by 31 March 2026.
#' rent <- sh_rsh("rent net", level = "england")
#' rent[, c("year_label", "ha_rent_net")]
#'
#' # 2. Housing association rents and empty homes in two boroughs
#' ha <- sh_rsh(c("social stock", "rent net", "vacancy rate"))
#' two <- sh_areas(ha, la = c("Hackney", "Islington"))
#' two[, c("la_name", "year_label", "ha_social_stock", "ha_rent_net", "ha_vacancy_rate")]
#'
#' # 3. Regions against each other, then a chart and a map
#' sh_rsh("rent net", level = "region", years = 2025)[, c("la_name", "ha_rent_net")]
#' sh_plot(ha, la = c("Leeds", "Manchester"), measure = "ha_rent_net")
#' sh_map(ha, measure = "ha_rent_net", year = 2025, region = "London")
#'
#' # What a measure covers, with the Regulator's own column name
#' sh_notes(ha)
#'
#' # Every measure at once
#' sh_rsh("all", years = 2025)
#' @export
sh_rsh <- function(measures = NULL, years = NULL, level = c("la", "region", "england", "landlord"),
                   file = NULL, refresh = FALSE) {
  if (is.null(measures)) return(rsh_measures_list())
  if (identical(tolower(measures), "all")) measures <- rsh_spec()$name
  level <- arg_match(level)
  years <- check_years(years)
  check_flag(refresh, "refresh")
  if (level == "landlord") return(rsh_landlords(measures, years, file, refresh))
  spec <- rsh_spec()
  if (!is.null(measures)) {
    squashed <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(measures))))
    squashed <- ifelse(squashed %in% spec$name, squashed, paste0("ha_", squashed))
    bad <- measures[!squashed %in% spec$name]
    if (length(bad)) {
      near <- near_matches(gsub("[^a-z0-9]+", "_", tolower(bad)), spec$name, 4)
      cli::cli_abort(c(
        "{.val {bad}} {?is/are} not in the Regulator's local authority data.",
        "i" = if (length(near)) "Did you mean {.val {near}}?",
        "i" = "{.code sh_rsh()} lists all {nrow(spec)} measures."
      ), class = "socialhousingR_bad_argument")
    }
    measures <- squashed
  } else {
    measures <- spec$name
  }

  check_installed("readxl", reason = "to read the Regulator's workbook.")
  if (is.null(file)) {
    got <- sh_fetch("rsh", refresh = refresh)
  } else {
    check_file(file)
    got <- list(path = file, url = NA_character_, retrieved = as.Date(file.info(file)$mtime))
  }
  sheets <- read_guard(readxl::excel_sheets(got$path), got$path, "the Regulator's trend workbook")
  ysheets <- grep("^Y_[0-9]+$", sheets, value = TRUE)
  visible <- grep("trend tool ([0-9]{4})-([0-9]{2})", sheets, value = TRUE)
  if (!length(ysheets) || !length(visible)) {
    cli::cli_abort(c(
      "This is not the Regulator's local authority trend workbook.",
      "i" = "It should be the file named {.file PRP_LA_TREND_TOOL_...xlsx}."
    ), class = "socialhousingR_wrong_file")
  }
  first <- as.integer(sub(".*trend tool ([0-9]{4})-.*", "\\1", visible[1]))
  ysheets <- ysheets[order(as.integer(sub("Y_", "", ysheets)))]

  raw_spec <- spec[!is.na(spec$position), , drop = FALSE]
  pieces <- lapply(seq_along(ysheets), function(i) {
    d <- suppressMessages(readxl::read_excel(got$path, sheet = ysheets[i], col_types = "text"))
    d <- as.data.frame(d[, seq_len(min(ncol(d), 33L))], stringsAsFactors = FALSE)
    if (ncol(d) < 33L || !grepl("^LA code$", names(d)[1], ignore.case = TRUE) ||
        !grepl("DHS", names(d)[10]) || !grepl("vac", names(d)[33], ignore.case = TRUE)) {
      cli::cli_abort(c(
        "Sheet {.val {ysheets[i]}} of the Regulator's workbook is not laid out as expected.",
        "i" = "The layout may have changed in a new release. Please report it."
      ), class = "socialhousingR_layout_error")
    }
    heads <- names(d)
    vals <- lapply(raw_spec$position, function(p) suppressWarnings(as.numeric(d[[p]])))
    names(vals) <- raw_spec$name
    list(ids = data.frame(code = d[[1]], name = d[[2]], at = first + i - 1L,
                          stringsAsFactors = FALSE),
         vals = as.data.frame(vals, stringsAsFactors = FALSE), heads = heads)
  })
  ids <- do.call(rbind, lapply(pieces, `[[`, "ids"))
  vals <- do.call(rbind, lapply(pieces, `[[`, "vals"))
  ratio <- function(a, b) ifelse(!is.na(b) & b > 0, 100 * a / b, NA_real_)
  vals$ha_vacancy_rate <- ratio(vals$ha_vacant_total, vals$ha_large_provider_general_needs)
  vals$ha_nondecent_share <- ratio(vals$ha_nondecent_homes, vals$ha_rental_stock)

  is_la <- grepl("^E0[6-9][0-9]{6}$", ids$code)
  is_eng <- ids$code == "England"
  keep <- switch(level, la = is_la, england = is_eng, region = !is_la & !is_eng)
  year <- ids$at - 1L
  out <- data.frame(
    nation = "England",
    la_code = ifelse(is_la, ids$code, NA_character_),
    la_name = ids$name,
    year = year, year_label = year_label(year),
    period_start = fy_start(year), period_end = fy_end(year),
    frequency = "annual", status = "final",
    stringsAsFactors = FALSE
  )
  out <- cbind(out, vals[measures])[keep, , drop = FALSE]
  if (!is.null(years)) {
    check_years_found(years, out$year, "the Regulator's data")
    out <- out[out$year %in% years, , drop = FALSE]
  }
  out <- out[order(out$la_name, out$year), , drop = FALSE]
  rownames(out) <- NULL

  last_heads <- pieces[[length(pieces)]]$heads
  s <- spec[match(measures, spec$name), , drop = FALSE]
  notes <- data.frame(
    name = s$name,
    code = ifelse(is.na(s$position), NA_character_, last_heads[s$position]),
    meaning = trimws(paste0(s$label, ", at 31 March. Homes owned by private registered providers ",
                            "(housing associations) in the area. ", ifelse(is.na(s$note), "", s$note))),
    stringsAsFactors = FALSE
  )
  out <- set_notes(tibble::as_tibble(out), notes)
  set_provenance(out, "Regulator of Social Housing Statistical Data Return (local authority trend tool)",
                 got$url, got$retrieved)
}

# The measures, as sh_rsh() returns them with no measures.
rsh_measures_list <- function() {
  s <- rsh_spec()
  tibble::tibble(name = s$name, label = s$label, unit = s$unit, note = s$note)
}

rsh_spec <- function() {
  s <- sh_extdata("rsh_measures.csv")
  s$position <- as.integer(s$position)
  rbind(s, data.frame(
    position = NA_integer_,
    name = c("ha_vacancy_rate", "ha_nondecent_share"),
    label = c("Vacant general needs homes as a percentage of large providers' general needs homes",
              "Units failing the Decent Homes Standard as a percentage of rental stock"),
    unit = "percent",
    note = c("Calculated by socialhousingR: 100 * ha_vacant_total / ha_large_provider_general_needs.",
             "Calculated by socialhousingR: 100 * ha_nondecent_homes / ha_rental_stock."),
    stringsAsFactors = FALSE
  ))
}


# One row per housing association and area, from the Regulator's
# geographic look-up tool.
rsh_landlords <- function(measures, years, file, refresh, call = rlang::caller_env()) {
  cols <- c(ha_social_stock = "^Total Social Stock$", ha_general_needs = "GN_SC_Own$",
            ha_general_needs_bedspaces = "GN_BSp_Own$", ha_supported_housing = "Sup_Own$",
            ha_older_people_housing = "HOP_Own$", ha_nondecent_homes = "DHS_Fails$",
            ha_low_cost_home_ownership = "LCHO.*Own$")
  squashed <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(measures))))
  everything <- identical(squashed, "all") || setequal(squashed, rsh_spec()$name)
  squashed <- ifelse(squashed %in% names(cols), squashed, paste0("ha_", squashed))
  if (everything) {
    squashed <- names(cols)
    measures <- squashed
  }
  bad <- measures[!squashed %in% names(cols)]
  if (length(bad)) {
    cli::cli_abort(c(
      "{.val {bad}} {?is/are} not published by landlord.",
      "i" = "By landlord there {?is/are}: {.val {names(cols)}}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  check_installed("readxl", reason = "to read the Regulator's workbook.")
  if (is.null(file)) {
    got <- sh_fetch("rsh_landlords", refresh = refresh)
  } else {
    check_file(file)
    got <- list(path = file, url = NA_character_, retrieved = as.Date(file.info(file)$mtime))
  }
  sheets <- read_guard(readxl::excel_sheets(got$path), got$path, "the Regulator's geographic look-up tool")
  sheet <- grep("^SDR[0-9]{2}_STOCK_BY_LA$", sheets, value = TRUE)
  if (length(sheet) != 1L) {
    cli::cli_abort(c(
      "This is not the Regulator's geographic look-up tool.",
      "i" = "It should be the file named {.file GEO_PRP_TOOL_...xlsx}."
    ), class = "socialhousingR_wrong_file", call = call)
  }
  march <- 2000L + as.integer(sub("^SDR([0-9]{2})_.*$", "\\1", sheet))
  year <- march - 1L
  if (!is.null(years) && !year %in% years) {
    cli::cli_abort(c(
      "Figures by landlord are published for the latest year only: {year_label(year)}.",
      "i" = "Leave {.arg years} out."
    ), class = "socialhousingR_no_data", call = call)
  }
  d <- as.data.frame(suppressMessages(readxl::read_excel(got$path, sheet = sheet, col_types = "text")),
                     stringsAsFactors = FALSE)
  need <- c("RP_Name", "RP_Code", "RP_Type", "LA_Nm", "LA_Code")
  where <- vapply(cols[squashed], function(rx) { i <- grep(rx, names(d)); if (length(i) == 1L) i else NA_integer_ }, integer(1))
  if (!all(need %in% names(d)) || anyNA(where)) {
    cli::cli_abort(c(
      "The layout of the Regulator's geographic look-up tool has changed.",
      "i" = "Please report this, saying which file you used."
    ), class = "socialhousingR_layout_error", call = call)
  }
  d <- d[!is.na(d$RP_Type) & d$RP_Type != "Region" & grepl("^E[0-9]{8}$", d$LA_Code), , drop = FALSE]
  out <- tibble::tibble(
    nation = "England", la_code = d$LA_Code, la_name = trimws(d$LA_Nm), year = year,
    year_label = year_label(year), period_start = as.Date(paste0(march, "-03-31")),
    period_end = as.Date(paste0(march, "-03-31")), frequency = "annual", status = "final",
    landlord_name = trimws(d$RP_Name), landlord_code = trimws(d$RP_Code), landlord_size = tolower(d$RP_Type)
  )
  for (m in squashed) out[[m]] <- suppressWarnings(as.numeric(d[[where[[m]]]]))
  spec <- rsh_spec()
  notes <- data.frame(
    name = squashed, code = names(d)[where],
    meaning = paste0(spec$label[match(squashed, spec$name)],
                     ", owned by this housing association in the area."),
    stringsAsFactors = FALSE)
  out <- set_notes(out, notes)
  set_provenance(out, "Regulator of Social Housing Statistical Data Return (geographic look-up tool)",
                 got$url, got$retrieved)
}
