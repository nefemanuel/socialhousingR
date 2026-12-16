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
#'   `"ha_social_rent_net"`, typed loosely. Leave it out to list the measures
#'   there are. `"all"` returns every one.
#' @param years Financial years to keep, given as the starting year: the
#'   position at 31 March 2026 is `2025` (2025-26).
#' @param level `"la"` for local authority areas (the default),
#'   `"region"` or `"england"`. `"landlord"` gives one row for each
#'   housing association in each area; see the section below.
#' @param geography `"as_published"` (the default) keeps the area codes the
#'   Regulator uses. `"latest"` gives each area the code it has in the
#'   other sources on their latest boundaries, so the tables join on
#'   `la_code`. The Regulator publishes every year on one set of areas, so
#'   boundaries of an earlier year are not available.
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
#' `level = "landlord"` gives one row for each housing association in
#' each local authority area, about 10,000 rows a year for 1,200
#' landlords. The result has `landlord_name`, `landlord_code` (the
#' Regulator's registration number) and `landlord_size` (large providers
#' own 1,000 homes or more).
#'
#' * **Stock**, from the Regulator's geographic look-up tool, for each
#'   year from 2019-20 (31 March 2020): `ha_social_stock`,
#'   `ha_general_needs`, `ha_general_needs_bedspaces`,
#'   `ha_supported_housing`, `ha_older_people_housing`,
#'   `ha_low_cost_home_ownership` and `ha_nondecent_homes`. With no
#'   `years` the latest year is returned; ask for `years = 2019:2025` and
#'   each year's file is fetched and kept.
#' * **Rents**, from the Regulator's full data release, for the latest
#'   year and large providers only: `ha_social_rent_net`, `ha_social_service_charge`
#'   and `ha_social_rent_units` (the general needs homes the averages cover).
#'   An average rent of zero in the published file means no homes, and
#'   is returned as `NA`. Rents by bedroom size, and for supported
#'   housing and Affordable Rent, are in the same file and not read.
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
#'   stopifnot(x$ha_social_rent_net[x$year_start == 2025] == 121.72)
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
#' rent[, c("year", "ha_social_rent_net")]
#'
#' # 2. Housing association rents and empty homes in two boroughs
#' ha <- sh_rsh(c("social stock", "rent net", "vacancy rate"))
#' two <- sh_areas(ha, la = c("Hackney", "Islington"))
#' two[, c("la_name", "year", "ha_social_stock", "ha_social_rent_net", "ha_vacancy_rate")]
#'
#' # 3. Regions against each other, then a chart and a map
#' sh_rsh("rent net", level = "region", years = 2025)[, c("la_name", "ha_social_rent_net")]
#' sh_plot(ha, la = c("Leeds", "Manchester"), variable = "ha_social_rent_net")
#' sh_map(ha, variable = "ha_social_rent_net", year = 2025, region = "London")
#'
#' # What a measure covers, with the Regulator's own column name
#' sh_notes(ha)
#'
#' # Every measure at once
#' sh_rsh("all", years = 2025)
#' @export
sh_rsh <- function(measures = NULL, years = NULL, level = c("la", "region", "england", "landlord"),
                   geography = "as_published", file = NULL, refresh = FALSE) {
  if (is.null(measures) || is_blank(measures)) return(rsh_measures_list())
  if (identical(tolower(measures), "all")) measures <- rsh_spec()$name
  level <- arg_match(level)
  years <- check_years(years)
  check_flag(refresh, "refresh")
  latest <- rsh_geography(geography)
  if (level == "landlord") {
    out <- rsh_landlords(measures, years, file, refresh)
    if (latest) out$la_code <- current_codes(out$la_code)
    return(out)
  }
  spec <- rsh_spec()
  if (!is.null(measures)) {
    squashed <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(measures))))
    squashed <- rsh_old_names(squashed)
    squashed <- ifelse(squashed %in% spec$name, squashed, paste0("ha_", squashed))
    squashed <- rsh_old_names(squashed)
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
        layout_hint()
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
    year_start = year, year = fy_label(year),
    period_start = fy_start(year), period_end = fy_end(year),
    frequency = "annual", status = "final",
    stringsAsFactors = FALSE
  )
  out <- cbind(out, vals[measures])[keep, , drop = FALSE]
  if (!is.null(years)) {
    check_years_found(years, out$year_start, "Regulator of Social Housing")
    out <- out[out$year_start %in% years, , drop = FALSE]
  }
  if (latest && level == "la") {
    now <- current_codes(out$la_code, out$la_name)
    out$la_code <- now$code
    out$la_name <- now$name
  }
  out <- out[order(out$la_name, out$year_start), , drop = FALSE]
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

# TRUE for the latest boundaries, FALSE for the Regulator's own codes. The
# Regulator publishes all years on one set of areas, so a year is refused.
rsh_geography <- function(geography, call = rlang::caller_env()) {
  if (is.null(geography) || identical(geography, "as_published")) return(FALSE)
  if (is.character(geography) && length(geography) == 1L && tolower(geography) %in% c("latest", "current")) return(TRUE)
  cli::cli_abort(c(
    "{.arg geography} must be {.val as_published} or {.val latest} for the Regulator's data.",
    "i" = "The Regulator publishes every year on one set of areas, so the boundaries of an earlier year are not available."
  ), class = "socialhousingR_bad_argument", call = call)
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


# One row per housing association and area: stock from the Regulator's
# geographic look-up tool (one file a year), rents from its full data
# release (latest year).
rsh_landlord_cols <- c(ha_social_stock = "^Total Social Stock$", ha_general_needs = "GN_SC_Own$",
                       ha_general_needs_bedspaces = "GN_BSp_Own$", ha_supported_housing = "Sup_Own$",
                       ha_older_people_housing = "HOP_Own$", ha_nondecent_homes = "DHS_Fails$",
                       ha_low_cost_home_ownership = "LCHO.*Own$")
rsh_landlord_rents <- c(ha_social_rent_units = "Total units/bedspaces .* - All units$",
                        ha_social_rent_net = "Average weekly NET rent .* - All units$",
                        ha_social_service_charge = "Average service charge eligible .* - All units$")

rsh_landlords <- function(measures, years, file, refresh, call = rlang::caller_env()) {
  stock_names <- names(rsh_landlord_cols); rent_names <- names(rsh_landlord_rents)
  squashed <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(trimws(measures))))
  everything <- identical(squashed, "all") || setequal(squashed, rsh_spec()$name)
  squashed <- rsh_old_names(squashed)
  squashed <- ifelse(squashed %in% c(stock_names, rent_names), squashed, paste0("ha_", squashed))
  squashed <- rsh_old_names(squashed)
  if (everything) {
    squashed <- c(stock_names, if (is.null(file)) rent_names)
    measures <- squashed
  }
  bad <- measures[!squashed %in% c(stock_names, rent_names)]
  if (length(bad)) {
    cli::cli_abort(c(
      "{.val {bad}} {?is/are} not published by landlord.",
      "i" = "By landlord there {?is/are}: {.val {c(stock_names, rent_names)}}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  check_installed("readxl", reason = "to read the Regulator's workbooks.")
  want_stock <- intersect(squashed, stock_names)
  want_rent <- intersect(squashed, rent_names)

  read_geo <- function(got) {
    sheets <- read_guard(readxl::excel_sheets(got$path), got$path, "the Regulator's geographic look-up tool")
    sheet <- grep("^SDR[0-9]{2}_STOCK_BY_LA$", sheets, value = TRUE)
    if (length(sheet) != 1L) {
      cli::cli_abort(c(
        "This is not the Regulator's geographic look-up tool.",
        "i" = "It should be the file named {.file GEO_PRP_TOOL_...xlsx}."
      ), class = "socialhousingR_wrong_file", call = call)
    }
    march <- 2000L + as.integer(sub("^SDR([0-9]{2})_.*$", "\\1", sheet))
    d <- as.data.frame(suppressMessages(readxl::read_excel(got$path, sheet = sheet, col_types = "text")),
                       stringsAsFactors = FALSE)
    need <- c("RP_Name", "RP_Code", "RP_Type", "LA_Nm", "LA_Code")
    where <- vapply(rsh_landlord_cols, function(rx) { i <- grep(rx, names(d)); if (length(i) == 1L) i else NA_integer_ }, integer(1))
    if (!all(need %in% names(d)) || anyNA(where)) {
      cli::cli_abort(c(
        "The layout of the Regulator's geographic look-up tool has changed.",
        "i" = "Please report this, saying which file you used."
      ), class = "socialhousingR_layout_error", call = call)
    }
    d <- d[!is.na(d$RP_Type) & d$RP_Type != "Region" & grepl("^E[0-9]{8}$", d$LA_Code), , drop = FALSE]
    out <- tibble::tibble(
      nation = "England", la_code = d$LA_Code, la_name = trimws(d$LA_Nm), year_start = march - 1L,
      year = fy_label(march - 1L), period_start = as.Date(paste0(march, "-03-31")),
      period_end = as.Date(paste0(march, "-03-31")), frequency = "annual", status = "final",
      landlord_name = trimws(d$RP_Name), landlord_code = trimws(d$RP_Code), landlord_size = tolower(d$RP_Type)
    )
    for (m in stock_names) out[[m]] <- suppressWarnings(as.numeric(d[[where[[m]]]]))
    list(data = out, codes = stats::setNames(names(d)[where], stock_names))
  }

  if (!is.null(file)) {
    check_file(file)
    gots <- list(list(path = file, url = NA_character_, retrieved = as.Date(file.info(file)$mtime)))
  } else if (is.null(years)) {
    gots <- list(sh_fetch("rsh_landlords", refresh = refresh))
  } else {
    gots <- lapply(sort(unique(years)) + 1L, function(m) sh_fetch_year("rsh_landlords", m, refresh))
  }
  parts <- lapply(gots, read_geo)
  out <- do.call(rbind, lapply(parts, `[[`, "data"))
  if (!is.null(years)) {
    if (!any(out$year_start %in% years)) {
      cli::cli_abort(c(
        "This file holds {fy_label(unique(out$year_start))}, not {fy_label(years)}.",
        "i" = "Leave {.arg file} out to fetch each year's file."
      ), class = "socialhousingR_no_data", call = call)
    }
    out <- out[out$year_start %in% years, , drop = FALSE]
  }
  codes <- parts[[length(parts)]]$codes
  latest <- max(out$year_start)

  if (length(want_rent)) {
    if (!is.null(file)) {
      cli::cli_abort(c(
        "Rents by landlord come from a second file, the Regulator's full data release.",
        "i" = "Leave {.arg file} out, or ask for stock measures only."
      ), class = "socialhousingR_bad_argument", call = call)
    }
    rel <- sh_fetch("rsh_release", refresh = refresh)
    sheets <- read_guard(readxl::excel_sheets(rel$path), rel$path, "the Regulator's full data release")
    sheet <- grep("^SDR[0-9]{2}_RENTS_COMB_GN$", sheets, value = TRUE)
    if (length(sheet) != 1L) {
      cli::cli_abort(c(
        "The layout of the Regulator's full data release has changed.",
        "i" = "Please report this. Stock by landlord is not affected."
      ), class = "socialhousingR_layout_error", call = call)
    }
    r_year <- 2000L + as.integer(sub("^SDR([0-9]{2})_.*$", "\\1", sheet)) - 1L
    r <- as.data.frame(suppressMessages(readxl::read_excel(rel$path, sheet = sheet, skip = 3, col_types = "text")),
                       stringsAsFactors = FALSE)
    where <- vapply(rsh_landlord_rents, function(rx) { i <- grep(rx, names(r)); if (length(i) == 1L) i else NA_integer_ }, integer(1))
    id <- c(grep("registration number", names(r))[1], grep("^LA code$", names(r))[1])
    if (anyNA(where) || anyNA(id)) {
      cli::cli_abort(c(
        "The layout of the Regulator's full data release has changed.",
        "i" = "Please report this. Stock by landlord is not affected."
      ), class = "socialhousingR_layout_error", call = call)
    }
    key_r <- paste(trimws(r[[id[1]]]), r[[id[2]]])
    key_o <- paste(out$landlord_code, out$la_code)
    m <- match(key_o, key_r)
    for (nm in rent_names) {
      v <- suppressWarnings(as.numeric(r[[where[[nm]]]]))[m]
      v[out$year_start != r_year] <- NA_real_
      # Averages over no homes are published as 0; they are not rents.
      if (nm != "ha_social_rent_units") v[!is.na(v) & v == 0] <- NA_real_
      out[[nm]] <- v
    }
    codes <- c(codes, stats::setNames(sub("^Combined general needs - ", "", names(r)[where]), rent_names))
    if (any(out$year_start != r_year)) {
      cli::cli_inform(c("i" = "Rents by landlord are read for {fy_label(r_year)} only; other years are {.code NA}."))
    }
  }
  out <- out[c(names(out)[1:12], squashed)]
  spec <- rsh_spec()
  label <- spec$label[match(squashed, spec$name)]
  label[squashed == "ha_social_rent_units"] <- "General needs homes the rent figures cover"
  label[squashed == "ha_social_rent_net"] <- "General needs social rent: average weekly net rent"
  label[squashed == "ha_social_service_charge"] <- "General needs social rent: average weekly service charge eligible for benefit"
  notes <- data.frame(
    name = squashed, code = unname(codes[squashed]),
    meaning = paste0(label, ", for this housing association in the area.",
                     ifelse(squashed %in% rent_names, " Large providers only.", "")),
    stringsAsFactors = FALSE)
  out <- set_notes(out, notes)
  got <- gots[[length(gots)]]
  set_provenance(out, "Regulator of Social Housing Statistical Data Return (geographic look-up tool)",
                 got$url, got$retrieved)
}

# Names used before December 2026, so that older code still runs.
rsh_old_names <- function(x) {
  old <- c(ha_rent_net = "ha_social_rent_net", ha_rent_formula = "ha_social_rent_formula",
           ha_rent_gross = "ha_social_rent_gross", ha_rent_units = "ha_social_rent_units",
           ha_service_charge = "ha_social_service_charge",
           ha_supported_rent_net = "ha_supported_social_rent_net",
           ha_supported_rent_formula = "ha_supported_social_rent_formula",
           ha_supported_rent_gross = "ha_supported_social_rent_gross",
           ha_supported_rent_units = "ha_supported_social_rent_units",
           ha_supported_service_charge = "ha_supported_social_service_charge",
           ha_affordable_rent = "ha_affordable_rent_gross",
           ha_supported_affordable_rent = "ha_supported_affordable_rent_gross")
  hit <- x %in% names(old)
  x[hit] <- unname(old[x[hit]])
  x
}
