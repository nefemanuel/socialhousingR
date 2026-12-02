#' Local authority revenue outturn for England
#'
#' Reads the Revenue Outturn multi-year data set published by the
#' Ministry of Housing, Communities and Local Government. It covers
#' 2017-18 onwards and holds every line of the Revenue Outturn forms. By
#' default `sh_revenue()` returns form RO4, which has General Fund housing
#' services and the Housing Revenue Account.
#'
#' Figures are annual, in thousands of pounds, in cash terms. There are no
#' monthly or quarterly outturn figures in this source.
#'
#' @section Whose housing:
#' Housing Revenue Account lines describe the council's own housing and
#' are labelled `"local_authority"`. General Fund housing lines
#' (homelessness, housing benefit, private sector renewal and so on) are
#' services for the whole area and are labelled `"area"`. Lines on other
#' forms are labelled `"not_applicable"`.
#'
#' @section Missing values and totals:
#' A blank cell means no figure was returned. Authorities that did not
#' submit are kept, with `status = "not submitted"` and missing values.
#' The publisher's England and class totals include estimates for
#' authorities that did not submit, so they can be larger than the sum of
#' the rows. They are left out unless `totals = TRUE`.
#'
#' @section Boundaries:
#' `geography = "latest"` adds districts together into current local
#' authority districts using [sh_la_lookup()]. Spending by a county
#' council that was abolished is not shared out among the new unitary
#' authorities, so it is right for housing lines, which counties rarely
#' report, and wrong for services that counties ran.
#'
#' @param measures What to return: plain names such as
#'   `"supporting_people_net"` (see [sh_find()]), or the publisher's item
#'   names such as `"RO4_hraexprepair_net_tot_cst"`. `NULL` returns every
#'   item on the chosen `form`.
#' @param years Integer vector of financial years by their starting year
#'   (`2024` for 2024-25). `NULL` returns all years.
#' @param form Forms to return when `measures` is `NULL`: any of `"RO4"`
#'   (default), `"RO1"`, `"RO2"`, `"RO3"`, `"RO5"`, `"RO6"`, `"RS"`,
#'   `"RSX"`, `"RG"`, `"TSR"`.
#' @param authorities `"housing"` (default) keeps unitary authorities,
#'   shire districts, metropolitan districts and London boroughs.
#'   `"all"` also keeps counties, police, fire, parks, waste, combined
#'   authorities and the Greater London Authority.
#' @param totals Keep the publisher's England and class total rows.
#'   Requires `geography = "as_published"`.
#' @inheritParams sh_lahs
#' @param file Optional path to a copy of the multi-year CSV. When `NULL`
#'   the file is downloaded and cached.
#'
#' @return A tibble with the standard identifying columns plus `la_class`
#'   and `la_subclass`.
#' @examplesIf interactive()
#' # What did each council spend on temporary accommodation last year?
#' ta <- sh_revenue("ta_subtotal_gross")
#' latest <- ta[ta$year_start == max(ta$year_start), ]
#' head(latest[order(-latest$ta_subtotal_gross), c("la_name", "year", "ta_subtotal_gross")], 10)
#'
#' # Find a line of the return, then ask for it
#' sh_find("bed and breakfast", source = "revenue")
#'
#' # Everything on the housing form, long, without empty rows
#' sh_revenue(format = "long", drop = "missing")
#' @export
sh_revenue <- function(measures = NULL, years = NULL, form = "RO4",
                       authorities = c("housing", "all"),
                       geography = "as_published",
                       format = c("wide", "long"),
                       drop = c("not_applicable", "none", "missing"),
                       totals = FALSE, names = c("auto", "plain", "code"),
                       file = NULL, refresh = FALSE) {
  geo <- check_geography(geography)
  if (geo$regroup) return(regroup_call(geo))
  geography <- geo$mode
  outturn_table(revenue_spec(), measures, years, form, items = "all",
                arg_match(authorities), geography, arg_match(format),
                arg_match(drop), totals, file, refresh, names = arg_match(names))
}

#' Local authority capital outturn for England
#'
#' Reads the capital outturn time series published by the Ministry of
#' Housing, Communities and Local Government. It covers 2018-19 onwards
#' and holds every item of the Capital Outturn Return: capital spending
#' and receipts by service, how spending was financed, borrowing limits
#' and the Major Repairs Reserve. By default `sh_capital()` returns the
#' housing items.
#'
#' Figures are annual, in thousands of pounds, in cash terms.
#'
#' @section Whose housing:
#' Housing Revenue Account items and the Major Repairs Reserve describe
#' the council's own housing and are labelled `"local_authority"`. Other
#' housing items, including the totals that add the Housing Revenue
#' Account to General Fund housing, are labelled `"area"`.
#'
#' @section Totals:
#' The file has two England rows, one grossed for non-response and one
#' that also removes double counting between authorities. Both are left
#' out unless `totals = TRUE`.
#'
#' @inheritParams sh_revenue
#' @param measures Item names, such as `"EandR1_houshratot_exptot"`.
#'   `NULL` returns the items chosen by `items` and `form`.
#' @param items `"housing"` (default) returns items about housing, the
#'   Housing Revenue Account and the Major Repairs Reserve. `"all"`
#'   returns every item.
#' @param form Optional form names to keep, such as `"EandR1"`, `"FIN1"`,
#'   `"PRU1"` or `"MRR"`.
#' @param file Optional path to a copy of the time series CSV.
#' @return A tibble with the standard identifying columns plus `la_class`
#'   and `la_subclass`.
#' @examplesIf interactive()
#' # Capital spending on council housing in two boroughs
#' cap <- sh_capital("EandR1_houshratot_exptot", geography = "latest")
#' sh_compare(cap, c("Southwark", "Camden"), "EandR1_houshratot_exptot")
#'
#' # Find a line of the return by words
#' sh_find("new construction", source = "capital")
#' @export
sh_capital <- function(measures = NULL, years = NULL,
                       items = c("housing", "all"), form = NULL,
                       authorities = c("housing", "all"),
                       geography = "as_published",
                       format = c("wide", "long"),
                       drop = c("not_applicable", "none", "missing"),
                       totals = FALSE, names = c("auto", "plain", "code"),
                       file = NULL, refresh = FALSE) {
  geo <- check_geography(geography)
  if (geo$regroup) return(regroup_call(geo))
  geography <- geo$mode
  outturn_table(capital_spec(), measures, years, form, arg_match(items),
                arg_match(authorities), geography, arg_match(format),
                arg_match(drop), totals, file, refresh, names = arg_match(names))
}

# Revenue and capital outturn share a layout: identifying columns, then
# one column per form item. A spec names the columns for each source.
revenue_spec <- function() {
  list(
    id = "revenue", label = "revenue outturn",
    title = "Revenue Outturn multi-year data set (MHCLG)",
    cols = c(period = "year_ending", code = "ONS_code", lgf = "LA_LGF_code",
             name = "LA_name", status = "status", class = "LA_class",
             subclass = "LA_subclass"),
    housing = c("Unitary Authority", "Shire District", "Met District", "London"),
    landlord = revenue_landlord,
    is_housing = function(x) grepl("hous|hra", x, ignore.case = TRUE)
  )
}

capital_spec <- function() {
  list(
    id = "capital", label = "capital outturn",
    title = "Capital outturn time series (MHCLG)",
    cols = c(period = "PeriodCode", code = "ONS_Code", lgf = "LA_LGF_Code",
             name = "LA_Name", status = "Status", class = "LA_Class",
             subclass = "LA_Subclass"),
    housing = c("UA", "SD", "MD", "LB"),
    landlord = capital_landlord,
    is_housing = function(x) grepl("hous|hra|mrr", x, ignore.case = TRUE)
  )
}

outturn_table <- function(spec, variables, years, form, items, authorities,
                          geography, format, drop, totals, file, refresh,
                          names = "auto") {
  name_mode <- names
  variables <- check_names(variables, "measures")
  years <- check_years(years)
  check_flag(totals, "totals")
  check_flag(refresh, "refresh")
  if (totals && geography == "current") {
    cli::cli_abort("{.arg totals} cannot be combined with {.code geography = \"latest\"}.")
  }
  raw <- outturn_read(spec$id, file, refresh)
  dat <- raw$data
  low <- tolower(names(dat))
  ids <- spec$cols
  pos <- match(tolower(ids), low)
  if (anyNA(pos)) {
    cli::cli_abort(c(
      "The {spec$label} file does not have the expected columns.",
      "i" = "Missing: {.val {unname(ids[is.na(pos)])}}.",
      "i" = "The publisher may have changed the layout. Please report this."
    ), class = "socialhousingR_layout_error")
  }
  id_cols <- rlang::set_names(lapply(pos, function(i) dat[[i]]), names(ids))
  col <- function(nm) id_cols[[nm]]
  available <- names(dat)[-pos]

  status <- col("status")
  is_total <- tolower(status) == "total"
  keep <- if (totals) rep(TRUE, nrow(dat)) else !is_total
  if (authorities == "housing") {
    keep <- keep & (col("subclass") %in% spec$housing | (totals & is_total))
  }
  yr <- suppressWarnings(as.integer(substr(col("period"), 1, 4))) - 1L
  if (!is.null(years)) {
    check_years_found(years, yr, spec$label)
    keep <- keep & yr %in% years
  }

  variables <- tidy_measures(variables, spec$id)
  asked <- variables
  variables <- resolve_names(variables, spec$id)
  if (!is.null(variables)) {
    bad <- asked[!tolower(variables) %in% tolower(available)]
    if (length(bad)) {
      abort_unknown_measure(bad, paste("the", spec$label, "return"), spec$id)
    }
    vars <- available[match(tolower(variables), tolower(available))]
  } else {
    forms <- sub("_.*$", "", available)
    pick <- rep(TRUE, length(available))
    if (!is.null(form)) pick <- pick & toupper(forms) %in% toupper(form)
    if (items == "housing") pick <- pick & spec$is_housing(available)
    vars <- available[pick]
    if (length(vars) == 0L) {
      cli::cli_abort(c(
        "No items found for form{?s} {.val {form}}.",
        "i" = "Forms in the file: {.val {unique(forms)}}."
      ))
    }
  }

  if (!is.null(asked)) asked <- ifelse(tolower(asked) == tolower(vars), vars, asked)
  # Take only the requested columns: the file has thousands.
  yr <- yr[keep]
  status <- status[keep]
  parsed <- lapply(dat[vars], function(x) parse_values(x[keep]))
  not_sub <- tolower(status) == "not submitted"
  parsed <- lapply(parsed, function(p) {
    p$flag[is.na(p$value) & not_sub] <- "[not submitted]"
    p
  })

  idf <- data.frame(la_code = col("code")[keep], la_name = col("name")[keep],
                    year_start = yr, status = status, stringsAsFactors = FALSE)
  # A few bodies that are not councils are published without an ONS code.
  idf$la_code[!nzchar(idf$la_code) | tolower(idf$la_code) %in% c("n/a", "na")] <- NA_character_
  la_class <- col("class")[keep]
  la_subclass <- col("subclass")[keep]

  if (geography == "current") {
    lk <- sh_extdata("la_lookup.csv")
    m <- match(idf$la_code, lk$la_code)
    cur_code <- ifelse(is.na(m), idf$la_code, lk$current_code[m])
    cur_name <- ifelse(is.na(m), idf$la_name, lk$current_name[m])
    g <- paste(cur_code, idf$year_start, sep = "\r")
    last <- !duplicated(g, fromLast = TRUE)
    class_by_group <- rlang::set_names(la_class[last], g[last])
    sub_by_group <- rlang::set_names(la_subclass[last], g[last])
    agg <- lahs_aggregate(idf, parsed, cur_code, cur_name)
    idf <- agg$ids
    parsed <- agg$parsed
    g2 <- paste(idf$la_code, idf$year_start, sep = "\r")
    la_class <- unname(class_by_group[g2])
    la_subclass <- unname(sub_by_group[g2])
    cli::cli_inform(c(
      "i" = "Values were added together into current districts.",
      "!" = "Spending by abolished county councils is not shared out."
    ), .frequency = "once", .frequency_id = "socialhousingR_outturn_current")
  }

  frame <- tibble::tibble(
    nation = "England",
    la_code = idf$la_code,
    la_name = idf$la_name,
    la_class = la_class,
    la_subclass = la_subclass,
    year_start = idf$year_start,
    year = fy_label(idf$year_start),
    period_start = fy_start(idf$year_start),
    period_end = fy_end(idf$year_start),
    frequency = "annual",
    status = idf$status
  )

  codes <- names(parsed)
  shown <- measure_names(name_mode, codes, asked, spec$id)
  out <- if (format == "wide") {
    wide <- lapply(parsed, `[[`, "value")
    names(wide) <- shown
    tibble::as_tibble(c(as.list(frame), wide))
  } else {
    lahs_long(frame, parsed, drop, landlord = spec$landlord(codes), measure_names = shown)
  }
  out <- set_notes(out, measure_notes(shown, codes, spec$id))
  attr(out, "sh_unit") <- "GBP thousands, cash terms"
  set_provenance(out, spec$title, raw$url, raw$retrieved)
}

# Housing Revenue Account lines are about council-owned housing; other
# housing lines are General Fund services for the whole area.
revenue_landlord <- function(items) {
  low <- tolower(items)
  hra <- grepl("^(ro4|rs)_(hra|reshra)", low) |
    grepl("^rs_(inthrapay|hbhrashare|debtcost_hra)", low)
  housing <- grepl("^ro4_hous", low) | grepl("^(rs|rsx)_hous", low)
  ifelse(hra, "local_authority", ifelse(housing, "area", "not_applicable"))
}

capital_landlord <- function(items) {
  low <- tolower(items)
  hra <- grepl("hra", low) | grepl("mrr", low)
  housing <- grepl("hous", low)
  ifelse(hra, "local_authority", ifelse(housing, "area", "not_applicable"))
}

outturn_memo <- new.env(parent = emptyenv())

outturn_read <- function(id, file = NULL, refresh = FALSE) {
  if (is.null(file)) {
    got <- sh_fetch(id, refresh)
  } else {
    check_file(file)
    got <- list(path = file, url = normalizePath(file),
                retrieved = as.Date(file.info(file)$mtime))
  }
  key <- paste(id, normalizePath(got$path), file.info(got$path)$mtime, file.info(got$path)$size, sep = "\r")
  if (is.null(outturn_memo[[key]])) {
    dat <- read_csv_chr(got$path)
    # Keep one parsed copy per source, so revenue and capital can both stay
    # in memory, and drop any earlier copy of this source.
    stale <- grep(paste0("^", id, "\r"), ls(outturn_memo), value = TRUE)
    rm(list = stale, envir = outturn_memo)
    outturn_memo[[key]] <- dat
  }
  list(data = outturn_memo[[key]], url = got$url, retrieved = got$retrieved)
}

outturn_dictionary <- function(spec, file = NULL, refresh = FALSE) {
  path <- if (is.null(file)) sh_fetch(paste0(spec$id, "_dictionary"), refresh)$path else file
  check_file(path)
  raw <- ods_sheet_rows(path, "^table:name=\"data_dictionary\"$")
  first <- vapply(raw, function(r) tolower(r[1]), character(1))
  head_row <- which(first %in% c("data item name", "variable"))[1]
  if (is.na(head_row)) {
    cli::cli_abort("The metadata sheet does not have the expected layout.",
                   class = "socialhousingR_layout_error")
  }
  header <- tolower(gsub("_+$", "", gsub("[^A-Za-z]+", "_", trimws(sub("\\[.*$", "", raw[[head_row]])))))
  body <- raw[-seq_len(head_row)]
  mat <- t(vapply(body, function(r) {
    length(r) <- length(header)
    r[is.na(r)] <- ""
    r
  }, character(length(header))))
  colnames(mat) <- header
  get <- function(...) {
    nm <- intersect(c(...), header)
    if (length(nm)) unname(mat[, nm[1]]) else rep("", nrow(mat))
  }
  fy <- function(x) suppressWarnings(as.integer(substr(x, 1, 4))) - 1L
  code <- get("data_item_name", "variable")
  out <- tibble::tibble(
    code = code,
    form = get("form_name"),
    description = get("description"),
    note = get("notes"),
    form_row = get("row_number"),
    form_column = get("column_number"),
    start_year = fy(get("start_date", "start")),
    end_year = fy(get("end_date", "end")),
    landlord = spec$landlord(code),
    unit = ifelse(tolower(get("data_type")) == "numeric", "GBP thousands", NA_character_)
  )
  out[!tolower(out$code) %in% tolower(spec$cols), , drop = FALSE]
}
