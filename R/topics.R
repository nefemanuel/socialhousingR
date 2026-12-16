#' Social housing stock by area
#'
#' Homes owned by local authorities (from 1979) and by housing
#' associations (from 1997) in each local authority area. Council homes
#' are counted at 1 April up to 2017-18 and at 31 March from 2018-19, as
#' the return counted them, and `period_end` gives the day. Council homes
#' come from the Local Authority Housing
#' Statistics, the same figures as `sh_lahs("council_stock")`, and
#' housing association homes from live table 115. See [sh_live_table()]
#' for how dates and boundaries are handled.
#'
#' @param landlord `"local_authority"`, `"housing_association"`, or both
#'   (the default).
#' @param years,geography,drop,refresh Passed to [sh_lahs()] and
#'   [sh_live_table()].
#' @return A tibble in the layout of [sh_live_table()], with the
#'   `landlord` column saying whose homes each row counts.
#' @examplesIf interactive()
#' # 1. Cole et al. (2015) describe council stock in England falling to 1.7
#' # million in 2014. Their starting figure of 5.1 million in 1980 is a national
#' # estimate; the returns in this table add up to 4.8 million.
#' stock <- sh_stock()
#' totals <- aggregate(value ~ period_end + landlord, stock, sum)
#' totals[format(totals$period_end, "%Y") %in% c("1980", "2014"), ]
#' #> council homes: 4,763,597 at 1 April 1980; 1,668,772 at 1 April 2014
#'
#' # 2. When did housing associations come to own more homes than councils?
#' wide <- reshape(totals, idvar = "period_end", timevar = "landlord", direction = "wide")
#' wide[which(wide$value.housing_association > wide$value.local_authority)[1], ]
#' #> 1 April 2007: 2,024,707 against 1,987,430
#'
#' # 3. Who owns the social housing in one place?
#' sh_plot(sh_stock("housing_association"), la = c("Hackney", "Islington"))
#' @export
sh_stock <- function(landlord = c("local_authority", "housing_association"),
                     years = NULL, geography = "as_published",
                     drop = c("missing", "none"), refresh = FALSE) {
  landlord <- arg_match(landlord, c("local_authority", "housing_association"), multiple = TRUE)
  drop <- arg_match(drop)
  parts <- lapply(landlord, function(l) {
    if (l == "local_authority") {
      lahs_topic("council_stock", "dwellings", years, geography, drop, refresh)
    } else {
      sh_live_table(115, years = years, geography = geography, drop = drop, refresh = refresh)
    }
  })
  out <- do.call(rbind, parts)
  attr(out, "sh_source") <- if (length(parts) == 1L) attr(parts[[1]], "sh_source") else lapply(parts, attr, "sh_source")
  out
}

#' Average weekly social rents by area
#'
#' Average weekly rents of council homes and of housing association
#' homes in each local authority area, by financial year, from the 1990s
#' to 2022-23. A shortcut for live tables 702 and 704, which are no
#' longer updated. Rents are averages, so they cannot be added into
#' current boundaries.
#'
#' @inheritParams sh_stock
#' @param years,drop,refresh Passed to [sh_live_table()].
#' @return A tibble in the layout of [sh_live_table()], in pounds per
#'   week.
#' @examplesIf interactive()
#' # 1. The four years of rent cuts. From April 2016 social landlords had to cut
#' # rents by 1 per cent a year for four years (Welfare Reform and Work Act
#' # 2016). Did average council rents fall?
#' rents <- sh_rents("local_authority", years = 2013:2022)
#' two <- sh_areas(rents, la = c("Islington", "Hackney"))
#' two[, c("la_name", "year", "value")]
#' #> Hackney: 102.57 in 2015-16, down to 98.18 in 2019-20, then 107.67 by 2022-23.
#' #> Islington's average did not fall: 115.91, 117.77, 127.91.
#' sh_plot(rents, la = c("Islington", "Hackney"))
#'
#' # 2. Council rents against housing association rents in the same boroughs
#' both <- sh_rents(years = 2022)
#' sh_areas(both, la = c("Islington", "Hackney"))[, c("la_name", "landlord", "value")]
#'
#' #> 2022-23: council 107.67 and 127.91; housing association 128.57 and 136.13.
#'
#' # 3. The spread of council rents across England in 2022-23
#' la <- both[both$landlord == "local_authority", ]
#' quantile(la$value, c(0.1, 0.5, 0.9))
#' head(la[order(la$value), c("la_name", "value")], 3)
#'
#' # These tables stopped in 2022-23. For housing association rents since 2017
#' # use sh_rsh("rent net").
#' @export
sh_rents <- function(landlord = c("local_authority", "housing_association"),
                     years = NULL, drop = c("missing", "none"), refresh = FALSE) {
  topic_tables(c(local_authority = 702, housing_association = 704), landlord,
               years, "as_published", arg_match(drop), refresh)
}

#' Households on housing waiting lists by area
#'
#' Households on each local authority's housing register from 1987,
#' counted at 1 April up to 2017-18 and at 31 March from 2018-19
#' (`period_end` gives the day). A shortcut for `sh_lahs("waiting_list")` in the long
#' layout that [sh_stock()] and [sh_rents()] use. Councils set their own
#' rules for who may join, and many tightened them after 2012, so
#' changes over time partly reflect rules and not only need; see
#' `sh_define(waiting_list)`.
#'
#' @param years,geography,drop,refresh Passed to [sh_lahs()].
#' @return A tibble in the layout of [sh_live_table()].
#' @examplesIf interactive()
#' # 1. The fall after the Localism Act 2011. England's lists were 1.85 million
#' # on 1 April 2012 and 1.18 million on 1 April 2016 (MHCLG); an MHCLG research
#' # report on allocations gives 1.16 million at 31 March 2019.
#' lists <- sh_waiting_lists()
#' england <- aggregate(value ~ period_end, lists, sum)
#' england[format(england$period_end, "%Y") %in% c("2012", "2016", "2019"), ]
#' #> 1,851,884; 1,184,750; 1,160,261
#'
#' # 2. London: 380,301 in 2012 and 255,729 in 2014 (The Guardian)
#' london <- sh_areas(lists, region = "London")
#' aggregate(value ~ period_end, london[london$year_start %in% c(2011, 2013), ], sum)
#'
#' # 3. Two boroughs that went different ways
#' sh_plot(lists, la = c("Hammersmith and Fulham", "Islington"))
#' @export
sh_waiting_lists <- function(years = NULL, geography = "as_published",
                             drop = c("missing", "none"), refresh = FALSE) {
  lahs_topic("waiting_list", "households", years, geography, arg_match(drop), refresh)
}

# One LAHS count in the long layout of the live tables, dated on the day
# of the count that closes the financial year.
lahs_topic <- function(measure, unit, years, geography, drop, refresh) {
  x <- sh_lahs(measure, years = years, geography = geography, format = "long",
               drop = if (drop == "missing") "missing" else "none", refresh = refresh)
  src <- attr(x, "sh_source")
  if (measure == "waiting_list") {
    if (is.null(years)) x <- x[x$year_start >= 1986L, , drop = FALSE]
    x$landlord <- "area"
  }
  # The return counted homes and households at 1 April up to 2017-18 and
  # at 31 March from 2018-19.
  day <- as.Date(ifelse(x$year_start <= 2017L,
                        sprintf("%d-04-01", x$year_start + 1L),
                        sprintf("%d-03-31", x$year_start + 1L)))
  x$period_start <- day
  x$period_end <- day
  x$unit <- unit
  if (drop == "missing") x <- x[!is.na(x$value), , drop = FALSE]
  cols <- c("nation", "la_code", "la_name", "year", "year_start", "year_end",
            "period_start", "period_end", "frequency", "status", "measure", "code",
            "landlord", "unit", "value", "raw", "flag")
  x <- x[, intersect(cols, names(x)), drop = FALSE]
  attr(x, "sh_source") <- src
  x
}

topic_tables <- function(tables, landlord, years, geography, drop, refresh) {
  landlord <- arg_match(landlord, names(tables), multiple = TRUE)
  parts <- lapply(unname(tables[landlord]), function(t) {
    sh_live_table(t, years = years, geography = geography, drop = drop, refresh = refresh)
  })
  out <- do.call(rbind, parts)
  attr(out, "sh_source") <- lapply(parts, attr, "sh_source")
  out
}

#' Right to Buy sales and receipts by quarter
#'
#' Council homes sold under Right to Buy in each quarter and the money
#' received for them, side by side for every local authority. Sales
#' (live table 691) run from 2006-07 to 2020-21 and receipts (live table
#' 692) from 2012-13 to 2020-21; both tables have stopped. LAHS has the
#' same sales by year from 1980-81, `sh_lahs("rtb_sales")`, so use this
#' only when the quarter matters.
#'
#' @section Empty cells:
#' The tables mark a cell `..` where a council gave no figure. As
#' published, those cells are `NA`. With `geography = "latest"` councils
#' have to be added up, and an empty cell is counted as none only where
#' LAHS records no Right to Buy sales by that council in that year, as it
#' does for councils that had transferred their homes. Any other empty
#' cell stays empty, and the merged area is then `NA` and flagged
#' `[incomplete]`.
#'
#' In 2006-07 and 2007-08 LAHS has no Right to Buy figure for councils
#' that had transferred their homes. For those, an empty cell is counted
#' as none where LAHS has no sales figure and records a council stock of
#' zero, or of fewer than 100 homes (the most is 51). This is an
#' assumption, not a published figure, so the `flag` column says
#' `[assumed zero]` on every figure that rests on one, and the console
#' gives the count. With it, England's total on latest boundaries equals
#' the published one in every year.
#' @param years,geography,refresh Passed to [sh_live_table()].
#' @return A tibble with one row per local authority and quarter:
#'   `rtb_sales` (homes), `rtb_receipts` (thousands of pounds, `NA`
#'   before 2012-13), `rtb_receipt_per_sale` (pounds) and `flag`, which
#'   is `[assumed zero]` where the figure rests on an empty cell counted
#'   as none by assumption and `NA` otherwise.
#' @examplesIf interactive()
#' # The higher discounts brought in in April 2012: sales by quarter
#' q <- sh_rtb_quarterly(years = 2011:2013)
#' aggregate(cbind(rtb_sales, rtb_receipts) ~ year + quarter, q, sum, na.action = na.pass)
#' @seealso [sh_lahs()] for annual sales, prices and discounts;
#'   [sh_sales()] for sales by scheme.
#' @export
sh_rtb_quarterly <- function(years = NULL, geography = "as_published", refresh = FALSE) {
  sales <- sh_live_table(691, years = years, geography = geography, drop = "none", refresh = refresh)
  # Receipts start in 2012-13, so years before that have none to read.
  r_years <- if (is.null(years)) NULL else years[years >= 2012]
  receipts <- if (is.null(years) || length(r_years)) {
    sh_live_table(692, years = r_years, geography = geography, drop = "none", refresh = refresh)
  } else {
    NULL
  }
  out <- rtb_quarterly_join(sales, receipts)
  attr(out, "sh_source") <- c(list(attr(sales, "sh_source")),
                              if (!is.null(receipts)) list(attr(receipts, "sh_source")))
  out
}

# Sales and receipts side by side: every quarter with sales is kept, and
# receipts are joined on authority and quarter.
rtb_quarterly_join <- function(sales, receipts) {
  id <- c("nation", "la_code", "la_name", "year", "year_start", "year_end", "quarter",
          "period_start", "period_end", "frequency", "status")
  out <- sales[, intersect(id, names(sales)), drop = FALSE]
  out$rtb_sales <- sales$value
  key <- function(x) paste(x$la_code, x$year_start, x$quarter)
  out$rtb_receipts <- if (is.null(receipts)) NA_real_ else receipts$value[match(key(sales), key(receipts))]
  out$rtb_receipt_per_sale <- ifelse(!is.na(out$rtb_sales) & out$rtb_sales > 0,
                                     round(1000 * out$rtb_receipts / out$rtb_sales), NA_real_)
  # Say where a figure rests on an empty cell taken as none.
  taken <- sales$flag %in% "[assumed zero]"
  if (!is.null(receipts)) taken <- taken | receipts$flag[match(key(sales), key(receipts))] %in% "[assumed zero]"
  out$flag <- ifelse(taken, "[assumed zero]", NA_character_)
  out <- out[!(is.na(out$rtb_sales) & is.na(out$rtb_receipts)), , drop = FALSE]
  if (inherits(out, "sh_tbl")) class(out) <- setdiff(class(out), "sh_tbl")
  tibble::as_tibble(out)
}

#' Right to Buy in one table
#'
#' Everything the package holds on Right to Buy for each council and
#' year, side by side: the annual figures from LAHS (sales from 1980-81,
#' sale prices and discounts from 2011-12) and
#' the quarterly sales and receipts from live tables 691 and 692 (2006-07
#' to 2020-21), one column for each quarter.
#'
#' There is one row for each council and year, so a column can be added
#' up without counting anything twice. The annual and the quarterly
#' figures come from different returns and need not agree exactly.
#'
#' `frequency = "quarterly"` gives the quarterly tables alone, one row
#' for each council and quarter, as [sh_rtb_quarterly()] does.
#'
#' If the quarterly tables cannot be read, the annual figures are still
#' returned and the quarterly columns are left out, with a message.
#'
#' @param frequency `"annual"` (the default) or `"quarterly"`.
#' @param years Financial years to keep, by their starting year.
#' @param geography Boundaries, as in [sh_lahs()].
#' @param refresh `TRUE` downloads the files again.
#' @return For `"annual"`, a tibble with one row per local authority and
#'   year: `rtb_sales`, and `rtb_sale_price` and `rtb_discount`
#'   (thousands of pounds) from LAHS, then
#'   `rtb_sales_q1` to `rtb_sales_q4` and `rtb_receipts_q1` to
#'   `rtb_receipts_q4` (thousands of pounds) from the live tables. Quarter
#'   1 is April to June. For `"quarterly"`, see [sh_rtb_quarterly()].
#' @examples
#' \dontshow{
#' old <- options(socialhousingR.use_samples = TRUE)
#' }
#' # Annual figures only, from the sample that ships with the package
#' rtb <- suppressMessages(sh_rtb(years = 2019))
#' head(rtb[, c("la_name", "year", "rtb_sales", "rtb_discount")])
#' \dontshow{
#' options(old)
#' }
#' @examplesIf interactive()
#' # England by year, then the quarters of 2012-13, when discounts rose
#' rtb <- sh_rtb()
#' sh_totals(rtb, variable = "rtb_sales")
#' sh_totals(rtb[rtb$year_start == 2012, ], variable = paste0("rtb_sales_q", 1:4))
#' @seealso [sh_sales()] for every kind of sale by scheme.
#' @export
sh_rtb <- function(frequency = c("annual", "quarterly"), years = NULL,
                   geography = "as_published", refresh = FALSE) {
  frequency <- arg_match(frequency)
  if (frequency == "quarterly") {
    return(sh_rtb_quarterly(years = years, geography = geography, refresh = refresh))
  }
  annual <- sh_lahs(c("rtb_sales", "rtb_sale_price", "rtb_discount"),
                    years = years, geography = geography, refresh = refresh)
  q_years <- if (is.null(years)) NULL else years[years >= 2006 & years <= 2020]
  quarterly <- if (is.null(years) || length(q_years)) {
    tryCatch(suppressWarnings(suppressMessages(
      sh_rtb_quarterly(years = q_years, geography = geography, refresh = refresh))),
      error = function(e) e)
  } else {
    NULL
  }
  if (inherits(quarterly, "error")) {
    cli::cli_inform(c(
      "i" = "The quarterly tables (live tables 691 and 692) could not be read, so only the annual figures are returned.",
      " " = substr(conditionMessage(quarterly)[1], 1, 200)))
    return(annual)
  }
  rtb_join(annual, quarterly)
}

# Quarterly sales and receipts as columns beside the annual figures.
rtb_join <- function(annual, quarterly) {
  if (is.null(quarterly) || !nrow(quarterly)) return(annual)
  src <- c(list(attr(annual, "sh_source")), attr(quarterly, "sh_source"))
  notes <- attr(annual, "sh_notes")
  out <- as.data.frame(annual, stringsAsFactors = FALSE)
  code <- quarterly$la_code
  swap <- code %in% names(live_code_alias)
  code[swap] <- unname(live_code_alias[code[swap]])
  key_a <- paste(out$la_code, out$year_start)
  for (what in c("rtb_sales", "rtb_receipts")) {
    for (q in 1:4) {
      rows <- quarterly$quarter == q
      out[[paste0(what, "_q", q)]] <-
        quarterly[[what]][rows][match(key_a, paste(code[rows], quarterly$year_start[rows]))]
    }
  }
  out <- tibble::as_tibble(out)
  attr(out, "sh_source") <- src
  months <- c("April to June", "July to September", "October to December", "January to March")
  quarters <- data.frame(
    name = c(paste0("rtb_sales_q", 1:4), paste0("rtb_receipts_q", 1:4)), code = NA_character_,
    meaning = c(paste0("Right to Buy sales, ", months, " (live table 691)."),
                paste0("Right to Buy receipts in thousands of pounds, ", months, " (live table 692).")),
    stringsAsFactors = FALSE)
  if (!is.null(notes)) {
    for (extra in setdiff(names(notes), names(quarters))) quarters[[extra]] <- NA
    notes <- rbind(notes, quarters[names(notes)])
  }
  attr(out, "sh_notes") <- notes
  out
}

#' Homes by tenure in England
#'
#' England's dwelling stock by tenure from 1801: owner occupied, privately
#' rented, housing association, local authority and other public sector.
#' This is the national series (live table 104), and the one to use for
#' England's council stock before 1991, when the sum of authorities falls
#' short of it. `sh_hbt` stands for homes by tenure.
#'
#' @param years Financial years to keep, by their starting year.
#' @param refresh `TRUE` downloads the table again.
#' @return A tibble in the layout of [sh_live_table()], one row for each
#'   tenure and date, with the tenure in `measure`.
#' @examplesIf interactive()
#' # Council homes in England: 5.1 million in 1980, 1.7 million in 2014
#' # (Cole et al., 2015)
#' tenure <- sh_hbt()
#' council <- tenure[tenure$measure == "local_authority", ]
#' council[format(council$period_end, "%Y") %in% c("1980", "2014"), c("period_end", "value")]
#' @seealso [sh_stock()] for council and housing association homes in each
#'   local authority; [sh_ha_homes()].
#' @export
sh_hbt <- function(years = NULL, refresh = FALSE) {
  sh_live_table(104, years = years, refresh = refresh)
}

#' Housing association homes by area
#'
#' Homes owned by housing associations (private registered providers) in
#' each local authority area from 1997 (live table 115). LAHS does not
#' hold housing association stock, and the Regulator's figures in
#' [sh_rsh()] start in 2017, so this is the long series.
#'
#' @param years,geography,drop,refresh Passed to [sh_live_table()].
#' @return A tibble in the layout of [sh_live_table()].
#' @examplesIf interactive()
#' ha <- sh_ha_homes()
#' sh_plot(ha, la = c("Hackney", "Islington"))
#' @seealso [sh_stock()], which puts these beside council homes;
#'   [sh_rsh()] for stock by type and by landlord from 2017.
#' @export
sh_ha_homes <- function(years = NULL, geography = "as_published",
                        drop = c("none", "missing"), refresh = FALSE) {
  sh_live_table(115, years = years, geography = geography, drop = arg_match(drop), refresh = refresh)
}
