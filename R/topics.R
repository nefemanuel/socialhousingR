#' Social housing stock by area
#'
#' Homes owned by local authorities (from 1979) and by housing
#' associations (from 1997) in each local authority area, as counts at
#' 1 April. A shortcut for live tables 116 and 115; see [sh_live_table()]
#' for how dates and boundaries are handled.
#'
#' @param landlord `"local_authority"`, `"housing_association"`, or both
#'   (the default).
#' @param years,geography,drop,refresh Passed to [sh_live_table()].
#' @return A tibble in the layout of [sh_live_table()], with the
#'   `landlord` column saying whose homes each row counts.
#' @examplesIf interactive()
#' # 1. Cole and others (2015) describe council stock in England falling to 1.7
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
  topic_tables(c(local_authority = 116, housing_association = 115), landlord,
               years, geography, arg_match(drop), refresh)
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
#' Households on each local authority's housing register at 1 April,
#' from 1987. A shortcut for live table 600. Councils set their own
#' rules for who may join, and many tightened them after 2012, so
#' changes over time partly reflect rules and not only need; see
#' `sh_define(waiting_list)`.
#'
#' @param years,geography,drop,refresh Passed to [sh_live_table()].
#' @return A tibble in the layout of [sh_live_table()].
#' @examplesIf interactive()
#' # 1. The fall after the Localism Act 2011. England's lists were 1.85 million
#' # on 1 April 2012 and 1.18 million on 1 April 2016 (MHCLG); an MHCLG research
#' # report on allocations gives 1.16 million at 31 March 2019.
#' lists <- sh_waiting_lists()
#' england <- aggregate(value ~ period_end, lists, sum)
#' england[format(england$period_end, "%Y") %in% c("2012", "2016", "2019"), ]
#' #> 1,851,884; 1,184,750; 1,160,260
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
  sh_live_table(600, years = years, geography = geography,
                drop = arg_match(drop), refresh = refresh)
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
