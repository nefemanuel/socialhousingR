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
#' @examples
#' \dontrun{
#' stock <- sh_stock(geography = "current")
#' aggregate(value ~ period_end + landlord, stock, sum)
#' }
#' @export
sh_stock <- function(landlord = c("local_authority", "housing_association"),
                     years = NULL, geography = c("as_published", "current"),
                     drop = c("missing", "none"), refresh = FALSE) {
  topic_tables(c(local_authority = 116, housing_association = 115), landlord,
               years, arg_match(geography), arg_match(drop), refresh)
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
#' @examples
#' \dontrun{
#' rents <- sh_rents()
#' sh_compare(subset(rents, landlord == "local_authority"),
#'            c("Islington", "Hackney"))
#' }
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
#' @examples
#' \dontrun{
#' lists <- sh_waiting_lists()
#' aggregate(value ~ period_end, lists, sum)
#' }
#' @export
sh_waiting_lists <- function(years = NULL, geography = c("as_published", "current"),
                             drop = c("missing", "none"), refresh = FALSE) {
  sh_live_table(600, years = years, geography = arg_match(geography),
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
