#' Worked examples: reproducing published figures
#'
#' Six short scenarios that take a published claim, give its source, and
#' show the code that reproduces it with this package. They cover a
#' figure at a point in time, a change over a period, a ratio of two
#' sources, and a ten-year net change. The same code is in a script you
#' can open and run:
#'
#' `file.edit(system.file("examples", "worked_examples.R", package = "socialhousingR"))`
#'
#' @section What is reproduced:
#' Figures from the package are from the files published as of November
#' 2026. Open data files are revised, so small differences from a release
#' are expected and are noted.
#'
#' | Claim | Published | Package |
#' |---|---|---|
#' | Households on waiting lists, 31 March 2025 (MHCLG) | 1.34 million, up 1%, highest since 2014 | 1,340,527, up 0.7%, last higher in 2013-14 |
#' | Social rent homes delivered, 2024-25 (Shelter, from MHCLG) | 12,198 | 12,267 |
#' | Households waiting per social rent home delivered (Shelter) | 110 | 109 |
#' | Years to clear waiting lists at the two-year average (Shelter) | 119 | 119 |
#' | The same ratio by region (Shelter) | 61 to 237 | 61 to 231 |
#' | Social rent homes delivered, 2012-13 to 2021-22 (Shelter) | 84,215 | 84,355 |
#' | Social homes sold, same period (Shelter) | 193,845 | 193,769 without low cost home ownership sales; 239,735 with |
#' | Social homes demolished, same period (Shelter) | 55,392 | 55,548 |
#' | Net loss over the ten years (Shelter) | 165,022 | 164,962 |
#' | Social housing sales, 2024-25 (MHCLG) | 19,941: 7,950 council, 11,991 housing association | 19,981: 7,990 and 11,991 |
#'
#' The Shelter sales figure only matches when low cost home ownership
#' sales are left out. The release it was drawn from does not say so in
#' its headline; the package shows the split so the choice is yours.
#'
#' @section Sources:
#' * MHCLG, *Social housing lettings in England, tenants: April 2024 to
#'   March 2025*.
#' * MHCLG, *Social housing sales and demolitions 2024-25*.
#' * Shelter, "Building social homes at current speed will take 119 years
#'   to clear housing waiting lists" (press release).
#' * Shelter, "14,000 social homes lost last year, as over a million
#'   households sit on waiting lists" (press release, 26 January 2023).
#' * Regulator of Social Housing, *Private registered provider social
#'   housing stock and rents in England 2025 to 2026*, trend look-up tool.
#'
#' @examples
#' # A change over a period, on the sample for Inner London: how did each
#' # borough's waiting list move between 2019-20 and 2024-25?
#' lists <- sh_lahs("waiting list", file = sh_example("lahs"))
#' was <- lists[lists$year == 2019, c("la_name", "waiting_list")]
#' now <- lists[lists$year == 2024, c("la_name", "waiting_list")]
#' both <- merge(was, now, by = "la_name", suffixes = c("_2019", "_2024"))
#' both$change_pct <- round(100 * (both$waiting_list_2024 / both$waiting_list_2019 - 1), 1)
#' both[order(-both$change_pct), ]
#'
#' # Homes lost against homes gained over a period: social rent homes
#' # completed in Inner London since 2015-16, against sales and demolitions
#' # (low cost home ownership sales left out, as in Shelter's method).
#' years <- 2015:2024
#' built <- sum(sh_supply(tenure = "social rent", by = "none", years = years,
#'                        file = sh_example("supply"))$value)
#' sales <- sh_sales(type = "sale", years = years, file = sh_example("sales"))
#' sold <- sum(sales$value[sales$disposal_group != "LCHO sales"])
#' gone <- sum(sh_sales(type = "demolition", years = years, file = sh_example("sales"))$value)
#' c(built = built, sold = sold, demolished = gone, net = built - sold - gone)
#'
#' # Empty council homes: the Inner London total, 2014-15 to 2024-25
#' empty <- sh_lahs("vacant_council_total", file = sh_example("lahs"))
#' aggregate(vacant_council_total ~ year_label, empty[empty$year %in% c(2014, 2019, 2024), ], sum)
#' @examplesIf interactive()
#' # England: households on waiting lists at 31 March 2025 (MHCLG: 1.34 million)
#' lists <- sh_lahs("waiting list")
#' tail(aggregate(waiting_list ~ year_label, lists, sum), 3)
#'
#' # Shelter's "110 households waiting for every social rent home delivered"
#' social <- sh_supply(tenure = "social rent", by = "none", years = 2024)
#' sum(lists$waiting_list[lists$year == 2024], na.rm = TRUE) / sum(social$value)
#'
#' # Open the full script, with all six scenarios
#' file.edit(system.file("examples", "worked_examples.R", package = "socialhousingR"))
#' @name sh_worked_examples
#' @aliases worked_examples
NULL
