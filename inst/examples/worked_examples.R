# Worked examples: reproducing published figures with socialhousingR.
# Each block gives the published claim, its source, and the code. Figures
# in the comments are what the package returned from the files published
# as of November 2026; later revisions to the open data will move them.
library(socialhousingR)

# 1. MHCLG: 1.34 million households on waiting lists at 31 March 2025 --------
# "There were 1.34 million households on local authority housing registers at
# 31 March 2025, an increase of 1% ... the highest it has been since 2014."
# Source: MHCLG, Social housing lettings in England, tenants: April 2024 to
# March 2025.
lists <- sh_lahs("waiting list")
england <- aggregate(waiting_list ~ year_label, lists, sum)
tail(england, 12)
#> 2024-25: 1,340,527.  2023-24: 1,330,602 (+0.7%).  Last higher in 2013-14 (1,370,410).

# A change between any two years, for any place
change <- function(data, measure, from, to) {
  a <- data[data$year == from, c("la_code", "la_name", measure)]
  b <- data[data$year == to, c("la_code", measure)]
  out <- merge(a, b, by = "la_code", suffixes = c("_from", "_to"))
  out$change_pct <- round(100 * (out[[4]] / out[[3]] - 1), 1)
  out[order(-out$change_pct), ]
}
head(change(sh_areas(lists, region = "London"), "waiting_list", 2019, 2024), 10)

# 2. Shelter: 110 households waiting for every social rent home delivered ----
# "last year only 12,198 social rent homes were delivered ... an average of
# 110 households waiting for every social home delivered", and at that pace
# "119 years to clear housing waiting lists".
# Source: Shelter press release, analysis of MHCLG affordable housing supply
# open data and live table 600.
social <- sh_supply(tenure = "social rent", by = "none")
built <- aggregate(value ~ year, social, sum)
waiting <- sum(lists$waiting_list[lists$year == 2024], na.rm = TRUE)
built[built$year %in% 2023:2024, ]
#> 2023-24: 10,325.  2024-25: 12,267.  (Shelter: 10,320 and 12,198; the file has been revised.)
waiting / built$value[built$year == 2024]                 # households per home: 109
waiting / mean(built$value[built$year %in% 2023:2024])    # years to clear the list: 119

# The same ratio by region. Shelter: "between 61 and 237 households on the
# waiting list for every social home delivered in 2024-25".
lk <- sh_la_lookup()
w <- lists[lists$year == 2024, ]
w$region <- lk$region_name[match(w$la_code, lk$la_code)]
by_region <- merge(aggregate(waiting_list ~ region, w, sum),
                   aggregate(value ~ region_name, social[social$year == 2024, ], sum),
                   by.x = "region", by.y = "region_name")
by_region$households_per_home <- round(by_region$waiting_list / by_region$value)
by_region[order(by_region$households_per_home), ]
#> From 61 (West Midlands) to 231 (North West).

# 3. Shelter: a net loss of 165,000 social homes in ten years ----------------
# "Between 2012/13 and 2021/22, a total of 84,215 social rent homes were
# delivered, but 193,845 social homes were lost through sales and 55,392
# were lost through demolitions ... a total net loss of 165,022."
# Source: Shelter press release, 26 January 2023.
years <- 2012:2021
delivered <- sum(sh_supply(tenure = "social rent", by = "none", years = years)$value)
sales <- sh_sales(type = "sale", years = years)
sold <- sum(sales$value[sales$disposal_group != "LCHO sales"])   # see note below
demolished <- sum(sh_sales(type = "demolition", years = years)$value)
c(delivered = delivered, sold = sold, demolished = demolished,
  net = delivered - sold - demolished)
#> delivered 84,355; sold 193,769; demolished 55,548; net -164,962.
# Note: the match needs low cost home ownership sales left out. With them the
# sales total is 239,735. The package makes that choice visible.
aggregate(value ~ disposal_group + landlord, sales, sum)

# 4. MHCLG: 19,941 social housing sales in 2024-25 ----------------------------
# "Of these 19,941 sales, 7,950 (40%) were of local authority owned stock and
# 11,991 (60%) were of stock owned by private registered providers."
# Source: MHCLG, Social housing sales and demolitions 2024-25.
aggregate(value ~ landlord, sh_sales(type = "sale", years = 2024), sum)
#> housing_association 11,991; local_authority 7,990 (40 more than the release).

# 5. Empty council homes over a period ---------------------------------------
# No published claim here: this is what the returns say. Vacant council homes
# in England rose from 25,226 at 31 March 2015 to 33,368 at 31 March 2025.
empty <- sh_lahs(c("vacant_council_total", "vacancy_rate"), geography = "latest")
aggregate(vacant_council_total ~ year_label, empty[empty$year %in% c(2014, 2019, 2024), ], sum)
# Which councils have the highest share of their homes standing empty?
latest <- empty[empty$year == 2024 & !is.na(empty$vacancy_rate), ]
head(latest[order(-latest$vacancy_rate), c("la_name", "vacant_council_total", "vacancy_rate")], 10)
sh_plot(empty, la = c("Hackney", "Islington"), measure = "vacancy_rate", years = 2010:2024)

# 6. Housing association rents, 2017 to 2026 (Regulator of Social Housing) ----
# The Regulator's trend tool gives England's average general needs net rent as
# £96.61 a week at 31 March 2017 and £121.72 at 31 March 2026.
rent <- sh_rsh("rent net", level = "england")
rent[, c("year_label", "ha_rent_net")]
round(100 * (rent$ha_rent_net[rent$year == 2025] / rent$ha_rent_net[rent$year == 2016] - 1), 1)   # +26.0%
