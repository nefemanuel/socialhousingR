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
england <- aggregate(waiting_list ~ year, lists, sum)
tail(england, 12)
#> 2024-25: 1,340,527.  2023-24: 1,330,602 (+0.7%).  Last higher in 2013-14 (1,370,410).

# A change between any two years, for any place
change <- function(data, measure, from, to) {
  a <- data[data$year_start == from, c("la_code", "la_name", measure)]
  b <- data[data$year_start == to, c("la_code", measure)]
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
# open data and live table 600 (LAHS has the same counts for all but a
# few authorities: 1,340,527 against Shelter's 1,340,435).
social <- sh_supply(tenure = "social rent", by = "none")
built <- aggregate(value ~ year + year_start, social, sum)
waiting <- sum(lists$waiting_list[lists$year_start == 2024], na.rm = TRUE)
built[built$year_start %in% 2023:2024, ]
#> 2023-24: 10,325.  2024-25: 12,267.  (Shelter: 10,320 and 12,198; the file has been revised.)
waiting / built$value[built$year_start == 2024]                 # households per home: 109
waiting / mean(built$value[built$year_start %in% 2023:2024])    # years to clear the list: 119

# The same ratio by region. Shelter: "between 61 and 237 households on the
# waiting list for every social home delivered in 2024-25".
lk <- sh_la_lookup()
w <- lists[lists$year_start == 2024, ]
w$region <- lk$region_name[match(w$la_code, lk$la_code)]
by_region <- merge(aggregate(waiting_list ~ region, w, sum),
                   aggregate(value ~ region_name, social[social$year_start == 2024, ], sum),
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
empty <- sh_lahs(c("council_stock", "vacant_council_total", "vacancy_rate"), geography = "latest")
aggregate(vacant_council_total ~ year, empty[empty$year_start %in% c(2014, 2019, 2024), ], sum)
# Which councils have the highest share of their homes standing empty?
# A council with a handful of homes left can show a rate near 100 per cent
# (Pendle: 1 home, 100 per cent), so only those with 500 homes or more are
# ranked. sh_checks(empty) lists the rates with a very small base.
latest <- empty[empty$year_start == 2024 & !is.na(empty$vacancy_rate) & empty$council_stock >= 500, ]
head(latest[order(-latest$vacancy_rate), c("la_name", "council_stock", "vacant_council_total", "vacancy_rate")], 10)
sh_plot(empty, la = c("Hackney", "Islington"), measure = "vacancy_rate", years = 2010:2024)

# 6. Housing association rents, 2017 to 2026 (Regulator of Social Housing) ----
# The Regulator's trend tool gives England's average general needs net rent as
# £96.61 a week at 31 March 2017 and £121.72 at 31 March 2026.
rent <- sh_rsh("rent net", level = "england")
rent[, c("year", "ha_social_rent_net")]
round(100 * (rent$ha_social_rent_net[rent$year_start == 2025] / rent$ha_social_rent_net[rent$year_start == 2016] - 1), 1)   # +26.0%


# ---------------------------------------------------------------------------
# Figures from academic work
# ---------------------------------------------------------------------------

# 7. Tunstall (2020): the scale and timing of Right to Buy --------------------
# "Annual Right to Buy and other sales peaked at 167,000 in 1982/83", and
# between 1980/81 and 2017/18 1.9 million council homes were bought in England.
# Source: Tunstall, B. (2020) The Fall and Rise of Social Housing: 100 Years on
# 20 Estates. Bristol: Policy Press, chapter 14. ISBN 978-1447351375.
council <- sh_sales(landlord = "local_authority", type = "sale")
rtb <- council[council$disposal_scheme == "Right to Buy", ]
by_year <- aggregate(value ~ year, rtb, sum)
by_year[which.max(by_year$value), ]
#> 1982-83: 167,123.
sum(council$value[council$year_start %in% 1980:2017])   # all council sales: 1,882,682
sum(rtb$value[rtb$year_start %in% 1980:2017])           # Right to Buy alone: 1,843,801
# The 1.9 million is every kind of council sale. Right to Buy alone is 1.84
# million, so which total a paper quotes depends on the definition; Murie (2016,
# The Right to Buy?, Policy Press) makes the same point about published series.

# 8. Cole and others (2015): 1.8 million sold, stock down to 1.7 million ------
# "1.8 million properties in England were purchased under RTB between 1980/81
# and 2013/14", and council stock fell "from 5.1 million in 1980 to 1.7
# million in 2014".
# Source: Cole, I., Green, S., McCarthy, L. and Pattison, B. (2015) The Impact
# of the Existing Right to Buy and the Implications for the Proposed Extension
# of Right to Buy to Housing Associations. Project report for the Communities
# and Local Government Select Committee. CRESR, Sheffield Hallam University.
# https://shura.shu.ac.uk/14930
sum(rtb$value[rtb$year_start %in% 1980:2013])
#> 1,793,166.
stock <- sh_lahs("council stock")
aggregate(council_stock ~ year, stock[stock$year_start %in% c(1979, 2013), ], sum)
#> 1979-80 (1 April 1980): 4,763,597.  2013-14 (1 April 2014): 1,668,772.
# The 2014 figure matches. The 1980 one does not: the authorities add up to 4.8
# million. The 5.1 million is the national series, live table 104:
national <- sh_live_table(104)
council <- national[national$measure == "local_authority", ]
council[format(council$period_end, "%Y") %in% c("1980", "1990", "1991", "2014"), c("period_end", "value")]
#> 5,119,000 at 31 December 1980; 3,899,000 at 31 March 1991; 1,668,772 in 2014.
# The sum of authorities is 6.3% below the national series in 1980 and 1.2%
# below in 1990, and matches it from 31 March 1991. That is the first year the
# national table shows "other public sector dwellings" as its own column
# (166,691 homes): before then they are counted with local authority homes.
national[national$measure == "other_public_sector", c("period_end", "value")][1:3, ]
# sh_checks() shows the years in which an authority's own stock jumped:
breaks <- sh_checks(stock)
breaks[grepl("jumped", breaks$problem), c("la_name", "year", "value")]
#> Solihull 1980-81; Redditch and West Lancashire 1984-85; Tower Hamlets
#> 1985-86; City of London 1986-87; Milton Keynes 1991-92; Basildon 1993-94.

# 9. A Right to Buy exposure measure for each authority -----------------------
# Studies of what the policy did compare places by how much of their council
# stock was sold, for example Disney, R., Gathergood, J., Machin, S. and Sandi,
# M. (2023) "Does Homeownership Reduce Crime? A Radical Housing Reform from the
# UK", The Economic Journal 133(655), 2640-2675. This builds such a measure: sales
# from 1980-81 to 1991-92 as a percentage of the stock in 1980-81, on today's
# boundaries so that it can be joined to later outcomes.
x <- sh_lahs(c("council stock", "rtb sales"), geography = "latest")
base <- x[x$year_start == 1980, c("la_code", "la_name", "council_stock")]
sold <- aggregate(rtb_sales ~ la_code, x[x$year_start %in% 1980:1991, ], sum)
exposure <- merge(base, sold)
exposure <- exposure[exposure$council_stock > 1000, ]
# Leave out authorities whose stock later jumped: their 1980 base is too small
jumped <- unique(breaks$la_name[grepl("jumped", breaks$problem)])
exposure <- exposure[!exposure$la_name %in% jumped, ]
exposure$percent_sold <- round(100 * exposure$rtb_sales / exposure$council_stock, 1)
summary(exposure$percent_sold)
head(exposure[order(-exposure$percent_sold), ], 10)
# No published figure to match here. The papers used stock and sales data from
# CIPFA; this is the same idea from the open returns.

# 10. The Localism Act 2011 and waiting lists ---------------------------------
# The Act let councils decide who qualifies for their list (see Bevan, C.
# (2014) "The Localism Act 2011: The Hollow Housing Law Revolution", Modern Law
# Review 77(6), 964-982). England's lists were 1.85 million on 1 April 2012 and 1.18
# million on 1 April 2016 (MHCLG); London's fell from 380,301 in 2012 to
# 255,729 in 2014 (Dawn Foster in The Guardian); an MHCLG research report on allocations
# gives 1.16 million at 31 March 2019 and 314,000 lettings in 2018/19.
lists <- sh_lahs("waiting list")
england <- aggregate(waiting_list ~ year, lists, sum)
england[england$year %in% c("2011-12", "2015-16", "2018-19"), ]
#> 1,851,884; 1,184,750; 1,160,261.
london <- sh_areas(lists, region = "London")
aggregate(waiting_list ~ year, london[london$year_start %in% c(2011, 2013), ], sum)
#> 380,301; 255,729.
lets <- sh_core("1a")
lets[lets$year_start == 2018, c("year", "total")]
#> 313,964.
# Which councils cut their lists most? A fall of 95% is a change of rules, not
# of need.
was <- lists[lists$year_start == 2011, c("la_code", "la_name", "waiting_list")]
now <- lists[lists$year_start == 2013, c("la_code", "waiting_list")]
cut <- merge(was, now, by = "la_code", suffixes = c("_2012", "_2014"))
cut$percent <- round(100 * (cut$waiting_list_2014 / cut$waiting_list_2012 - 1))
head(cut[order(cut$percent), ], 10)

# 11. National Audit Office (2025): spending on temporary accommodation -------
# The NAO reports 2.13 billion pounds spent on temporary accommodation by
# local authorities in 2023-24.
# Source: National Audit Office (2025) Local government financial
# sustainability.
ta <- sh_housing_finance("ta_gross", authorities = "all")
aggregate(value ~ year, ta[ta$year_start %in% c(2015, 2023), ], sum)   # thousands of pounds
#> 2023-24: 2,127,183.  2015-16: 850,150.
# The NAO calls 2023-24 "nearly double" 2015-16. In cash, on this measure, it
# is two and a half times; the NAO's comparison is on its own basis, so only
# the 2023-24 figure is reproduced here.
