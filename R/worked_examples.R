#' Worked examples: reproducing published figures
#'
#' Eleven short scenarios that take a figure from an official release, a
#' charity's analysis or academic work, give its source, and show the
#' code that reproduces it with this package. They cover a
#' figure at a point in time, a change over a period, a ratio of two
#' sources, and a ten-year net change. The same code is in a script you
#' can open and run. Each function's own help page carries the examples
#' that belong to it (`?sh_sales`, `?sh_waiting_lists`, `?sh_stock` and so
#' on); this page gathers them:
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
#' | Peak year of Right to Buy sales (Tunstall 2020; MHCLG) | 167,000 in 1982/83; 167,123 | 167,123 in 1982-83 |
#' | Council homes bought in England, 1980/81 to 2017/18 (Tunstall 2020) | 1.9 million | 1,882,682 for all council sales; 1,843,801 for Right to Buy alone |
#' | Right to Buy purchases in England, 1980/81 to 2013/14 (Cole and others 2015) | 1.8 million | 1,793,166 |
#' | Council stock in 2014 (Cole and others 2015) | 1.7 million | 1,668,772 |
#' | Council stock in 1980 (Cole and others 2015) | 5.1 million | 5,119,000 in the national series (`sh_live_table(104)`); 4,763,597 from the sum of authorities (1979-80, the count at 1 April 1980) |
#' | Right to Buy sales in 1988-89 and 1989-90 (MHCLG) | over 130,000 each year | 135,701 and 133,804 |
#' | Waiting lists in England, 1 April 2012 and 2016 (MHCLG) | 1.85 million and 1.18 million | 1,851,884 and 1,184,750 |
#' | Waiting lists in London, 2012 and 2014 (The Guardian) | 380,301 and 255,729 | 380,301 and 255,729 |
#' | Waiting lists at 31 March 2019; lettings in 2018/19 (MHCLG allocations research) | 1.16 million; 314,000 | 1,160,261; 313,964 |
#' | Spending on temporary accommodation, 2023-24 (National Audit Office 2025) | 2.13 billion pounds | 2,127,183 thousand pounds |
#'
#' The Shelter sales figure only matches when low cost home ownership
#' sales are left out. The release it was drawn from does not say so in
#' its headline; the package shows the split so the choice is yours.
#'
#' Two of the academic figures teach the same lesson. "1.9 million
#' council homes" is every kind of council sale, and Right to Buy alone
#' is 1.84 million. And council stock in 1980 is 5.1 million in the
#' national series but 4.8 million when the authorities are added up,
#' because before 1991 the national series counts other public sector
#' homes with those of local authorities. The two agree from 1991. See
#' the section on national totals in [sh_live_table()].
#'
#' The script also builds a measure with no published figure to match:
#' the share of each authority's council stock sold under Right to Buy
#' by 1991-92, the kind of exposure measure used in studies of the
#' policy's effects.
#'
#' @section Sources:
#' * Bevan, C. (2014) "The Localism Act 2011: The Hollow Housing Law
#'   Revolution", *Modern Law Review* 77(6), 964-982.
#'   \doi{10.1111/1468-2230.12098}
#' * Cole, I., Green, S., McCarthy, L. and Pattison, B. (2015) *The Impact
#'   of the Existing Right to Buy and the Implications for the Proposed
#'   Extension of Right to Buy to Housing Associations*. Project report
#'   for the Communities and Local Government Select Committee. Centre
#'   for Regional Economic and Social Research, Sheffield Hallam
#'   University. <https://shura.shu.ac.uk/14930>
#' * Disney, R., Gathergood, J., Machin, S. and Sandi, M. (2023) "Does
#'   Homeownership Reduce Crime? A Radical Housing Reform from the UK",
#'   *The Economic Journal* 133(655), 2640-2675. \doi{10.1093/ej/uead040}
#'   (for the exposure measure).
#' * Murie, A. (2016) *The Right to Buy? Selling off public and social
#'   housing*. Bristol: Policy Press. ISBN 978-1447332077.
#' * Tunstall, B. (2020) *The Fall and Rise of Social Housing: 100 Years
#'   on 20 Estates*. Bristol: Policy Press. ISBN 978-1447351375.
#' * MHCLG, *Social housing lettings in England, tenants: April 2024 to
#'   March 2025*.
#' * MHCLG, *Social housing sales and demolitions 2024-25*, including the
#'   Right to Buy sales release.
#' * MHCLG, *Live table 104: dwelling stock by tenure, England (historical
#'   series)*, published 21 May 2026.
#' * MHCLG research report on social housing allocations (waiting lists
#'   and lettings, 2018/19).
#' * National Audit Office (2025) *Local government financial
#'   sustainability*.
#' * Regulator of Social Housing, *Private registered provider social
#'   housing stock and rents in England 2025 to 2026*, trend look-up tool.
#' * Shelter, "Building social homes at current speed will take 119 years
#'   to clear housing waiting lists" (press release).
#' * Shelter, "14,000 social homes lost last year, as over a million
#'   households sit on waiting lists" (press release, 26 January 2023).
#' * Foster, D., "Why council waiting lists are shrinking, despite more
#'   people in need of homes", *The Guardian*.
#'
#' @examplesIf interactive()
#' # MHCLG: 1.34 million households on waiting lists at 31 March 2025
#' lists <- sh_lahs("waiting list")
#' tail(aggregate(waiting_list ~ year, lists, sum), 3)
#'
#' # Shelter: 110 households waiting for every social rent home delivered
#' social <- sh_supply(tenure = "social rent", by = "none", years = 2024)
#' sum(lists$waiting_list[lists$year_start == 2024], na.rm = TRUE) / sum(social$value)
#'
#' # The Guardian: London's lists fell from 380,301 in 2012 to 255,729 in 2014
#' london <- sh_totals(sh_areas(lists, region = "London"), by = "region")
#' london[london$year_start %in% c(2011, 2013), c("year", "waiting_list")]
#'
#' # Tunstall (2020): Right to Buy sales peaked at 167,000 in 1982/83
#' rtb <- sh_sales(landlord = "local_authority", type = "sale")
#' rtb <- rtb[rtb$disposal_scheme == "Right to Buy", ]
#' by_year <- aggregate(value ~ year, rtb, sum)
#' by_year[which.max(by_year$value), ]
#'
#' # Cole and others (2015): 1.8 million bought, 1980/81 to 2013/14
#' sum(rtb$value[rtb$year_start %in% 1980:2013])
#'
#' # MHCLG allocations research: 314,000 new social lettings in 2018/19
#' lets <- sh_core("1a")
#' lets[lets$year_start == 2018, c("year", "total")]
#'
#' # National Audit Office: 2.13 billion pounds on temporary accommodation
#' sum(sh_housing_finance("ta_gross", authorities = "all", years = 2023)$value)
#'
#' # Open the full script, with all eleven scenarios
#' file.edit(system.file("examples", "worked_examples.R", package = "socialhousingR"))
#' @name sh_worked_examples
NULL
