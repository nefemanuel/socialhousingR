fxn <- function(name) test_path("fixtures", name)

test_that("affordable housing supply is read and added up as asked", {
  x <- sh_supply(file = fxn("sample_supply.csv"))
  expect_true(all(c("la_code", "la_name", "year_start", "activity", "tenure", "value") %in% names(x)))
  expect_setequal(unique(x$activity), "completions")
  hk <- x[x$la_name == "Hackney" & x$year_start == 2023, ]
  expect_equal(hk$value[hk$tenure == "Social Rent"], 17)
  expect_equal(hk$value[hk$tenure == "Shared Ownership"], 35)
  one <- sh_supply(by = "none", file = fxn("sample_supply.csv"))
  expect_equal(one$value[one$la_name == "Hackney" & one$year_start == 2023], sum(hk$value))
  expect_false(anyDuplicated(one[c("la_name", "year_start")]) > 0)
})

test_that("supply can be filtered by tenure, provider and activity, typed loosely", {
  f <- fxn("sample_supply.csv")
  sr <- sh_supply(tenure = "social rent", by = "none", file = f)
  expect_true(all(sr$measure == "social_rent_completions"))
  expect_match(sh_notes(sr)$note, "Social Rent")
  st <- sh_supply(activity = "starts", by = "provider", file = f)
  expect_true(all(st$activity == "starts"))
  expect_true(all(st$provider %in% c("housing_association", "local_authority", "non_registered", "unknown")))
  expect_error(sh_supply(tenure = "council", file = f), class = "socialhousingR_bad_argument")
  expect_error(sh_supply(file = fxn("sample_sales.csv")), class = "socialhousingR_wrong_file")
  expect_error(sh_supply(years = 1950, file = f))
})

test_that("supply keeps homes with no authority and merges into current ones", {
  f <- fxn("sample_supply.csv")
  x <- sh_supply(by = "none", file = f)
  expect_true(any(is.na(x$la_code) & x$la_name == "Unknown local authority"))
  cur <- sh_supply(by = "none", geography = "current", file = f)
  expect_true("Bournemouth, Christchurch and Poole" %in% cur$la_name)
  expect_equal(sum(cur$value), sum(x$value))
})

test_that("the Regulator's housing association data is read by area and year", {
  skip_if_not_installed("readxl")
  f <- fxn("sample_rsh_trend.xlsx")
  x <- sh_rsh("all", file = f)
  expect_setequal(unique(x$la_name), c("Adur", "Hackney", "Islington"))
  expect_equal(sort(unique(x$year_start)), c(2016L, 2017L))   # 31 March 2017 and 2018
  hk <- x[x$la_name == "Hackney" & x$year_start == 2016, ]
  expect_equal(hk$ha_social_stock, 26581)
  expect_equal(hk$ha_vacancy_rate, 100 * hk$ha_vacant_total / hk$ha_large_provider_general_needs)
  eng <- sh_rsh("social stock", level = "england", file = f)
  expect_equal(eng$ha_social_stock, c(2672026, 2708355))
  expect_true(all(is.na(eng$la_code)))
  expect_equal(sh_rsh("ha_social_rent_net", level = "region", file = f)$la_name, c("London", "London"))
})

test_that("the Regulator's measures are explained and mistakes are caught", {
  skip_if_not_installed("readxl")
  f <- fxn("sample_rsh_trend.xlsx")
  x <- sh_rsh(c("rent net", "ha_nondecent_share"), file = f)
  n <- sh_notes(x)
  expect_match(n$note[n$name == "ha_social_rent_net"], "Large providers only")
  expect_match(n$note[n$name == "ha_social_rent_net"], "(Avg_GN_net_rent|Average_GN_NET)")
  expect_match(n$note[n$name == "ha_nondecent_share"], "Calculated by socialhousingR")
  expect_error(sh_rsh("rents", file = f), class = "socialhousingR_bad_argument")
  expect_error(sh_rsh("all", file = fxn("sample_cor1_2007-08.xlsx")), class = "socialhousingR_wrong_file")
  expect_equal(nrow(sh_rsh()), 33L)
  expect_true(all(nchar(sh_rsh()$name) <= 40))
})

test_that("CORE summary tables are listed and read as published", {
  f <- fxn("sample_core_tenancies.ods")
  tabs <- sh_core(file = f)
  expect_equal(tabs$table, c("1a", "2c"))
  x <- sh_core("1a", file = f)
  expect_equal(names(x), c("year", "year_start", "year_end", "total", "sr_general_needs_la", "sr_general_needs_prp"))
  expect_equal(x$year_start, c(2024L, 2023L, 1995L))
  expect_equal(x$total, c(262942, 260481, NA))       # [nc] is missing
  expect_equal(x$sr_general_needs_prp[3], 141321)
  expect_match(sh_notes(x)$note[sh_notes(x)$name == "sr_general_needs_la"], "weighted for non-response")
  expect_equal(attr(x, "title"), "New social housing lettings by letting type, 1995/96 to 2024/25")
  y <- sh_core("Table 2c", file = f)
  expect_equal(y$percentage, c(28.4, 29.7))
  expect_equal(y$number_of_bedrooms, c(1, 2))
  expect_error(sh_core("9z", file = f), class = "socialhousingR_bad_argument")
  expect_error(sh_core("1a", file = fxn("sample_live_table_115.ods")), class = "socialhousingR_wrong_file")
})

test_that("counties and combined authorities can be chosen", {
  d <- data.frame(la_code = c("E09000012", "E09000019", "E08000035", "E07000105", "E06000052"),
                  la_name = c("Hackney", "Islington", "Leeds", "Ashford", "Cornwall"),
                  year_start = 2020L, value = 1:5)
  expect_equal(sh_areas(d, county = "inner london")$la_name, c("Hackney", "Islington"))
  expect_equal(sh_areas(d, county = "Kent")$la_name, "Ashford")
  expect_equal(sh_areas(d, combined_authority = "West Yorkshire Combined Authority")$la_name, "Leeds")
  expect_equal(sh_areas(d, county = "kent", combined_authority = "west yorkshire")$la_name, c("Leeds", "Ashford"))
  expect_error(sh_areas(d, county = "Cornwall"), "unitary authority")
  expect_error(sh_areas(d, county = "West"), "It could be")
  expect_error(sh_areas(d, la = "Kent"), "is a county, not a local authority")
  all_areas <- sh_areas()
  expect_equal(as.vector(table(all_areas$kind)[c("region", "county", "combined_authority")]), c(9L, 29L, 15L))
  expect_true("Greater Manchester" %in% all_areas$name[all_areas$kind == "combined_authority"])
  expect_false(any(c("sh_counties", "sh_combined_authorities") %in% getNamespaceExports("socialhousingR")))
})

test_that("the new sources can be found by searching", {
  expect_equal(suppressMessages(sh_find("affordable completed"))$how[1], "sh_supply()")
  ha <- suppressMessages(sh_find("housing association rent"))
  expect_equal(ha$source[1], "rsh")
  expect_true("ha_social_rent_net" %in% ha$name)
  expect_equal(chart_title("ha_social_stock"), "Housing association social stock")
  expect_true("sh_core(release = \"tenancies\")" %in% suppressMessages(sh_find("lettings"))$how)
  expect_true(all(c("supply", "rsh", "core_tenancies") %in% sh_sources()$id))
})

test_that("the bundled samples are real, readable and listed", {
  s <- sh_example()
  expect_equal(s$name, c("lahs", "supply", "sales", "rsh", "core", "boundaries"))
  expect_true(all(file.exists(vapply(s$name, sh_example, character(1)))))
  expect_error(sh_example("nothing"), class = "socialhousingR_bad_argument")
  x <- suppressMessages(sh_lahs(c("council stock", "vacancy rate"), file = sh_example("lahs")))
  expect_equal(length(unique(x$la_code)), 33L)   # every London authority
  # London waiting lists as reported: 380,301 on 1 April 2012, 255,729 on 1 April 2014
  w <- suppressMessages(sh_lahs("waiting list", years = c(2011, 2013), file = sh_example("lahs")))
  expect_equal(as.vector(tapply(w$waiting_list, w$year_start, sum)), c(380301, 255729))
  expect_equal(x$council_stock[x$la_name == "Hackney" & x$year_start == 2024], 21552)   # as published
  expect_equal(nrow(sh_core(file = sh_example("core"))), 3L)
  expect_gt(nrow(sh_supply(file = sh_example("supply"))), 100)
  expect_gt(nrow(sh_sales(file = sh_example("sales"))), 100)
  skip_if_not_installed("readxl")
  expect_equal(sh_rsh("ha_social_stock", level = "england", years = 2025, file = sh_example("rsh"))$ha_social_stock, 3004583)
})

test_that("a function with nothing asked for lists what it can read", {
  expect_equal(nrow(sh_live_table()), 6L)
  expect_true(all(c("table", "title", "lahs") %in% names(sh_live_table())))
  expect_equal(names(sh_rsh()), c("name", "label", "unit", "note"))
  expect_equal(sh_core(file = sh_example("core"))$table, c("1a", "1c", "2c"))
  expect_false(any(c("sh_live_tables", "sh_rsh_measures", "sh_core_tables") %in%
                     getNamespaceExports("socialhousingR")))
  skip_if_not_installed("readxl")
  r <- sh_rsh("rent net", level = "england", file = sh_example("rsh"))
  expect_equal(r$ha_social_rent_net[r$year_start %in% c(2016, 2019, 2025)], c(96.61, 94.25, 121.72))
  lets <- sh_core("1a", file = sh_example("core"))
  expect_equal(lets$total[lets$year_start == 2018], 313964)
})

test_that("la takes local authorities only, and London has its own arguments", {
  x <- suppressMessages(sh_lahs("waiting list", years = c(2011, 2013), file = sh_example("lahs")))
  lon <- sh_areas(x, region = "London")
  expect_equal(length(unique(lon$la_code)), 33L)
  expect_equal(as.vector(tapply(lon$waiting_list, lon$year_start, sum)), c(380301, 255729))
  expect_equal(nrow(sh_areas(x, county = "London")), nrow(lon))
  expect_equal(nrow(sh_areas(x, county = "greater london")), nrow(lon))
  expect_equal(length(unique(sh_areas(x, county = "Inner London")$la_code)), 14L)
  expect_equal(unique(sh_areas(x, la = "City of London")$la_name), "City of London")
  expect_error(sh_areas(x, la = "London"), "region = \"London\"")
  expect_error(sh_areas(x, la = "Inner London"), "is a county, not a local authority")
  expect_error(sh_areas(x, la = "West Midlands"), "not a local authority")
  expect_error(sh_areas(x, la = "Greater Manchester"), "not a local authority")
  expect_error(sh_areas(x, la = "Narnia"), "No local authority")
})
