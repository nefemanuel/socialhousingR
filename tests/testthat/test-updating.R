test_that("the newest year's page is found in a collection", {
  json <- paste0(
    '{"links":{"documents":[',
    '{"base_path":"\\/government\\/statistics\\/private-registered-provider-social-housing-stock-and-rents-in-england-2024-to-2025"},',
    '{"base_path":"\\/government\\/statistics\\/private-registered-provider-social-housing-stock-and-rents-in-england-2026-to-2027"},',
    '{"base_path":"\\/government\\/statistics\\/private-registered-provider-social-housing-stock-and-rents-in-england-2025-to-2026"},',
    '{"base_path":"\\/government\\/statistics\\/statistical-data-return-2011-to-2012"}]}}')
  src <- sh_extdata("sources.csv")
  pages <- govuk_find_pages(json, src$page_pattern[src$id == "rsh"])
  expect_length(pages, 3L)
  expect_match(pages[1], "2026-to-2027$")
  expect_match(pages[3], "2024-to-2025$")
  expect_length(govuk_find_pages(json, src$page_pattern[src$id == "core_tenancies"]), 0L)
})

test_that("an attachment is picked out of a page by its file name", {
  json <- paste0('{"details":{"attachments":[{"url":"https:\\/\\/assets.publishing.service.gov.uk\\/media\\/abc\\/PRP_LA_TREND_TOOL_2017-27_FINAL.xlsx"},',
                 '{"url":"https:\\/\\/assets.publishing.service.gov.uk\\/media\\/def\\/Briefing_note.pdf"}]}}')
  src <- sh_extdata("sources.csv")
  expect_match(govuk_find_asset(json, src$file_pattern[src$id == "rsh"]), "PRP_LA_TREND_TOOL_2017-27_FINAL.xlsx$")
  expect_null(govuk_find_asset(json, "^Nothing"))
})

test_that("a registry is only trusted when every link is on GOV.UK", {
  good <- tempfile(fileext = ".csv"); bad <- tempfile(fileext = ".csv")
  src <- sh_extdata("sources.csv")
  utils::write.csv(src, good, row.names = FALSE, na = "")
  expect_true(registry_ok(good))
  src$fallback_url[1] <- "https://example.com/LAHS.csv"
  utils::write.csv(src, bad, row.names = FALSE, na = "")
  expect_false(registry_ok(bad))
  writeLines("not,a,registry", bad)
  expect_false(registry_ok(bad))
})

test_that("every source that moves each year names the collection it is found through", {
  src <- sh_extdata("sources.csv")
  yearly <- grepl("[0-9]{4}-to-(march-)?[0-9]{4}$", src$release_page) & src$status == "available"
  expect_true(all(!is.na(src$collection_page[yearly]) & !is.na(src$page_pattern[yearly])))
  for (i in which(yearly)) {
    expect_match(sub("^https://www.gov.uk", "", src$release_page[i]), src$page_pattern[i])
  }
})

test_that("with samples switched on the readers use the bundled files", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs("waiting list", years = c(2011, 2013)))
  expect_equal(length(unique(x$la_code)), 33L)
  expect_equal(nrow(sh_core()), 3L)
  expect_error(sh_live_table(115), class = "socialhousingR_no_data")
})

test_that("council stock and waiting lists come from the housing statistics", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  expect_error(sh_live_table(116), "sh_stock", class = "socialhousingR_unknown_table")
  expect_error(sh_live_table(600), "sh_waiting_lists", class = "socialhousingR_unknown_table")
  w <- suppressMessages(sh_waiting_lists(years = 2013))
  l <- suppressMessages(sh_lahs("waiting_list", years = 2013))
  expect_equal(sum(w$value), sum(l$waiting_list, na.rm = TRUE))
  expect_equal(unique(w$unit), "households")
  expect_equal(unique(w$period_end), as.Date("2014-04-01"))
  s <- suppressMessages(sh_stock("local_authority", years = 2013))
  expect_equal(unique(s$landlord), "local_authority")
  expect_true(all(c("unit", "value", "flag") %in% names(s)))
})

test_that("totals add counts and leave averages out", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs(c("waiting list", "vacancy_rate"), years = c(2011, 2013)))
  expect_message(t <- sh_totals(x, by = "region"), "Not added")
  expect_equal(t$waiting_list, c(380301, 255729))
  expect_equal(t$la_name, c("London", "London"))
  expect_equal(t$authorities, c(33L, 33L))
  expect_false("vacancy_rate" %in% names(t))
  expect_equal(nrow(suppressMessages(sh_totals(x, by = "county"))), 4L)
  expect_error(suppressMessages(sh_totals(x[c("la_code", "la_name", "year_start", "vacancy_rate")])),
               class = "socialhousingR_not_additive")
})

test_that("doubtful figures are listed and never changed", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs(c("council stock", "vacant_council", "vacancy_rate")))
  k <- sh_checks(x)
  expect_true(all(c("la_name", "year", "measure", "value", "problem") %in% names(k)))
  expect_true(any(k$la_name == "Bromley" & k$year_start == 2020 & k$problem == "outside 0 to 100 per cent"))
  expect_true(any(k$la_name == "Tower Hamlets" & k$year_start == 1985 & grepl("jumped", k$problem)))
  expect_equal(nrow(sh_checks(x[x$la_name == "Hackney" & x$year_start == 2024, ])), 0L)
  expect_equal(round(x$vacancy_rate[x$la_name == "Bromley" & x$year_start == 2020]), 5867)
})

test_that("housing association stock is read by landlord and area", {
  skip_if_not_installed("readxl")
  f <- test_path("fixtures", "sample_rsh_geo.xlsx")
  x <- sh_rsh("all", level = "landlord", file = f)
  expect_equal(nrow(x), 40L)
  expect_false("ha_social_rent_net" %in% names(x))   # rents come from a second file
  expect_error(sh_rsh("rent net", level = "landlord", file = f), "second file")
  expect_true(all(c("landlord_name", "landlord_code", "landlord_size", "ha_social_stock",
                    "ha_nondecent_homes") %in% names(x)))
  expect_equal(unique(x$la_name), "Hackney")
  expect_equal(unique(x$year_start), 2025L)
  expect_true(all(x$landlord_size %in% c("large", "small")))
  one <- sh_rsh("social stock", level = "landlord", file = f)
  expect_equal(one$ha_social_stock, x$ha_social_stock)
  expect_error(sh_rsh("vacancy rate", level = "landlord", file = f), "not published by landlord")
  expect_error(sh_rsh("social stock", level = "landlord", years = 2019, file = f), class = "socialhousingR_no_data")
  expect_error(sh_rsh("social stock", level = "landlord", file = test_path("fixtures", "sample_rsh_trend.xlsx")),
               class = "socialhousingR_wrong_file")
  t <- suppressMessages(sh_totals(one, by = "region"))
  expect_equal(t$authorities, 1L)
})

test_that("the national stock series is read by date and tenure", {
  x <- sh_live_table(104, file = test_path("fixtures", "sample_live_table_104.ods"))
  expect_equal(unique(x$la_name), "England")
  expect_setequal(unique(x$measure), c("owner_occupied", "private_rented", "housing_association",
                                       "local_authority", "other_public_sector", "all_dwellings"))
  la <- x[x$measure == "local_authority", ]
  expect_equal(la$value[la$period_end == as.Date("1980-12-31")], 5119000)
  expect_equal(la$year_start[la$period_end == as.Date("1980-12-31")], 1980L)
  expect_equal(la$value[la$period_end == as.Date("2014-03-31")], 1668772)
  expect_equal(la$year_start[la$period_end == as.Date("2014-03-31")], 2013L)
  other <- x[x$measure == "other_public_sector", ]
  expect_equal(min(other$period_end), as.Date("1991-03-31"))
  expect_error(sh_live_table(104, file = test_path("fixtures", "sample_core_tenancies.ods")))
})

test_that("the thresholds of the checks can be set", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs(c("council stock", "vacancy rate")))
  base <- sh_checks(x)
  expect_gt(nrow(sh_checks(x, high_rate = 10)), nrow(base))
  expect_gt(nrow(sh_checks(x, stock_jump = 1.2)), nrow(base))
  expect_lt(nrow(sh_checks(x, high_rate = Inf, count_gap = Inf, stock_jump = Inf)), nrow(base))
  only <- sh_checks(x, high_rate = Inf, count_gap = Inf, stock_jump = Inf)
  expect_true(all(only$problem == "outside 0 to 100 per cent"))
  expect_error(sh_checks(x, stock_jump = 0.5), class = "socialhousingR_bad_argument")
  expect_error(sh_checks(x, high_rate = "high"), class = "socialhousingR_bad_argument")
})

test_that("totals can be kept by local authority, and nine regions get a legend", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs(c("council stock", "waiting list")))
  by_la <- suppressMessages(sh_totals(x, by = "la"))
  expect_equal(unique(by_la$area_type), "la")
  expect_equal(nrow(by_la), nrow(unique(x[!is.na(x$la_code), c("la_code", "year_start")])))
  one <- x[x$la_name == "Hackney" & x$year_start == 2020, ]
  expect_equal(by_la$council_stock[by_la$la_name == "Hackney" & by_la$year_start == 2020], one$council_stock)
  s <- suppressMessages(sh_sales("local_authority", "sale"))
  tot <- suppressMessages(sh_totals(s, by = "la"))
  expect_false(anyDuplicated(tot[c("la_code", "year_start", setdiff(names(tot)[vapply(tot, is.character, TRUE)], c("la_code", "la_name")))]) > 0)
  skip_if_not_installed("ggplot2")
  expect_length(chart_colours(12), 12)
  expect_false(anyNA(chart_colours(12)))
})

test_that("a minus sign leaves places out", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs("council stock", years = 2023))
  expect_equal(nrow(x), 33)
  out <- sh_areas(x, la = -c("Hackney", "Islington"))
  expect_equal(nrow(out), 31)
  expect_false(any(c("Hackney", "Islington") %in% out$la_name))
  expect_equal(nrow(sh_areas(x, la = -"hackney")), 32)
  drop <- c("Hackney", "Camden")
  expect_equal(nrow(sh_areas(x, la = -drop)), 31)
  inner <- sh_areas(x, county = "Inner London", la = -"Hackney")
  expect_false("Hackney" %in% inner$la_name)
  expect_true(all(inner$la_name %in% sh_areas(x, county = "Inner London")$la_name))
  expect_lt(nrow(sh_areas(x, county = -"Inner London")), 33)
  expect_error(sh_areas(x, la = -"Narnia"))
  expect_error(sh_areas(x, region = -"London"), class = "socialhousingR_no_data")
  skip_if_not_installed("ggplot2")
  all_years <- suppressMessages(sh_lahs("council stock"))
  p <- suppressMessages(sh_plot(all_years, county = "Inner London", la = -c("Hackney", "Islington")))
  expect_false("Hackney" %in% p$data$la_name)
  expect_true("Camden" %in% p$data$la_name)
  many <- suppressMessages(sh_plot(all_years, la = -c("Hackney", "Islington")))
  expect_no_match(paste(many$labels$subtitle, many$labels$title), "leaving out")
  expect_match(many$labels$caption, "Leaving out [A-Z][^.]* and [A-Z][^.]*\\.")
})

test_that("totals by local authority keep averages when nothing is added", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs(c("council stock", "vacancy rate")))
  t1 <- suppressMessages(sh_totals(x, by = "la"))
  expect_true("vacancy_rate" %in% names(t1))
  expect_equal(sum(t1$vacancy_rate, na.rm = TRUE), sum(x$vacancy_rate, na.rm = TRUE))
  r <- suppressMessages(sh_rsh("rent net"))
  expect_no_error(suppressMessages(sh_totals(r, by = "la")))
  eng <- suppressMessages(sh_rsh("social stock", level = "england"))
  expect_error(sh_totals(eng, by = "la"), "no local authorities")
})

test_that("a map takes its own colours", {
  skip_if_not_installed("ggplot2"); skip_if_not_installed("sf")
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs("council stock", years = 2023))
  m <- suppressMessages(sh_map(x, colours = c("blue", "red")))
  expect_s3_class(m, "ggplot")
  expect_error(sh_map(x, colours = "blue"), class = "socialhousingR_bad_argument")
  d <- suppressMessages(sh_map(x))
  expect_equal(d$scales$get_scales("fill")$palette(c(0, 0.5, 1)), c("#2166AC", "#F7F7F7", "#B2182B"))
  v <- suppressMessages(sh_map(x, colours = "viridis"))
  expect_false(identical(v$scales$get_scales("fill")$palette(0), "#2166AC"))
  agg <- suppressMessages(suppressWarnings(sh_lahs(c("vacant_council", "vacancy_rate"), file = sh_example("lahs"))))
  expect_equal(names(agg)[4:6], c("year", "year_start", "year_end"))
  expect_error(sh_map(x, colours = c("blue", "notacolour")), class = "socialhousingR_bad_argument")
})

test_that("tables carry year, year_start and year_end", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs("council stock"))
  expect_true(all(c("year", "year_start", "year_end") %in% names(x)))
  expect_type(x$year, "character")
  expect_match(x$year[1], "^[0-9]{4}-[0-9]{2}$")
  expect_equal(x$year_end, x$year_start + 1L)
  expect_equal(substr(x$year, 1, 4), as.character(x$year_start))
  expect_false("year_label" %in% names(x))
  tot <- suppressMessages(sh_totals(x, by = "region"))
  expect_true(all(c("year", "year_start", "year_end") %in% names(tot)))
  expect_equal(tot$year_end, tot$year_start + 1L)
  one <- suppressMessages(sh_lahs("council stock", years = "2023-24"))
  expect_equal(unique(one$year_start), 2023L)
  cash <- data.frame(year = c("2009-10", "2017-18"), value = c(2513, 1425))
  expect_equal(nrow(suppressMessages(sh_deflate(cash, base_year = 2017))), 2)
})

test_that("housing association rent measures name the rent, and old names still work", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  m <- sh_rsh()
  expect_true(all(c("ha_social_rent_net", "ha_social_rent_gross", "ha_affordable_rent_gross") %in% m$name))
  expect_false(any(c("ha_rent_net", "ha_affordable_rent") %in% m$name))
  new <- suppressMessages(sh_rsh("ha_social_rent_net"))
  old <- suppressMessages(sh_rsh("ha_rent_net"))
  loose <- suppressMessages(sh_rsh("rent net"))
  expect_true("ha_social_rent_net" %in% names(old))
  expect_equal(old$ha_social_rent_net, new$ha_social_rent_net)
  expect_equal(loose$ha_social_rent_net, new$ha_social_rent_net)
  expect_true("ha_affordable_rent_gross" %in% names(suppressMessages(sh_rsh("affordable rent"))))
})

test_that("an empty pair of quotes lists what a source holds", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  m <- suppressMessages(sh_lahs(""))
  expect_true(all(c("name", "code", "label", "start_year") %in% names(m)))
  expect_gt(nrow(m), 500)
  expect_true("council_stock" %in% m$name)
  expect_message(sh_lahs(""), "measures in LAHS")
  expect_equal(suppressMessages(sh_rsh("")), suppressMessages(sh_rsh()))
  expect_equal(suppressMessages(sh_core("")), suppressMessages(sh_core()))
  expect_equal(sh_live_table(""), sh_live_table())
  expect_equal(sh_housing_finance(""), sh_housing_finance())
  expect_equal(sh_define(""), sh_define())
  expect_s3_class(suppressMessages(sh_define("waiting list")), "data.frame")
})

test_that("loading the package says its version and release date", {
  msg <- socialhousingR:::attach_message()
  expect_match(msg, as.character(utils::packageVersion("socialhousingR")), fixed = TRUE)
  expect_match(msg, "released [0-9]{1,2} [A-Z][a-z]+ [0-9]{4}$")
})

test_that("quarterly Right to Buy sales and receipts sit side by side", {
  s <- suppressMessages(sh_live_table(691, file = test_path("fixtures", "sample_live_table_691.ods"), drop = "none"))
  r <- s[s$year_start >= 2012, ]
  r$value <- r$value * 100
  j <- socialhousingR:::rtb_quarterly_join(s, r)
  expect_true(all(c("quarter", "rtb_sales", "rtb_receipts", "rtb_receipt_per_sale") %in% names(j)))
  expect_equal(nrow(j), sum(!is.na(s$value)))
  ok <- !is.na(j$rtb_sales) & j$rtb_sales > 0 & j$year_start >= 2012
  expect_true(all(j$rtb_receipt_per_sale[ok] == 100000))
  expect_true(all(is.na(j$rtb_receipts[j$year_start < 2012])))
  none <- socialhousingR:::rtb_quarterly_join(s, NULL)
  expect_true(all(is.na(none$rtb_receipts)))
})

test_that("homes by tenure and housing association homes have plain-named shortcuts", {
  expect_equal(formals(sh_hbt)$years, NULL)
  expect_true(all(c("sh_hbt", "sh_ha_homes") %in% getNamespaceExports("socialhousingR")))
  withr::local_options(socialhousingR.use_samples = TRUE)
  expect_error(sh_hbt(), class = "socialhousingR_no_data")        # no bundled sample: goes to table 104
  expect_error(sh_ha_homes(), class = "socialhousingR_no_data")   # and to table 115
})
