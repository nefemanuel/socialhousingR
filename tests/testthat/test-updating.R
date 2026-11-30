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
  expect_error(sh_live_table(116), class = "socialhousingR_no_data")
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
  expect_error(suppressMessages(sh_totals(x[c("la_code", "la_name", "year", "vacancy_rate")])),
               class = "socialhousingR_not_additive")
})

test_that("doubtful figures are listed and never changed", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs(c("council stock", "vacant_council", "vacancy_rate")))
  k <- sh_checks(x)
  expect_true(all(c("la_name", "year_label", "measure", "value", "problem") %in% names(k)))
  expect_true(any(k$la_name == "Bromley" & k$year == 2020 & k$problem == "outside 0 to 100 per cent"))
  expect_true(any(k$la_name == "Tower Hamlets" & k$year == 1985 & grepl("doubled", k$problem)))
  expect_equal(nrow(sh_checks(x[x$la_name == "Hackney" & x$year == 2024, ])), 0L)
  expect_equal(round(x$vacancy_rate[x$la_name == "Bromley" & x$year == 2020]), 5867)
})

test_that("housing association stock is read by landlord and area", {
  skip_if_not_installed("readxl")
  f <- test_path("fixtures", "sample_rsh_geo.xlsx")
  x <- sh_rsh("all", level = "landlord", file = f)
  expect_equal(nrow(x), 40L)
  expect_true(all(c("landlord_name", "landlord_code", "landlord_size", "ha_social_stock",
                    "ha_nondecent_homes") %in% names(x)))
  expect_equal(unique(x$la_name), "Hackney")
  expect_equal(unique(x$year), 2025L)
  expect_true(all(x$landlord_size %in% c("large", "small")))
  one <- sh_rsh("social stock", level = "landlord", file = f)
  expect_equal(one$ha_social_stock, x$ha_social_stock)
  expect_error(sh_rsh("rent net", level = "landlord", file = f), "not published by landlord")
  expect_error(sh_rsh("social stock", level = "landlord", years = 2019, file = f), class = "socialhousingR_no_data")
  expect_error(sh_rsh("social stock", level = "landlord", file = test_path("fixtures", "sample_rsh_trend.xlsx")),
               class = "socialhousingR_wrong_file")
  t <- suppressMessages(sh_totals(one, by = "region"))
  expect_equal(t$authorities, 1L)
})
