fx <- function(name) test_path("fixtures", name)

test_that("a stock table is read as 1 April snapshots", {
  x <- sh_live_table(115, file = fx("sample_live_table_115.ods"))
  sa <- x[x$la_name == "St Albans", ]
  expect_equal(sa$year_start, c(1996L, 1997L, 1998L, 2008L))
  expect_equal(sa$value, c(1000, 1100, 1200, 1500))
  expect_equal(sa$period_start[1], as.Date("1997-04-01"))
  expect_equal(sa$period_end[1], as.Date("1997-04-01"))
  expect_equal(unique(x$landlord), "housing_association")
  expect_equal(unique(x$frequency), "annual")
  expect_false("quarter" %in% names(x))
  expect_false(any(is.na(x$value)))
})

test_that("missing cells are kept on request, with their marker", {
  x <- sh_live_table(115, file = fx("sample_live_table_115.ods"), drop = "none")
  wh <- x[x$la_name == "Welwyn Hatfield" & x$year_start == 1997, ]
  expect_true(is.na(wh$value))
  expect_equal(wh$flag, "[x]")
  expect_equal(sum(x$flag %in% "[z]"), 3L)
})

test_that("years can be chosen", {
  x <- sh_live_table(115, years = 1996, file = fx("sample_live_table_115.ods"))
  expect_equal(unique(x$year_start), 1996L)
})

test_that("a quarterly table keeps its quarters", {
  x <- sh_live_table(691, file = fx("sample_live_table_691.ods"))
  sa <- x[x$la_name == "St Albans", ]
  expect_equal(sa$quarter, c(4L, 1L, 2L, 3L))
  expect_equal(sa$year_start, c(2019L, 2020L, 2020L, 2020L))
  expect_equal(sa$period_start, as.Date(c("2020-01-01", "2020-04-01", "2020-07-01", "2020-10-01")))
  expect_equal(sa$period_end, as.Date(c("2020-03-31", "2020-06-30", "2020-09-30", "2020-12-31")))
  expect_equal(sa$status, c("final", rep("provisional", 3)))
  expect_equal(unique(x$frequency), "quarterly")
  expect_false("E92000001" %in% x$la_code)
})

test_that("a rent table is read by financial year and cannot be added up", {
  skip_if_not_installed("readxl")
  x <- sh_live_table(702, file = fx("sample_live_table_702.xlsx"), drop = "none")
  sa <- x[x$la_name == "St Albans", ]
  expect_equal(sa$year_start, 1996:1998)
  expect_equal(sa$value, c(45.5, 46.25, NA))
  expect_equal(sa$flag[3], "LSVT")
  expect_equal(sa$period_end[1], as.Date("1997-03-31"))
  expect_equal(unique(x$unit), "pounds_per_week")
  expect_error(sh_live_table(702, file = fx("sample_live_table_702.xlsx"), geography = "current"),
               class = "socialhousingR_not_additive")
})

test_that("unknown tables are refused and the list is complete", {
  expect_error(sh_live_table(999), class = "socialhousingR_unknown_table")
  l <- sh_live_table()
  expect_true(all(c("104", "115", "702", "704", "691", "692") %in% l$table))
  expect_false(any(c("116", "600") %in% l$table))
  expect_true(all(l$landlord %in% c("local_authority", "housing_association", "area", "all tenures")))
})

test_that("sales are read with the landlord made explicit", {
  x <- sh_sales(file = fx("sample_sales.csv"))
  expect_equal(nrow(x), 4L)
  expect_setequal(x$landlord, c("local_authority", "housing_association"))
  expect_equal(x$year_start[1], 1980L)
  expect_equal(sum(x$value[x$disposal_scheme == "Right to Buy"]), 50)
  expect_equal(nrow(sh_sales("housing_association", file = fx("sample_sales.csv"))), 1L)
  expect_equal(nrow(sh_sales(type = "demolition", file = fx("sample_sales.csv"))), 1L)
  expect_false(any(grepl(" UA$", x$la_name)))
})

test_that("sales can be added into current authorities", {
  x <- sh_sales(file = fx("sample_sales.csv"), geography = "current")
  rtb <- x[x$disposal_scheme == "Right to Buy", ]
  expect_equal(nrow(rtb), 1L)
  expect_equal(rtb$la_code, "E06000099")
  expect_equal(rtb$value, 50)
})
