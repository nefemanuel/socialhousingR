# Two councils that merged in 2009, and one created in 2019, taken from
# the package's own lookup so the test follows the data.
geo_cases <- function() {
  lk <- sh_extdata("la_lookup.csv")
  old <- lk[lk$last_year == "2008", ]
  twin <- names(which(table(old$current_code) >= 2))[1]
  parts <- old[old$current_code == twin, ][1:2, ]
  mid <- lk[lk$first_year == "2009" & lk$current_code == twin, ]
  late <- lk[lk$first_year == "2019", ][1, ]
  list(parts = parts, mid = mid, late = late)
}

geo_table <- function(g) {
  tibble::tibble(
    nation = "England",
    la_code = c(g$parts$la_code, g$late$la_code),
    la_name = c(g$parts$la_name, g$late$la_name),
    year_start = c(2005L, 2005L, 2021L), year = c("2005-06", "2005-06", "2021-22"),
    status = "Submitted", stock = c(100, 250, 999), answer = c("Yes", "No", "Yes")
  )
}

test_that("geography can be as published, latest or a year", {
  expect_equal(check_geography("as_published")$mode, "as_published")
  expect_false(check_geography("as_published")$regroup)
  expect_equal(check_geography("latest")$mode, "current")
  expect_equal(check_geography("current")$mode, "current")
  expect_message(g <- check_geography(2015), "2009-10 to 2018-19")
  expect_true(g$regroup)
  expect_equal(g$year_start, 2015L)
  expect_message(g <- check_geography("2024-25"), "2023-24 to 2024-25")
  expect_equal(g$mode, "current")
  expect_false(g$regroup)
})

test_that("a year newer than the boundaries held falls back to the latest and says so", {
  expect_message(g <- check_geography(2040), "not held yet")
  expect_equal(g$mode, "current")
})

test_that("bad geography values are refused clearly", {
  expect_error(check_geography("recent"), class = "socialhousingR_bad_argument")
  expect_error(check_geography(1950), "from 1978-79")
  expect_error(check_geography(c(2010, 2015)), class = "socialhousingR_bad_argument")
})

test_that("figures are added into the authorities of the chosen year", {
  g <- geo_cases()
  skip_if(nrow(g$mid) != 1L, "No single successor in the lookup")
  out <- suppressMessages(regroup_areas(geo_table(g), 2015))
  merged <- out[out$la_code == g$mid$la_code, ]
  expect_equal(nrow(merged), 1L)
  expect_equal(merged$stock, 350)
  expect_equal(merged$la_name, g$mid$la_name)
  expect_true(is.na(merged$answer))             # two different text answers
  expect_equal(sum(out$stock), 1349)            # nothing lost
})

test_that("authorities created later are left as published, with a note", {
  g <- geo_cases()
  expect_message(out <- regroup_areas(geo_table(g), 2015), "cannot be split back")
  expect_true(g$late$la_code %in% out$la_code)
  expect_equal(out$stock[out$la_code == g$late$la_code], 999)
})

test_that("a missing part gives a missing total, and long tables keep their measures apart", {
  g <- geo_cases()
  skip_if(nrow(g$mid) != 1L, "No single successor in the lookup")
  d <- geo_table(g)[1:2, ]
  d$stock[2] <- NA
  expect_true(is.na(suppressMessages(regroup_areas(d, 2015))$stock))
  long <- tibble::tibble(la_code = rep(g$parts$la_code, 2), la_name = rep(g$parts$la_name, 2),
                         year_start = 2005L, measure = rep(c("a", "b"), each = 2), value = c(1, 2, 10, 20),
                         flag = NA_character_)
  out <- suppressMessages(regroup_areas(long, 2015))
  expect_equal(out$value[order(out$measure)], c(3, 30))
  expect_true(all(out$flag == "[merged]"))
})

test_that("readers accept a year for geography", {
  f <- test_path("fixtures", "sample_lahs.csv")
  a <- suppressMessages(sh_lahs("a1a", file = f))
  b <- suppressMessages(sh_lahs("a1a", file = f, geography = 2015))
  expect_equal(sum(b$a1a, na.rm = TRUE), sum(a$a1a, na.rm = TRUE))
  expect_s3_class(b, "sh_tbl")
  expect_false(is.null(attr(b, "sh_notes")))
  expect_error(sh_lahs("a1a", file = f, geography = "sometime"), class = "socialhousingR_bad_argument")
  s <- suppressMessages(sh_supply(by = "none", geography = 2012, file = test_path("fixtures", "sample_supply.csv")))
  expect_true(all(c("la_code", "value") %in% names(s)))
  expect_error(suppressMessages(sh_live_table(702, geography = 2015, file = test_path("fixtures", "sample_live_table_702.xlsx"))),
               class = "socialhousingR_not_additive")
})
