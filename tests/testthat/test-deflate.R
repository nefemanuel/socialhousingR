test_that("cash is converted to the prices of the base year", {
  d <- sh_deflators()
  cash <- data.frame(year = c(2009L, 2017L), value = c(100, 100))
  out <- sh_deflate(cash, base_year = 2017)
  expect_equal(out$value_real[2], 100)
  expect_equal(out$value_real[1], 100 * d$index[d$year_start == 2017] / d$index[d$year_start == 2009])
  expect_gt(out$value_real[1], 110)
  expect_equal(unique(out$price_year), "2017-18")
})

test_that("the default base year is the latest in the series", {
  out <- sh_deflate(data.frame(year_start = 2025L, value = 5))
  expect_equal(out$value_real, 5)
  expect_equal(out$price_year, "2025-26")
})

test_that("another column can be deflated and bad input is refused", {
  out <- sh_deflate(data.frame(year_start = 2010L, spend = 1), base_year = 2010, value = "spend")
  expect_equal(out$value_real, 1)
  expect_error(sh_deflate(data.frame(x = 1)))
  expect_error(sh_deflate(data.frame(year_start = 2010, value = "a")))
  expect_error(sh_deflate(data.frame(year_start = 2010, value = 1), base_year = 1900),
               class = "socialhousingR_no_deflator")
  expect_warning(out <- sh_deflate(data.frame(year_start = 1900L, value = 1)))
  expect_true(is.na(out$value_real))
})

test_that("the deflator series is complete and increasing over the long run", {
  d <- sh_deflators()
  expect_equal(nrow(d), 71L)
  expect_equal(d$index[d$year_start == 2025], 100)
  expect_true(all(diff(d$year_start) == 1L))
  expect_gt(d$index[d$year_start == 2020], d$index[d$year_start == 2000])
})
