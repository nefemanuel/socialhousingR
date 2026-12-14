test_that("sh_load() lists the tables and loads nothing unless asked", {
  e <- new.env()
  l <- sh_load(envir = e)
  expect_true(all(c("lahs", "finance", "sales", "supply", "rsh", "ha_homes", "hbt",
                    "rents", "rtb", "core") %in% l$name))
  expect_length(ls(e), 0)
})

test_that("sh_load() puts the tables asked for where it is told", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  e <- new.env()
  out <- suppressMessages(sh_load(c("lahs", "sales", "supply"), envir = e))
  expect_setequal(ls(e), c("lahs", "sales", "supply"))
  expect_equal(out$rows, c(nrow(e$lahs), nrow(e$sales), nrow(e$supply)))
  expect_s3_class(e$sales, "data.frame")
  expect_equal(e$sales, suppressMessages(sh_sales()), ignore_attr = TRUE)
  # Years and a prefix
  suppressMessages(sh_load("sales", years = 2020, prefix = "sh_", envir = e))
  expect_true("sh_sales" %in% ls(e))
  expect_equal(unique(e$sh_sales$year_start), 2020L)
  # At the default, the tables land where the function is called from
  f <- function() { suppressMessages(sh_load("sales")); exists("sales", inherits = FALSE) }
  expect_true(f())
  expect_false(exists("sales", envir = globalenv(), inherits = FALSE))
})

test_that("sh_load() skips a table that cannot be read and loads the rest", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  local_mocked_bindings(sh_hbt = function(...) stop("no connection"))
  e <- new.env()
  expect_warning(out <- suppressMessages(sh_load(c("hbt", "sales"), envir = e)), "hbt")
  expect_equal(ls(e), "sales")
  expect_equal(out$name, "sales")
})

test_that("sh_load() refuses a name it does not know", {
  expect_error(sh_load("everything"), class = "socialhousingR_bad_argument")
  expect_error(sh_load("sales", prefix = "1 x"), class = "socialhousingR_bad_argument")
})

test_that("the loaded supply table has the landlord and both activities", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  e <- new.env()
  suppressMessages(sh_load("supply", envir = e))
  expect_true(all(c("tenure", "landlord", "activity") %in% names(e$supply)))
  expect_setequal(unique(e$supply$activity), c("completions", "starts"))
  done <- e$supply[e$supply$activity == "completions", ]
  expect_equal(sum(done$value), sum(suppressMessages(sh_supply(by = "none"))$value))
})

test_that("sh_totals() takes a measure, so the full LAHS table can be totalled", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  lahs <- suppressMessages(sh_lahs())
  one <- suppressMessages(sh_totals(lahs, measure = "rtb_sales"))
  same <- suppressMessages(sh_totals(suppressMessages(sh_lahs("rtb_sales"))))
  expect_equal(one$rtb_sales, same$rtb_sales)
  expect_false("council_stock" %in% names(one))
  expect_error(sh_totals(lahs, measure = "rtb_sale"), class = "socialhousingR_bad_argument")
  # A long table: rows are picked by measure
  s <- suppressMessages(sh_supply(by = "none"))
  expect_equal(suppressMessages(sh_totals(s, measure = unique(s$measure)[1]))$value,
               suppressMessages(sh_totals(s))$value)
})

test_that("sh_rtb() puts the quarters beside the annual figures, one row a council and year", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  annual <- suppressMessages(sh_lahs(c("rtb_sales", "rtb_sale_price", "rtb_discount"),
                                     years = 2019))
  q <- do.call(rbind, lapply(1:4, function(k) data.frame(
    la_code = annual$la_code, la_name = annual$la_name, year_start = 2019L, quarter = k,
    rtb_sales = k, rtb_receipts = 100 * k, stringsAsFactors = FALSE)))
  q <- q[!(q$la_code == annual$la_code[2] & q$quarter == 3), ]
  local_mocked_bindings(sh_rtb_quarterly = function(...) q)
  x <- suppressMessages(sh_rtb(years = 2019))
  expect_equal(nrow(x), nrow(annual))
  expect_false(anyDuplicated(paste(x$la_code, x$year_start)) > 0)
  expect_equal(x$rtb_sales, annual$rtb_sales)
  expect_equal(x$rtb_sales_q4, rep(4, nrow(x)))
  expect_equal(x$rtb_receipts_q2, rep(200, nrow(x)))
  expect_true(is.na(x$rtb_sales_q3[2]))
  # Quarterly on its own is the long table
  expect_equal(sh_rtb("quarterly", years = 2019), q)
  # Years outside the quarterly tables do not ask for them
  local_mocked_bindings(sh_rtb_quarterly = function(...) stop("should not be called"))
  old <- suppressMessages(sh_rtb(years = 1990))
  expect_false("rtb_sales_q1" %in% names(old))
})

test_that("sh_rtb() still gives the annual figures when the quarterly tables cannot be read", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  local_mocked_bindings(sh_rtb_quarterly = function(...) stop("no connection"))
  expect_message(x <- sh_rtb(years = 2019), "could not be read")
  expect_true("rtb_sales" %in% names(x))
  expect_false("rtb_sales_q1" %in% names(x))
  e <- new.env()
  expect_message(sh_load("rtb", years = 2019, envir = e), "annual figures only")
  expect_true(exists("rtb", envir = e))
})
