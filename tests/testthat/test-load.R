test_that("sh_load() lists the tables and loads nothing unless asked", {
  e <- new.env()
  l <- sh_load(envir = e)
  expect_true(all(c("lahs", "finance", "sales", "supply", "rsh", "ha_homes", "hbt",
                    "rents", "rtb_quarterly", "core") %in% l$name))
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
