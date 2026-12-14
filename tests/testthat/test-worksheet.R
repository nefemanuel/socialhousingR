test_that("sh_worksheet() finds the worksheet and copies it without overwriting", {
  from <- sh_worksheet()
  expect_true(file.exists(from))
  d <- withr::local_tempdir()
  to <- suppressMessages(sh_worksheet(d))
  expect_true(file.exists(to))
  expect_error(sh_worksheet(d), class = "socialhousingR_bad_argument")
  expect_no_error(suppressMessages(sh_worksheet(d, overwrite = TRUE)))
  expect_error(sh_worksheet("no/such/folder"), class = "socialhousingR_bad_argument")
})

test_that("the worksheet's code parses and uses functions the package has", {
  skip_if_not_installed("knitr")
  code <- withr::local_tempfile(fileext = ".R")
  knitr::purl(sh_worksheet(), output = code, quiet = TRUE, documentation = 0)
  expect_no_error(parsed <- parse(code))
  used <- unique(grep("^sh_", all.names(parsed), value = TRUE))
  expect_true(all(used %in% getNamespaceExports("socialhousingR")))
})
