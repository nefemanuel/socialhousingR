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

test_that("the worksheet avoids the faults found in review", {
  txt <- readLines(sh_worksheet())
  # latest is made before it is first used
  made <- grep("^latest <- ", txt)[1]
  used <- grep("latest[$,)]|\\(latest", txt)
  expect_true(length(made) == 1L && all(used > made))
  # the lagged model names plm's lag(), not dplyr's
  lagged <- grep("lag\\(built_per_1000\\)", txt, value = TRUE)
  expect_true(length(lagged) > 0 && all(grepl("plm::lag\\(", lagged)))
  # the Hausman test is not read as proof, and the null is not overstated
  all_txt <- paste(txt, collapse = " ")
  expect_false(grepl("Hausman test supported", all_txt, fixed = TRUE))
  expect_match(all_txt, "no detectable link", fixed = TRUE)
  expect_match(all_txt, "summary(slopes)$coefficients", fixed = TRUE)
})
