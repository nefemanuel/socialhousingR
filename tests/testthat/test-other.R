test_that("definitions can be looked up quoted, unquoted and listed", {
  all_terms <- sh_define()
  expect_true("waiting_list" %in% all_terms$term)
  a <- sh_define("waiting_list")
  b <- sh_define(waiting_list)
  expect_s3_class(a, "sh_definition")
  expect_equal(a$term, b$term)
  expect_equal(a$kind, "statistical")
  expect_equal(sh_define("Social Housing")$kind, "statutory")
  term <- "allocation"
  expect_equal(sh_define(term)$term, "allocation")
  expect_error(sh_define("waiting_lists_x"), "Did you mean")
  expect_error(sh_define("zzz"), "sh_define\\(\\)")
  expect_message(print(a), "Waiting list")
})

test_that("every glossary entry names its source and landlord", {
  gl <- socialhousingR:::sh_extdata("glossary.csv")
  expect_false(anyNA(gl$source_url))
  expect_false(anyNA(gl$definition))
  expect_true(all(gl$landlord %in% c("local_authority", "housing_association",
                                      "all_social", "area")))
  expect_true(all(gl$kind %in% c("statutory", "statistical")))
  expect_false(anyDuplicated(paste(gl$term, gl$nation)) > 0)
})

test_that("sources list landlord and frequency", {
  s <- sh_sources()
  expect_true(all(c("landlord", "frequency", "status") %in% names(s)))
  expect_equal(s$status[s$id == "lahs"], "available")
  expect_equal(s$status[s$id == "revenue"], "available")
  expect_equal(s$status[s$id == "capital"], "available")
})

test_that("current attachment links are found in GOV.UK content", {
  txt <- '{"details":{"attachments":[{"url":"https:\\/\\/assets.publishing.service.gov.uk\\/media\\/abc123\\/LAHS_open_data_1978-79_to_2025-26.csv"},{"url":"https://assets.publishing.service.gov.uk/media/def456/LAHS_accessible_open_data_1978-79_to_2025-26.ods"}]}}'
  expect_equal(
    socialhousingR:::govuk_find_asset(txt, "^LAHS_open_data.*\\.csv$"),
    "https://assets.publishing.service.gov.uk/media/abc123/LAHS_open_data_1978-79_to_2025-26.csv"
  )
  expect_match(socialhousingR:::govuk_find_asset(txt, "^LAHS_accessible_open_data.*\\.ods$"), "def456")
  expect_null(socialhousingR:::govuk_find_asset(txt, "^nothing$"))
})

test_that("cache helpers work in a temporary directory", {
  dir <- withr::local_tempdir()
  withr::local_options(socialhousingR.cache_dir = dir, rlib_message_verbosity = "quiet")
  expect_equal(sh_cache_dir(), dir)
  expect_equal(nrow(sh_cache_info()), 0)
  writeLines("x", file.path(dir, "lahs.csv"))
  expect_equal(sh_cache_info()$file, "lahs.csv")
  expect_equal(sh_cache_clear(), 1)
})

test_that("year helpers round-trip", {
  expect_equal(socialhousingR:::year_label(c(1999L, 2024L)), c("1999-00", "2024-25"))
  expect_equal(socialhousingR:::year_start(c("1999-00", "2024-25")), c(1999L, 2024L))
})

test_that("citation names the file used", {
  withr::local_options(rlib_message_verbosity = "quiet")
  x <- sh_lahs(names = "code", file = test_path("fixtures", "sample_lahs.csv"))
  expect_match(suppressMessages(sh_cite(x))[1], "Local Authority Housing Statistics")
  expect_match(suppressMessages(sh_cite())[1], "Open Government Licence")
})
