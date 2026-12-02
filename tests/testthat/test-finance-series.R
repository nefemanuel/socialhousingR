skip_if_not_installed("readxl")
fx_dir <- test_path("fixtures")
series <- function(...) {
  sh_housing_finance(..., revenue_file = file.path(fx_dir, "sample_revenue.csv"),
                     capital_file = file.path(fx_dir, "sample_capital.csv"), history = FALSE)
}
samples <- list.files(fx_dir, pattern = "^sample_(ro4|cor).*\\.xlsx$", full.names = TRUE)

test_that("concepts are listed with their old and new sources", {
  cw <- sh_housing_finance()
  expect_true(all(c("hra_repairs", "gf_housing_net", "capital_housing") %in% cw$measure))
  expect_false(anyDuplicated(cw$measure) > 0)
  expect_true(all(cw$landlord %in% c("local_authority", "area")))
  expect_true(all(cw$scope %in% c("social housing", "not social housing", "mixed")))
  expect_equal(cw$scope[cw$measure == "ta_net"], "not social housing")
  expect_equal(cw$scope[cw$measure == "hra_repairs"], "social housing")
})

test_that("modern data alone gives the modern years", {
  x <- series("hra_repairs")
  expect_equal(sort(unique(x$year_start)), c(2022L, 2023L))
  expect_equal(unique(x$source), "multi-year")
  expect_equal(unique(x$landlord), "local_authority")
  expect_equal(x$value[x$la_name == "Islington" & x$year_start == 2022], -7)
  expect_equal(attr(x, "sh_unit"), "GBP thousands, cash terms")
})

test_that("annual workbooks extend the series backwards without double counting", {
  # The capital fixture pads its sheet with filler rows that share one area
  # code, so the reader reports the duplicates and keeps the first of each.
  expect_warning(
    x <- series(c("hra_repairs", "gf_housing_net", "capital_hra"), annual_files = samples),
    class = "socialhousingR_duplicate_rows"
  )
  rep <- x[x$measure == "hra_repairs", ]
  expect_equal(sort(unique(rep$year_start)), c(2012L, 2016L, 2022L, 2023L))
  expect_equal(rep$value[rep$la_name == "Islington" & rep$year_start == 2016], 700.5)
  expect_equal(rep$value[rep$la_name == "Islington" & rep$year_start == 2012], 321)
  expect_equal(unique(rep$source[rep$year_start < 2020]), "annual workbook")
  cap <- x[x$measure == "capital_hra", ]
  expect_equal(sort(unique(cap$year_start)), c(2017L, 2022L, 2023L))
  expect_equal(cap$value[cap$la_name == "Allerdale" & cap$year_start == 2017], 50)
  expect_false(anyDuplicated(x[, c("la_code", "year_start", "measure")]) > 0)
  expect_false(any(x$la_name == "Cumbria"))                 # counties are not housing authorities
})

test_that("a folder of workbooks, years and current boundaries all work", {
  withr::local_options(rlib_message_verbosity = "quiet")
  x <- series("gf_housing_net", annual_files = fx_dir, years = 2022,
              geography = "current")
  expect_equal(unique(x$year_start), 2022L)
  expect_equal(x$value[x$la_code == "E06000063"], 60)
  expect_equal(x$la_name[x$la_code == "E06000063"], "Cumberland")
  expect_error(series("not_a_concept"), "sh_housing_finance")
})

test_that("homelessness measures are built from their component lines", {
  hm <- file.path(fx_dir, "sample_revenue_homelessness.csv")
  cs <- c("bb_net", "ta_net",
          "homelessness_net")
  x <- sh_housing_finance(cs, revenue_file = hm, annual_files = samples)
  val <- function(concept, la, yr) x$value[x$measure == concept & x$la_name == la & x$year_start == yr]
  # 2018-19: lines are added; the homelessness total includes administration
  expect_equal(val("bb_net", "Islington", 2018), 10)
  expect_equal(val("ta_net", "Islington", 2018), 15)
  expect_equal(val("homelessness_net", "Islington", 2018), 18)
  # 2020-21: new lines; temporary accommodation leaves out its administration
  # line and the published homelessness total is used as it stands
  expect_equal(val("bb_net", "Islington", 2020), 30)
  expect_equal(val("ta_net", "Islington", 2020), 36)
  expect_equal(val("homelessness_net", "Islington", 2020), 50)
  expect_length(val("homelessness_net", "Hackney", 2020), 0)   # did not submit
  # 2012-13 comes from the annual workbook
  expect_equal(val("bb_net", "Islington", 2012), 70)
  expect_equal(unique(x$source[x$year_start == 2012]), "annual workbook")
  expect_false(anyDuplicated(x[, c("la_code", "year_start", "measure")]) > 0)
  expect_equal(unique(x$landlord), "area")
  expect_equal(unique(x$scope), "not social housing")
})

test_that("every figure names the file it came from", {
  out <- sh_housing_finance("all", revenue_file = test_path("fixtures", "sample_revenue.csv"),
                            capital_file = test_path("fixtures", "sample_capital.csv"))
  expect_true("source_file" %in% names(out))
  expect_false(anyNA(out$source_file))
  expect_true(all(out$source_file[out$source == "multi-year"] %in%
                    c("sample_revenue.csv", "sample_capital.csv")))
  old <- out[out$source == "annual workbook", ]
  expect_gt(nrow(old), 0)
  expect_true(all(old$source_file %in% sh_finance_workbooks()$file))
  expect_true(any(grepl("outturn", sh_cite(out))))
})

test_that("the workbook register gives a link and a page for each file", {
  reg <- sh_finance_workbooks()
  expect_equal(nrow(reg), 51)
  expect_false(anyDuplicated(reg$file) > 0)
  expect_true(all(grepl("^https://assets\\.publishing\\.service\\.gov\\.uk/media/", reg$url)))
  expect_true(all(grepl("^https://www\\.gov\\.uk/government/", reg$page)))
  expect_equal(range(reg$year_start), c(2000L, 2017L))
  expect_equal(sum(!is.na(reg$archive)), 14)
  expect_true(all(is.na(reg$path)) || is.character(reg$path))
  expect_gt(sum(reg$in_series), 40)
  expect_error(sh_finance_workbooks(download = "yes"), class = "socialhousingR_bad_argument")
})

test_that("workbooks already in the cache are found without downloading", {
  dir <- withr::local_tempdir()
  withr::local_options(socialhousingR.cache_dir = dir)
  dir.create(file.path(dir, "finance_workbooks"))
  file.copy(test_path("fixtures", "sample_ro4_2012-13.xlsx"),
            file.path(dir, "finance_workbooks", "RO4_2015-16.xlsx"))
  reg <- sh_finance_workbooks()
  expect_equal(sum(!is.na(reg$path)), 1)
  expect_equal(basename(reg$path[!is.na(reg$path)]), "RO4_2015-16.xlsx")
})
