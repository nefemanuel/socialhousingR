fx <- function(x) test_path("fixtures", x)

test_that("years can be given as numbers or labels, and junk is refused", {
  a <- sh_lahs("a1a", years = 2022, file = fx("sample_lahs.csv"))
  b <- sh_lahs("a1a", years = "2022-23", file = fx("sample_lahs.csv"))
  expect_equal(a, b, ignore_attr = TRUE)
  for (bad in list("abc", NA, 2020.5, -1, TRUE, character())) {
    expect_error(sh_lahs("a1a", years = bad, file = fx("sample_lahs.csv")),
                 class = "socialhousingR_bad_argument")
  }
})

test_that("years outside the data stop with a clear error in every reader", {
  expect_error(sh_lahs("a1a", years = 1900, file = fx("sample_lahs.csv")),
               class = "socialhousingR_no_data")
  expect_error(sh_revenue(years = 1900, file = fx("sample_revenue.csv")),
               class = "socialhousingR_no_data")
  expect_error(sh_live_table(115, years = 1900, file = fx("sample_live_table_115.ods")),
               class = "socialhousingR_no_data")
  expect_error(sh_sales(years = 1900, file = fx("sample_sales.csv")),
               class = "socialhousingR_no_data")
})

test_that("measure names must be text", {
  expect_error(sh_lahs(NA, file = fx("sample_lahs.csv")), class = "socialhousingR_bad_argument")
  expect_error(sh_lahs(1, file = fx("sample_lahs.csv")), class = "socialhousingR_bad_argument")
  expect_error(sh_revenue(NA, file = fx("sample_revenue.csv")), class = "socialhousingR_bad_argument")
  expect_error(sh_find(NA), class = "socialhousingR_bad_argument")
  expect_error(sh_define(NA), class = "socialhousingR_bad_argument")
})

test_that("file arguments are checked before reading", {
  expect_error(sh_lahs("a1a", file = tempdir()), class = "socialhousingR_bad_argument")
  expect_error(sh_lahs("a1a", file = c("a.csv", "b.csv")), class = "socialhousingR_bad_argument")
  expect_error(sh_lahs("a1a", file = "/no/such/file.csv"), "File not found")
  empty <- withr::local_tempfile(fileext = ".csv")
  file.create(empty)
  expect_error(sh_lahs("a1a", file = empty), class = "socialhousingR_unreadable_file")
  expect_error(sh_live_table(115, file = fx("sample_lahs.csv")),
               class = "socialhousingR_unreadable_file")
  expect_error(sh_ro4_annual(fx("sample_lahs.csv")), class = "socialhousingR_unreadable_file")
  expect_error(sh_dictionary("lahs", file = fx("sample_lahs.csv")),
               class = "socialhousingR_unreadable_file")
  expect_error(sh_lahs("a1a", file = fx("sample_lahs.csv"), refresh = "yes"),
               class = "socialhousingR_bad_argument")
})

test_that("a live table file is not relabelled as another table", {
  expect_error(sh_live_table(115, file = fx("sample_live_table_691.ods")),
               class = "socialhousingR_wrong_file")
  expect_error(sh_live_table(115, file = fx("sample_live_table_702.xlsx")),
               class = "socialhousingR_wrong_file")
  expect_error(sh_live_table(c(115, 704), file = fx("sample_live_table_115.ods")),
               class = "socialhousingR_bad_argument")
  expect_error(sh_live_table(NA, file = fx("sample_live_table_115.ods")),
               class = "socialhousingR_bad_argument")
})

test_that("a revenue workbook is not read as a capital one", {
  expect_error(sh_cor_annual(fx("sample_ro4_2012-13.xlsx")), class = "socialhousingR_wrong_file")
})

test_that("annual_files must be workbooks", {
  expect_error(
    sh_housing_finance("all", annual_files = fx("sample_lahs.csv"),
                       revenue_file = fx("sample_revenue.csv"),
                       capital_file = fx("sample_capital.csv"), history = FALSE),
    class = "socialhousingR_bad_argument")
})

test_that("sales choices give a clear error", {
  expect_error(sh_sales(type = "right_to_buy", file = fx("sample_sales.csv")), "must be one of")
  expect_error(sh_sales(landlord = "martians", file = fx("sample_sales.csv")), "must be one of")
})

test_that("per-person and deflator inputs are checked", {
  d <- data.frame(la_code = "E09000019", year_start = 2015L, value = 5000)
  expect_error(sh_per_person(d, data.frame(la_code = "E09000019", year = 2015L, population = 0)),
               class = "socialhousingR_bad_argument")
  expect_equal(sh_deflate(d, base_year = "2015-16")$value_real, 5000)
  expect_error(sh_deflate(d, base_year = c(2015, 2016)), class = "socialhousingR_bad_argument")
  expect_warning(sh_deflate(sh_deflate(d, 2015), 2015), "already has")
})

test_that("sales with no authority keep a row but no code", {
  f <- withr::local_tempfile(fileext = ".csv")
  x <- readLines(fx("sample_sales.csv"))
  hdr <- strsplit(x[1], ",")[[1]]
  row <- strsplit(x[2], ",(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)", perl = TRUE)[[1]]
  row[hdr == "LA_Code"] <- "Unknown LA"
  row[hdr == "LA_Name"] <- ""
  writeLines(c(x, paste(row, collapse = ",")), f)
  out <- sh_sales(landlord = c("local_authority", "housing_association"),
                  type = c("sale", "demolition"), file = f)
  expect_true(any(is.na(out$la_code)))
  expect_equal(unique(out$la_name[is.na(out$la_code)]), "Unknown local authority")
  expect_false(anyNA(out$la_name))
})
