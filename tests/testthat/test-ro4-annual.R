skip_if_not_installed("readxl")
fxa <- function(y) test_path("fixtures", paste0("sample_ro4_", y, ".xlsx"))

test_that("a workbook with line numbers and an ONS code column is read", {
  x <- sh_ro4_annual(fxa("2016-17"))
  expect_equal(unique(x$year_start), 2016L)
  expect_equal(unique(x$year), "2016-17")
  expect_equal(length(unique(x$la_lgf_code)), 4)                 # England row dropped
  isl <- x[x$la_name == "Islington", ]
  expect_equal(isl$la_code[1], "E09000019")
  expect_equal(isl$value[isl$line == "Housing strategy, advice and enabling" & isl$measure == "tot_exp"], 9)
  rep <- isl[isl$line == "Repairs and maintenance", ]
  expect_equal(rep$value, 700.5)
  expect_equal(rep$measure, "net_tot_cst")
  expect_equal(rep$section, "Housing Revenue Account Expenditure")
  expect_equal(rep$line_no, 121L)
  expect_equal(rep$landlord, "local_authority")
  expect_equal(unique(x$landlord[x$line == "TOTAL HOUSING SERVICES (GFRA only)"]), "area")
  expect_true(is.na(x$la_code[x$la_name == "Lee Valley Regional Park Authority"][1]))
  expect_equal(attr(x, "sh_unit"), "GBP thousands, cash terms")
})

test_that("a workbook with split headings and no ONS codes is read", {
  x <- sh_ro4_annual(fxa("2008-09"))
  expect_equal(unique(x$year_start), 2008L)
  expect_setequal(unique(x$measure), c("empl", "run_exp", "tot_exp", "net_tot_cst"))
  expect_equal(unique(x$line), c("Housing strategy advice and enabling",
                                 "TOTAL HOUSING SERVICES (GFRA only)"))
  expect_equal(x$la_code[x$la_name == "Allerdale"][1], "E07000026")   # from the E-code lookup
  expect_equal(x$la_code[x$la_name == "Durham City"][1], "E07000056") # matched by name
  expect_true(is.na(x$la_code[x$la_name == "Durham"][1]))             # the county is not a housing authority
  expect_equal(x$value[x$la_name == "Durham City" & x$measure == "net_tot_cst" &
                         x$line == "TOTAL HOUSING SERVICES (GFRA only)"], 15)
})

test_that("a workbook split over several sheets is combined", {
  x <- sh_ro4_annual(fxa("2012-13"))
  expect_equal(unique(x$year_start), 2012L)
  isl <- x[x$la_name == "Islington", ]
  bb <- isl[isl$line == "Bed/breakfast accommodation", ]
  expect_setequal(bb$measure, c("empl", "run_exp", "tot_exp", "sfc", "oth_inc", "tot_inc",
                                "net_cur_exp", "cap_items", "net_tot_cst"))
  expect_equal(bb$value[bb$measure == "net_tot_cst"], 72)
  expect_equal(unique(bb$section), "Homelessness")
  rep <- isl[isl$line == "Repairs and maintenance", ]
  expect_equal(nrow(rep), 1)                       # merged columns collapse to one
  expect_equal(rep$value, 321)
  expect_equal(rep$section, "Housing Revenue Account (HRA)")
  expect_equal(rep$landlord, "local_authority")
  expect_false(anyDuplicated(x[, c("la_lgf_code", "line", "measure")]) > 0)
})

test_that("a workbook without a data sheet is reported", {
  expect_error(sh_ro4_annual(test_path("fixtures", "sample_lahs.csv")))
})
