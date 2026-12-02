skip_if_not_installed("readxl")
fxc <- function(n) test_path("fixtures", n)

test_that("service labels are read from within their block of columns", {
  x <- sh_cor_annual(fxc("sample_cor1_2007-08.xlsx"))
  expect_equal(unique(x$year_start), 2007L)
  expect_equal(unique(x$form), "COR 1")
  expect_equal(unique(x$group), "Total Housing")
  expect_equal(unique(x$measure), c("Acquisition of land & existing buildings",
                                    "New construction conversion & renovation", "Vehicles"))
  isl <- x[x$la_name == "Islington", ]
  expect_equal(isl$value, c(11, 20, 30))
  expect_equal(isl$la_code[1], "E09000019")
  expect_equal(unique(x$landlord), "area")
  all_items <- sh_cor_annual(fxc("sample_cor1_2007-08.xlsx"), items = "all")
  expect_equal(unique(all_items$group), c("Total Education", "Total Housing"))
  expect_equal(length(unique(all_items$la_lgf_code)), 60)        # England row dropped
})

test_that("split headings, line numbers and financing columns are read", {
  x <- sh_cor_annual(fxc("sample_cor4_2007-08.xlsx"))
  expect_equal(unique(x$form), "COR 4")
  h <- x[x$sheet == "Data_col1" & x$la_name == "Allerdale", ]
  expect_equal(h$group, c("Housing", "Housing"))
  expect_equal(h$measure, c("Total Capital Expenditure", "Total Capital Receipts"))
  expect_equal(h$value, c(100, 7))
  f <- x[x$sheet == "Data_col2" & x$la_name == "Allerdale", ]
  expect_equal(f$value, c(4, 9))
  expect_true(all(is.na(f$group)))
  expect_equal(unique(f$landlord), "local_authority")
})

test_that("item codes in 2017-18 workbooks are returned and used for labels", {
  x <- sh_cor_annual(fxc("sample_cor_a1_201803.xlsx"))
  expect_equal(unique(x$year_start), 2017L)
  expect_equal(unique(x$item), c("EandR1_houshratot_exptot", "EandR1_houstot_exptot"))
  expect_equal(unique(x$landlord[x$item == "EandR1_houshratot_exptot"]), "local_authority")
  expect_equal(unique(x$landlord[x$item == "EandR1_houstot_exptot"]), "area")
  expect_equal(unique(x$group[x$item == "EandR1_houshratot_exptot"]), "Housing (HRA)")
  expect_equal(x$value[x$la_name == "Allerdale" & x$item == "EandR1_houstot_exptot"], 60)
})

test_that("year is read from file names and titles", {
  expect_equal(socialhousingR:::cor_year("Capital_Outturn_Return__COR4__2007-08_data.xls"), 2007L)
  expect_equal(socialhousingR:::cor_year("201803_COR_B_REVISED.xlsx"), 2017L)
  expect_equal(socialhousingR:::cor_year(c("data.xlsx", "COR A1 1718 (revised)")), 2017L)
  expect_true(is.na(socialhousingR:::cor_year("data.xlsx")))
})
