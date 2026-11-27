ods <- test_path("fixtures", "sample_lahs_dictionary.ods")

test_that("the dictionary sheet is read out of the ODS file", {
  d <- sh_dictionary(file = ods)
  expect_equal(d$code, c("a1a", "cc1a", "a4b", "zz9z"))   # id columns dropped
  expect_equal(d$description[1], "Local authority owned dwellings (test & example)")
  expect_equal(d$note[1], "First line second line")
  expect_equal(d$note[2], "")
  expect_equal(d$start_year, c(1978L, 1986L, 1997L, 2025L))
  expect_equal(d$end_year, c(NA, NA, 2013L, NA))
  expect_equal(d$section, c("a", "cc", "a", "zz"))
})

test_that("landlord labels come from the shipped table", {
  d <- sh_dictionary(file = ods)
  expect_equal(d$landlord, c("local_authority", "area", "local_authority", "unclassified"))
  expect_equal(d$landlord_basis, c("description", "description", "scope", NA))
})

test_that("search looks in code, description and note", {
  expect_equal(sh_dictionary(search = "waiting list", file = ods)$code, "cc1a")
  expect_equal(sh_dictionary(search = "second line", file = ods)$code, "a1a")
  expect_equal(nrow(sh_dictionary(search = "nothing here", file = ods)), 0)
})

test_that("the sheet is found whatever the chunk size", {
  whole <- socialhousingR:::ods_sheet_xml(ods, "dictionary")
  for (chunk in c(37, 64, 1000, 5000)) {
    expect_identical(socialhousingR:::ods_sheet_xml(ods, "dictionary", chunk = chunk), whole)
  }
  expect_error(socialhousingR:::ods_sheet_xml(ods, "no_such_sheet"),
               class = "socialhousingR_layout_error")
})

test_that("the shipped variable table is complete and well formed", {
  v <- socialhousingR:::sh_extdata("lahs_variables.csv")
  expect_equal(nrow(v), 605)
  expect_false(anyDuplicated(v$code) > 0)
  expect_true(all(v$landlord %in% c("local_authority", "housing_association",
                                    "other_provider", "private_sector", "area",
                                    "unclassified")))
  expect_equal(sum(v$landlord == "unclassified"), 7)
  expect_equal(v$landlord[v$code == "cc1a"], "area")
  expect_equal(v$landlord[v$code == "d11a"], "housing_association")
  expect_equal(v$landlord[v$code == "h5a"], "local_authority")
})
