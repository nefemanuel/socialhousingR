cp <- test_path("fixtures", "sample_capital.csv")

test_that("capital returns housing items for housing authorities", {
  x <- sh_capital(names = "code", file = cp)
  expect_equal(nrow(x), 6)
  expect_equal(names(x)[13:16], c("EandR1_houshratot_exptot", "EandR1_housgfcftot_exptot",
                                  "FIN1_finfundmrr_amthra", "MRR_mrrend_amt"))
  expect_false("EandR1_eduerlprm_explndbld" %in% names(x))
  expect_equal(x$year_start[1], 2022L)
  expect_equal(unique(x$la_subclass), c("SD", "LB", "UA"))
  expect_equal(x$EandR1_houshratot_exptot[x$la_name == "Islington" & x$year_start == 2022], 400)
})

test_that("items, form, totals and authorities select as documented", {
  expect_true("EandR1_eduerlprm_explndbld" %in% names(sh_capital(names = "code", file = cp, items = "all")))
  expect_equal(names(sh_capital(names = "code", file = cp, form = "MRR"))[13], "MRR_mrrend_amt")
  expect_equal(nrow(sh_capital(names = "code", file = cp, authorities = "all")), 7)
  tot <- sh_capital(names = "code", file = cp, totals = TRUE)
  expect_equal(sum(tot$status == "total"), 2)
  expect_error(sh_capital("EandR1_houshratot", file = cp), "Did you mean")
  expect_error(sh_capital(years = 1999, file = cp), "covers 2022-23 to 2023-24")
})

test_that("capital long format labels landlord and merges boundaries", {
  withr::local_options(rlib_message_verbosity = "quiet")
  l <- sh_capital(names = "code", file = cp, format = "long", drop = "none")
  lab <- tapply(l$landlord, l$code, unique)
  expect_equal(as.vector(lab[c("EandR1_houshratot_exptot", "EandR1_housgfcftot_exptot",
                            "FIN1_finfundmrr_amthra", "MRR_mrrend_amt")]),
               c("local_authority", "area", "local_authority", "local_authority"))
  expect_equal(unique(l$flag[l$la_name == "Islington" & l$year_start == 2023]), "[not submitted]")
  cur <- sh_capital("EandR1_houshratot_exptot", file = cp, geography = "current")
  expect_equal(cur$EandR1_houshratot_exptot[cur$la_code == "E06000063" & cur$year_start == 2022], 80)
  expect_equal(cur$la_name[cur$la_code == "E06000063"], c("Cumberland", "Cumberland"))
})

test_that("the capital dictionary is read from the metadata file", {
  d <- sh_dictionary("capital", file = test_path("fixtures", "sample_capital_metadata.ods"))
  expect_equal(d$code, c("EandR1_houshratot_exptot", "EandR1_housgfcftot_exptot", "MRR_mrrend_amt"))
  expect_equal(d$description[1], "Housing (HRA) - Total capital expenditure")
  expect_equal(d$start_year, c(2018L, 2018L, 2018L))
  expect_equal(d$end_year[3], 2022L)
  expect_equal(d$landlord, c("local_authority", "area", "local_authority"))
  expect_equal(d$form_row[1], "R16")
})
