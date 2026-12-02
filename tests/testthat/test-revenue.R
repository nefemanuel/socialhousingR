rv <- test_path("fixtures", "sample_revenue.csv")
quiet <- function() withr::local_options(rlib_message_verbosity = "quiet", .local_envir = parent.frame())

test_that("revenue returns housing authorities, RO4 only, without totals", {
  x <- sh_revenue(names = "code", file = rv)
  expect_equal(nrow(x), 6)                       # county, police and totals dropped
  expect_false(any(x$la_subclass %in% c("Shire County", "Police", "Eng")))
  expect_named(x, c("nation", "la_code", "la_name", "la_class", "la_subclass", "year",
                    "year_start", "year_end", "period_start", "period_end", "frequency", "status",
                    "RO4_housgfcftot_net_cur_exp", "RO4_hraexprepair_net_tot_cst"))
  expect_equal(x$year_start[1], 2022L)                 # year ending March 2023
  expect_equal(x$year[1], "2022-23")
  expect_equal(x$period_end[1], as.Date("2023-03-31"))
  expect_equal(attr(x, "sh_unit"), "GBP thousands, cash terms")
  expect_equal(x$RO4_hraexprepair_net_tot_cst[x$la_name == "Islington" & x$year_start == 2022], -7)
})

test_that("authorities, totals, form, variables and years select rows and columns", {
  expect_equal(nrow(sh_revenue(names = "code", file = rv, authorities = "all")), 8)
  tot <- sh_revenue(names = "code", file = rv, totals = TRUE)
  expect_equal(sum(tot$status == "total"), 2)
  expect_true("RG_granttot_tot_grant" %in% names(sh_revenue(names = "code", file = rv, form = c("RG", "RO4"))))
  one <- sh_revenue("ro4_hraexprepair_net_tot_cst", years = 2023, file = rv)
  expect_equal(nrow(one), 2)
  expect_equal(names(one)[13], "RO4_hraexprepair_net_tot_cst")
  expect_error(sh_revenue("RO4_hraexprepair", file = rv), "Did you mean")
  expect_error(sh_revenue(form = "RO9", file = rv), "Forms in the file")
  expect_error(sh_revenue(years = 2001, file = rv), "covers 2022-23 to 2023-24")
  expect_error(sh_revenue(names = "code", file = rv, totals = TRUE, geography = "current"), "cannot be combined")
})

test_that("long format labels landlord and flags non-submission", {
  x <- sh_revenue(names = "code", file = rv, format = "long")
  expect_equal(unique(x$landlord[x$code == "RO4_hraexprepair_net_tot_cst"]), "local_authority")
  expect_equal(unique(x$landlord[x$code == "RO4_housgfcftot_net_cur_exp"]), "area")
  ns <- x[x$la_name == "Islington" & x$year_start == 2023, ]
  expect_true(all(is.na(ns$value)))
  expect_equal(unique(ns$flag), "[not submitted]")
  expect_equal(nrow(sh_revenue(names = "code", file = rv, format = "long", drop = "missing")),
               sum(!is.na(x$value)))
  expect_equal(socialhousingR:::revenue_landlord(
    c("RO4_housgfcfbnf_non_hra_rbt_dsp_tot_exp", "RS_hraexptot_net_tot_cst", "RO2_x")),
    c("area", "local_authority", "not_applicable"))
})

test_that("current geography merges districts and keeps totals", {
  quiet()
  pub <- sh_revenue(names = "code", file = rv)
  cur <- sh_revenue(names = "code", file = rv, geography = "current")
  expect_equal(nrow(cur), 4)
  c22 <- cur[cur$la_code == "E06000063" & cur$year_start == 2022, ]
  expect_equal(c22$la_name, "Cumberland")
  expect_equal(c22$RO4_housgfcftot_net_cur_exp, 60)
  expect_true(is.na(c22$RO4_hraexprepair_net_tot_cst))   # one part missing
  expect_equal(c22$la_subclass, "Shire District")
  expect_equal(sum(cur$RO4_housgfcftot_net_cur_exp, na.rm = TRUE),
               sum(pub$RO4_housgfcftot_net_cur_exp, na.rm = TRUE))
})

test_that("the revenue dictionary is read from the metadata file", {
  d <- sh_dictionary("revenue", file = test_path("fixtures", "sample_revenue_metadata.ods"))
  expect_equal(nrow(d), 3)                       # identifying columns dropped
  r <- d[d$code == "RO4_hraexprepair_net_tot_cst", ]
  expect_equal(r$description, "HRA expenditure - Repairs and maintenance")
  expect_equal(r$form, "RO4")
  expect_equal(r$form_row, "121")
  expect_equal(r$start_year, 2017L)
  expect_true(is.na(r$end_year))
  expect_equal(r$landlord, "local_authority")
  expect_equal(d$end_year[d$code == "RO4_old_line_tot_exp"], 2019L)
  expect_equal(sh_dictionary("revenue", search = "repairs",
                             file = test_path("fixtures", "sample_revenue_metadata.ods"))$code,
               "RO4_hraexprepair_net_tot_cst")
})

test_that("a changed layout is reported", {
  bad <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("year,code,x", "2023,E1,5"), bad)
  expect_error(sh_revenue(file = bad), class = "socialhousingR_layout_error")
})
