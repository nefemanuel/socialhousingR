fx <- test_path("fixtures", "sample_lahs.csv")

test_that("wide output has the standard frame and numeric values", {
  x <- sh_lahs(names = "code", file = fx)
  expect_s3_class(x, "tbl_df")
  expect_equal(nrow(x), 9)
  expect_named(x, c("nation", "la_code", "la_name", "year", "year_start", "year_end",
                    "period_start", "period_end", "frequency", "status",
                    "a1a", "a2ia", "c1a", "h1a"))
  expect_true(all(x$nation == "England"))
  expect_true(all(x$frequency == "annual"))
  expect_type(x$a1a, "double")
  expect_equal(x$a1a[1], 3000)          # thousands separator removed
  expect_true(is.na(x$a2ia[1]))         # [z] becomes NA
})

test_that("years are parsed into start year, label and period dates", {
  x <- sh_lahs(names = "code", file = fx)
  expect_equal(x$year_start[1], 1999L)
  expect_equal(x$year[1], "1999-00")
  expect_equal(x$period_start[1], as.Date("1999-04-01"))
  expect_equal(x$period_end[1], as.Date("2000-03-31"))
})

test_that("filters on years, variables and section work", {
  x <- sh_lahs(measures = c("C1A", "a1a"), years = 2022, file = fx)
  expect_equal(nrow(x), 4)
  expect_equal(names(x)[11:12], c("c1a", "a1a"))
  s <- sh_lahs(section = "a", names = "code", file = fx)
  expect_true(all(c("a1a", "a2ia") %in% names(s)))
  expect_false("c1a" %in% names(s))
  expect_true("c1a" %in% names(sh_lahs(section = "c", names = "code", file = fx)))
  expect_error(sh_lahs(years = 1900, file = fx), "covers 1999-00 to 2022-23")
  expect_error(sh_lahs(measures = "a1b", file = fx), "Did you mean")
  expect_error(sh_lahs(section = "q", names = "code", file = fx), "No LAHS variables")
})

test_that("long output keeps markers and labels the landlord", {
  x <- sh_lahs(measures = c("a2ia", "c1a"), file = fx, format = "long", drop = "none")
  expect_equal(nrow(x), 18)
  expect_true(all(c("measure", "code", "landlord", "value", "raw", "flag") %in% names(x)))
  first <- x[x$code == "a2ia" & x$year_start == 1999, ]
  expect_equal(first$flag, "[z]")
  expect_true(is.na(first$value))
  expect_equal(unique(x$landlord[x$code == "c1a"]), "unclassified")
  expect_equal(unique(x$landlord[x$code == "a2ia"]), "local_authority")
})

test_that("current geography sums merged authorities and preserves totals", {
  withr::local_options(rlib_message_verbosity = "quiet")
  pub <- sh_lahs(names = "code", file = fx, years = 2022)
  cur <- sh_lahs(names = "code", file = fx, years = 2022, geography = "current")
  expect_equal(nrow(cur), 2)
  cumb <- cur[cur$la_code == "E06000063", ]
  expect_equal(cumb$la_name, "Cumberland")
  expect_equal(cumb$a1a, 135)
  expect_equal(cumb$c1a, 5000)
  expect_equal(sum(cur$a1a), sum(pub$a1a))
  expect_equal(sum(cur$c1a), sum(pub$c1a))
})

test_that("a missing part makes the merged total missing, with a flag", {
  withr::local_options(rlib_message_verbosity = "quiet")
  cur <- sh_lahs(measures = "a2ia", file = fx, years = 2021,
                 geography = "current", format = "long", drop = "none")
  cumb <- cur[cur$la_code == "E06000063", ]
  expect_true(is.na(cumb$value))
  expect_equal(cumb$flag, "[incomplete]")
  expect_equal(cumb$status, "Imputed; Submitted")
  ok <- sh_lahs(measures = "a1a", file = fx, years = 2021,
                geography = "current", format = "long")
  expect_equal(ok$flag[ok$la_code == "E06000063"], "[aggregated]")
  expect_true(is.na(ok$flag[ok$la_code == "E07000223"]))
})

test_that("lookup maps published codes to current districts", {
  lk <- sh_la_lookup(file = fx)
  expect_equal(nrow(lk), 4)
  expect_equal(unique(lk$vintage), "LAD24")
  expect_equal(lk$current_code[lk$la_code == "E07000028"], "E06000063")
  expect_equal(lk$first_year[lk$la_code == "E07000223"], 1999L)
  expect_equal(lk$last_year[lk$la_code == "E07000223"], 2022L)
  shipped <- sh_la_lookup()
  expect_equal(nrow(shipped), 376)
  expect_equal(length(unique(shipped$current_code)), 296)
  expect_equal(shipped$current_name[shipped$la_code == "E07000026"], "Cumberland")
  expect_type(shipped$first_year, "integer")
})

test_that("provenance is attached and a changed layout is reported", {
  x <- sh_lahs(names = "code", file = fx)
  expect_match(attr(x, "sh_source")$source, "Local Authority Housing Statistics")
  bad <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("council,yr,a1a", "Adur,2021-22,5"), bad)
  expect_error(sh_lahs(file = bad), class = "socialhousingR_layout_error")
})

test_that("drop removes not-applicable or all missing rows in long format", {
  all_rows <- sh_lahs(names = "code", file = fx, format = "long", drop = "none")
  no_z <- sh_lahs(names = "code", file = fx, format = "long")
  no_na <- sh_lahs(names = "code", file = fx, format = "long", drop = "missing")
  expect_equal(nrow(all_rows), 36)
  expect_equal(nrow(no_z), 36 - sum(all_rows$flag %in% "[z]"))
  expect_false(any(no_z$flag %in% "[z]"))
  expect_true(any(no_z$flag %in% "[x]"))
  expect_equal(nrow(no_na), sum(!is.na(all_rows$value)))
  expect_false(anyNA(no_na$value))
  kept <- merge(no_na, all_rows, by = c("la_code", "year_start", "code"))
  expect_equal(kept$value.x, kept$value.y)
})
