lahs_file <- function() test_path("fixtures", "sample_lahs.csv")

test_that("measure names can be typed loosely", {
  a <- suppressMessages(sh_lahs("council stock", file = lahs_file()))
  b <- suppressMessages(sh_lahs("Council-Stock", file = lahs_file()))
  expect_true("council_stock" %in% names(a))
  expect_true("council_stock" %in% names(b))
  expect_equal(tidy_measures(c("a1a", "vacancy rate", "not a thing"), "lahs"),
               c("a1a", "vacancy_rate", "not a thing"))
})

test_that("an unknown measure comes back with suggestions and a search", {
  err <- tryCatch(sh_lahs("waitng_list", file = lahs_file()), error = function(e) e)
  expect_s3_class(err, "socialhousingR_bad_argument")
  msg <- paste(conditionMessage(err), collapse = " ")
  expect_match(msg, "waiting_list")
  expect_match(msg, "sh_find")
  expect_equal(suggest_measures("waitng_list", "lahs")[1], "waiting_list")
  expect_true(any(grepl("^vacant", suggest_measures("empty homes", "lahs"))))
})

test_that("the search understands everyday words", {
  expect_true("vacant_council" %in% suppressMessages(sh_find("empty homes"))$name)
  expect_true("rtb_sales" %in% suppressMessages(sh_find("rtb sold"))$name)
  expect_message(sh_find("bungalows"), "Nothing matches")
  expect_message(hit <- sh_find("council houses zzzz"), "of the 3 words")
  expect_gt(nrow(hit), 0)
})

test_that("place names are matched without punctuation and by whole words", {
  d <- data.frame(la_code = c("E1", "E2", "E3", "E4", "E5"),
                  la_name = c("St. Helens", "Kingston upon Hull, City of", "Solihull",
                              "Newcastle upon Tyne", "Newcastle-under-Lyme"))
  expect_equal(resolve_la("St Helens", d), "St. Helens")
  expect_equal(resolve_la("hull", d), "Kingston upon Hull, City of")
  expect_equal(resolve_la("newcastle under lyme", d), "Newcastle-under-Lyme")
  expect_error(resolve_la("Newcastle", d), "more than one")
  expect_error(check_la_only("Kent", d), "not a local authority")
  expect_equal(near_matches("Hackny", c("Bracknell Forest", "Hackney"))[1], "Hackney")
})

test_that("a small wide table is plotted without naming the measure", {
  skip_if_not_installed("ggplot2")
  x <- suppressMessages(sh_lahs(c("a1a", "c1a"), file = lahs_file()))
  p <- suppressMessages(sh_plot(x, la = x$la_name[1]))
  expect_s3_class(p, "ggplot")
})

test_that("returns that were not submitted are pointed out", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c(
    "local_authority,local_authority_code,LAD24NM,LAD24CD,Year,status,a1a",
    "Hackney,E09000012,Hackney,E09000012,2019-20,Submitted,100",
    "Sefton,E08000014,Sefton,E08000014,2019-20,Not submitted,0"
  ), path)
  rlang::reset_message_verbosity("socialhousingR_lahs_status")
  expect_message(out <- sh_lahs("a1a", file = path), "did not submit")
  expect_equal(out$status, c("Submitted", "Not submitted"))
})
