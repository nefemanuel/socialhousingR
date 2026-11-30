test_that("the housing statistics come before the live tables in a search", {
  hit <- sh_find("council stock")
  expect_equal(hit$source[1], "lahs")
  expect_equal(hit$name[1], "council_stock")
  expect_lt(match("lahs", hit$source), match("live_table", hit$source))
  expect_equal(sh_find("waiting list")$name[1], "waiting_list")
})

test_that("money is found in the finance series first", {
  expect_equal(sh_find("temporary accommodation")$source[1], "finance")
  expect_equal(sh_find("repairs")$name[1], "hra_repairs")
})

test_that("a search word has to start a word", {
  hit <- sh_find("rent")
  expect_false("gf_housing_net" %in% hit$name)   # "current" is not "rent"
  expect_true("hra_rents" %in% hit$name)
  expect_equal(nrow(sh_find("(x")), 0L)          # punctuation is not a pattern
})

test_that("see_also says when another source is the better choice", {
  stock <- sh_find("council stock")
  expect_match(stock$see_also[stock$name == "council_stock" & stock$source == "lahs"], "sh_live_table(116)", fixed = TRUE)
  expect_match(stock$see_also[stock$source == "live_table"][1], "sh_lahs", fixed = TRUE)
  starts <- sh_find("social rent starts")
  expect_true(all(grepl("Live table 1008", starts$see_also[starts$source == "lahs"])))
  expect_match(sh_find("starts all owners")$see_also[1], "Live table 1008")
})

test_that("every live table says how it stands next to the housing statistics", {
  reg <- sh_live_tables()
  expect_true(all(!is.na(reg$lahs) & nzchar(reg$lahs)))
  expect_match(reg$lahs[reg$table == "116"], "1978-79")
  expect_match(reg$lahs[reg$table == "702"], "source for rents")
})

test_that("reading a live table points to the longer series once", {
  rlang::reset_message_verbosity("socialhousingR_live_115")
  f <- test_path("fixtures", "sample_live_table_115.ods")
  expect_message(sh_live_table(115, file = f), "LAHS does not hold housing association stock")
})
