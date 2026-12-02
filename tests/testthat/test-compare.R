fx <- test_path("fixtures", "sample_lahs.csv")

test_that("a wide table is compared by column", {
  x <- sh_lahs(names = "code", file = fx)
  cmp <- sh_compare(x, c("Adur", "Carlisle"), "a1a")
  expect_named(cmp, c("year_start", "year", "Adur", "Carlisle", "difference", "ratio"))
  expect_equal(cmp$year_start, c(1999L, 2021L, 2022L))
  expect_equal(cmp$Adur, c(3000, 2500, 2490))
  expect_equal(cmp$Carlisle, c(NA, 100, 90))
  expect_equal(cmp$difference[2], 2400)
  expect_equal(cmp$ratio[2], 25)
  expect_error(sh_compare(x, c("Adur", "Carlisle")), "one column name")
  expect_error(sh_compare(x, c("Adur", "Carlisle"), "zzz"), "not in the table")
})

test_that("authorities are matched by code, part of a name, and years", {
  x <- sh_lahs(names = "code", file = fx)
  cmp <- sh_compare(x, c("E07000223", "copel", "Allerdale"), "c1a", years = 2022)
  expect_named(cmp, c("year_start", "year", "Adur", "Copeland", "Allerdale"))
  expect_equal(nrow(cmp), 1)
  expect_equal(cmp$Copeland, 1300)
  expect_error(sh_compare(x, c("Adur", "Nowhere"), "a1a"), "No authority matches")
  expect_error(sh_compare(x, c("Adur", "a"), "a1a"), "more than one authority")
})

test_that("a long table is compared by measure", {
  x <- sh_lahs(names = "code", file = fx, format = "long", drop = "none")
  cmp <- sh_compare(x, c("Adur", "Carlisle"), "a1a")
  expect_equal(cmp$Adur, c(3000, 2500, 2490))
  expect_error(sh_compare(x, c("Adur", "Carlisle")), "several measures")
  expect_error(sh_compare(x, c("Adur", "Carlisle"), "a1b"), "Did you mean")
  one <- sh_lahs("a1a", file = fx, format = "long", drop = "none")
  expect_equal(sh_compare(one, c("Adur", "Carlisle"))$Carlisle, c(NA, 100, 90))
})
