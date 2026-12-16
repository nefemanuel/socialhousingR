# Regression tests for the red team of 11 December 2026.

# 1. Boundaries of a year, when an authority has been merged twice ----------

test_that("every authority that ended before a year maps to one authority of that year", {
  lk <- sh_extdata("la_lookup.csv")
  first <- as.integer(lk$first_year)
  last <- as.integer(lk$last_year)
  for (y in sort(unique(first[first > min(first)]))) {
    map <- boundary_map(y)
    ended <- last < y
    to <- map$to_code[match(lk$la_code[ended], map$la_code)]
    expect_false(anyNA(to), info = paste("boundaries of", y))
    in_place <- lk$la_code[first <= y & last >= y]
    expect_true(all(to %in% in_place), info = paste("boundaries of", y))
  }
})

test_that("Taunton Deane and West Somerset go into Somerset West and Taunton for 2019 to 2022", {
  x <- tibble::tibble(
    nation = "England",
    la_code = c("E07000190", "E07000191", "E07000190", "E07000191", "E07000246"),
    la_name = c("Taunton Deane", "West Somerset", "Taunton Deane", "West Somerset", "Somerset West and Taunton"),
    year = c("2017-18", "2017-18", "2018-19", "2018-19", "2019-20"),
    year_start = c(2017L, 2017L, 2018L, 2018L, 2019L),
    council_stock = c(5766, 0, 5752, 0, 5735)
  )
  for (y in 2019:2022) {
    out <- suppressMessages(regroup_areas(x, y))
    expect_equal(unique(out$la_code), "E07000246", info = y)
    expect_equal(unique(out$la_name), "Somerset West and Taunton", info = y)
    expect_equal(out$council_stock[order(out$year_start)], c(5766, 5752, 5735), info = y)
  }
  # On the boundaries of 2018 the two stay apart, and the later authority
  # cannot be split back.
  out <- suppressMessages(regroup_areas(x, 2018))
  expect_setequal(out$la_code, c("E07000190", "E07000191", "E07000246"))
})

# 2. Averages and rates are never added up ----------------------------------

test_that("every measure in the catalogue says whether it can be added", {
  cat <- sh_extdata("measures.csv")
  expect_true("additive" %in% names(cat))
  expect_true(all(cat$additive %in% c(TRUE, FALSE)))
  by_code <- function(code) as.logical(cat$additive[cat$source == "lahs" & tolower(cat$code) == code])
  expect_false(by_code("g1a"))
  expect_false(by_code("h14a"))
  expect_true(by_code("a1a"))
  expect_true(by_code("b2ab"))      # total sale price, thousands of pounds
  expect_false(by_code("f16c"))     # cost per dwelling
})

test_that("sh_totals() does not add averages named by their LAHS code", {
  x <- tibble::tibble(
    nation = "England",
    la_code = c("E09000012", "E09000019"),
    la_name = c("Hackney", "Islington"),
    year = "2023-24", year_start = 2023L,
    g1a = c(30, 50), h14a = c(98, 99)
  )
  expect_error(sh_totals(x), class = "socialhousingR_not_additive")
  x$a1a <- c(100, 200)
  expect_message(t <- sh_totals(x), "Not added")
  expect_equal(t$a1a, 300)
  expect_false(any(c("g1a", "h14a") %in% names(t)))
})

test_that("putting LAHS on today's boundaries does not add averages", {
  ids <- data.frame(la_code = c("E07000150", "E07000153", "E09000012"),
                    la_name = c("Corby", "Kettering", "Hackney"),
                    year_start = 2019L, status = "Submitted", stringsAsFactors = FALSE)
  parsed <- list(
    g1a = parse_values(c("21.6", "80.5", "30")),
    a1a = parse_values(c("4600", "3600", "21000"))
  )
  agg <- lahs_aggregate(ids, parsed, c("E06000061", "E06000061", "E09000012"),
                        c("North Northamptonshire", "North Northamptonshire", "Hackney"))
  nn <- agg$ids$la_code == "E06000061"
  expect_true(is.na(agg$parsed$g1a$value[nn]))
  expect_equal(agg$parsed$g1a$flag[nn], "[not additive]")
  expect_equal(agg$parsed$g1a$value[!nn], 30)
  expect_equal(agg$parsed$a1a$value[nn], 8200)
})

test_that("putting a table on the boundaries of a year does not add averages", {
  wide <- tibble::tibble(
    nation = "England",
    la_code = c("E07000190", "E07000191", "E09000012"),
    la_name = c("Taunton Deane", "West Somerset", "Hackney"),
    year = "2017-18", year_start = 2017L,
    council_stock = c(5766, 0, 21000), relet_days = c(20, 40, 30)
  )
  out <- suppressMessages(regroup_areas(wide, 2020))
  swt <- out$la_code == "E07000246"
  expect_equal(out$council_stock[swt], 5766)
  expect_true(is.na(out$relet_days[swt]))
  expect_equal(out$relet_days[!swt], 30)
  expect_message(regroup_areas(wide, 2020), "relet_days")

  long <- tibble::tibble(
    nation = "England",
    la_code = rep(c("E07000190", "E07000191"), 2),
    la_name = rep(c("Taunton Deane", "West Somerset"), 2),
    year = "2017-18", year_start = 2017L,
    measure = rep(c("council_stock", "relet_days"), each = 2),
    value = c(5766, 0, 20, 40), flag = NA_character_
  )
  out <- suppressMessages(regroup_areas(long, 2020))
  expect_equal(out$value[out$measure == "council_stock"], 5766)
  expect_true(is.na(out$value[out$measure == "relet_days"]))
  expect_equal(out$flag[out$measure == "relet_days"], "[not additive]")
})

# 3. sh_cache_clear() deletes only what the package wrote --------------------

test_that("sh_cache_clear() leaves files that are not the package's own", {
  dir <- withr::local_tempdir()
  withr::local_options(socialhousingR.cache_dir = dir)
  mine <- c("lahs.csv", "lahs.url", "lahs.checked", "registry_sources.csv", "registry_sources.tried",
            "rsh_landlords_2024.xlsx", "boundaries_la.geojson", "live_table_104.ods")
  theirs <- c("thesis.docx", "analysis.R", "lahs_notes.txt", "my_lahs.csv")
  file.create(file.path(dir, c(mine, theirs)))
  dir.create(file.path(dir, "finance_workbooks"))
  file.create(file.path(dir, "finance_workbooks", "RO4_2010-11.xls"))
  dir.create(file.path(dir, "chapters"))
  file.create(file.path(dir, "chapters", "one.docx"))

  n <- suppressMessages(sh_cache_clear())
  left <- list.files(dir, recursive = TRUE)
  expect_setequal(left, c(theirs, "chapters/one.docx"))
  expect_equal(n, length(mine) + 1L)
  expect_false(dir.exists(file.path(dir, "finance_workbooks")))
})

# 6. Finance totals for merged authorities are not partial ------------------

test_that("a finance total with a former authority missing is NA and flagged", {
  row <- function(code, name, year, value) data.frame(
    la_code = code, la_name = name, year_start = year, concept = "capital_housing",
    value = value, flag = NA_character_, source = "annual", source_item = "x", source_file = "f",
    stringsAsFactors = FALSE)
  # Cumberland was Allerdale, Carlisle and Copeland until 2023.
  x <- rbind(row("E07000026", "Allerdale", 2015L, 10), row("E07000028", "Carlisle", 2015L, 20),
             row("E07000026", "Allerdale", 2016L, 10), row("E07000028", "Carlisle", 2016L, 20),
             row("E07000029", "Copeland", 2016L, 30), row("E09000012", "Hackney", 2015L, 5))
  out <- finance_regroup(x)
  cum <- out[out$la_name == "Cumberland", ]
  expect_true(is.na(cum$value[cum$year_start == 2015]))
  expect_equal(cum$flag[cum$year_start == 2015], "[incomplete]")
  expect_equal(cum$value[cum$year_start == 2016], 60)
  expect_equal(cum$flag[cum$year_start == 2016], "[aggregated]")
  expect_equal(out$value[out$la_name == "Hackney"], 5)
  expect_true(is.na(out$flag[out$la_name == "Hackney"]))
})

# 7. sh_totals() counts the authorities behind each measure ------------------

test_that("the count of authorities is kept for each measure", {
  x <- tibble::tibble(
    nation = "England",
    la_code = c("E09000012", "E09000019", "E09000012", "E09000019"),
    la_name = c("Hackney", "Islington", "Hackney", "Islington"),
    year = c("1985-86", "1985-86", "1986-87", "1986-87"),
    year_start = c(1985L, 1985L, 1986L, 1986L),
    council_stock = c(100, 200, 110, 210),
    waiting_list = c(NA, NA, 10, NA)
  )
  t <- suppressMessages(sh_totals(x))
  expect_equal(t$authorities_council_stock, c(2L, 2L))
  expect_equal(t$authorities_waiting_list, c(0L, 1L))
  expect_false("authorities" %in% names(t))
  one <- suppressMessages(sh_totals(x[, names(x) != "waiting_list"]))
  expect_equal(one$authorities, c(2L, 2L))
  # A total of totals does not add the counts up as if they were figures.
  again <- suppressMessages(sh_totals(t))
  expect_equal(again$council_stock, t$council_stock)
})

# 8. sh_compare() reads place names the way sh_areas() does -------------------

test_that("sh_compare() matches whole words and does not read names as patterns", {
  x <- tibble::tibble(
    nation = "England",
    la_code = c("E06000010", "E08000029", "E06000023"),
    la_name = c("Kingston upon Hull", "Solihull", "Bristol, City of"),
    year = "2023-24", year_start = 2023L, council_stock = c(23000, 10000, 26000)
  )
  out <- suppressMessages(sh_compare(x, c("Hull", "bristol"), variable = "council_stock"))
  expect_true(all(c("Kingston upon Hull", "Bristol, City of") %in% names(out)))
  # Punctuation is ignored, so a stray bracket is not read as a pattern.
  odd <- suppressMessages(sh_compare(x, c("Bristol (", "Hull"), variable = "council_stock"))
  expect_equal(names(odd)[3:4], c("Bristol, City of", "Kingston upon Hull"))
  expect_equal(names(suppressMessages(sh_compare(x, "E08000029", variable = "council_stock")))[3], "Solihull")
  expect_error(sh_compare(x, "Nowhere", variable = "council_stock"), class = "socialhousingR_bad_argument")
})

# 9. A download that is not a data file is not cached -------------------------

test_that("a web page saved under a data file's name is recognised", {
  dir <- withr::local_tempdir()
  page <- file.path(dir, "lahs.csv")
  writeLines(c("<!DOCTYPE html>", "<html><body>Sign in to the Wi-Fi</body></html>"), page)
  expect_false(download_looks_right(page, "csv"))
  expect_error(check_download(page, "csv", "LAHS", "https://example.org/x.csv", "https://www.gov.uk/x"),
               "not kept", class = "socialhousingR_network_error")
  good <- file.path(dir, "good.csv")
  writeLines(c("local_authority,local_authority_code,Year", "Adur,E07000223,2023-24"), good)
  expect_true(download_looks_right(good, "csv"))
  fake <- file.path(dir, "rsh.xlsx")
  writeLines("<html>error</html>", fake)
  expect_false(download_looks_right(fake, "xlsx"))
  expect_true(download_looks_right(sh_example("rsh"), "xlsx"))
  expect_true(download_looks_right(sh_example("lahs"), "csv"))
  expect_true(download_looks_right(test_path("fixtures", "sample_live_table_691.ods"), "ods"))
})

test_that("a file with the wrong layout points to refresh = TRUE before blaming the publisher", {
  wrong <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b,c", "1,2,3"), wrong)
  err <- tryCatch(sh_lahs("council_stock", file = wrong), error = function(e) e)
  expect_s3_class(err, "socialhousingR_layout_error")
  expect_match(paste(conditionMessage(err), collapse = " "), "refresh = TRUE")
})

# Low-priority findings -----------------------------------------------------

test_that("counts are dated 1 April up to 2017-18 and 31 March from 2018-19", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  w <- suppressMessages(sh_waiting_lists(years = c(2017, 2018)))
  expect_equal(unique(w$period_end[w$year_start == 2017]), as.Date("2018-04-01"))
  expect_equal(unique(w$period_end[w$year_start == 2018]), as.Date("2019-03-31"))
})

test_that("a measure asked for twice comes back once", {
  x <- suppressMessages(sh_lahs(c("waiting_list", "waiting_list"), file = sh_example("lahs"), years = 2023))
  expect_equal(sum(names(x) == "waiting_list"), 1L)
})

test_that("years that are not one financial year are refused, and absent years are named", {
  expect_error(check_years("2015-17"), class = "socialhousingR_bad_argument")
  expect_equal(check_years(c("2015-16", "1999-00", "1999/2000", "2015")), c(2015L, 1999L))
  expect_message(suppressMessages(sh_lahs("council_stock", file = sh_example("lahs"), years = c(2023, 2090)), classes = "none"),
                 "2090-91")
  expect_error(suppressMessages(sh_lahs("council_stock", file = sh_example("lahs"), years = 2090)),
               class = "socialhousingR_no_data")
})

test_that("a calculated measure asked for before it starts says when it starts", {
  expect_message(sh_lahs("vacancy_rate_owned", file = sh_example("lahs"), years = 2005), "starts in 2011-12")
})

test_that("years and populations that cannot be read are warned about", {
  cash <- data.frame(year = c("FY15", "2016-17"), value = c(1, 2))
  expect_warning(out <- sh_deflate(cash), class = "socialhousingR_bad_year")
  expect_true(is.na(out$value_real[1]))
  d <- data.frame(la_code = "E09000012", year = 2015, value = 10)
  pop <- data.frame(la_code = "E09000012", year = 2015, population = "1,000")
  expect_warning(sh_per_person(d, pop), class = "socialhousingR_bad_population")
})

test_that("one stray cell of text does not turn a column of numbers into text", {
  x <- c(as.character(1:99), "n/a")
  p <- parse_values(x)
  expect_true(p$numeric)
  expect_equal(p$value[1:99], 1:99)
  expect_true(is.na(p$value[100]))
  expect_equal(p$flag[100], "[text]")
  expect_false(parse_values(c(rep("Yes", 50), rep("No", 50)))$numeric)
  expect_false(parse_values(c("1", "2", "Yes"))$numeric)
})

# Follow-up check of 11 December 2026 ----------------------------------------

test_that("the catalogue gives the first year each finance measure has a figure", {
  cat <- sh_extdata("measures.csv")
  cat <- cat[cat$source == "finance", ]
  h <- finance_history()
  first <- tapply(h$year_start[!is.na(h$value)], h$concept[!is.na(h$value)], min)
  both <- intersect(names(first), cat$name)
  expect_gt(length(both), 10)
  expect_equal(as.integer(cat$start_year[match(both, cat$name)]), as.integer(first[both]))
  expect_equal(as.integer(cat$start_year[cat$name == "hra_repairs"]), 2012L)
  expect_equal(as.integer(cat$start_year[cat$name == "ta_gross"]), 2008L)
})

test_that("a stray cell of text is reported in the wide layout, whatever years are asked for", {
  raw <- readLines(sh_example("lahs"))
  d <- utils::read.csv(sh_example("lahs"), colClasses = "character", check.names = FALSE)
  col <- names(d)[tolower(names(d)) == "a1a"]
  years <- d[[names(d)[tolower(names(d)) == "year"]]]
  pick <- which(grepl("^2023", years) & nzchar(d[[col]]) & !grepl("^\\[", d[[col]]))[1]
  d[[col]][pick] <- "see note"
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE, na = "")
  expect_message(x <- sh_lahs("council_stock", file = f, years = 2023), "1 cell of text")
  expect_true(is.numeric(x$council_stock))
  expect_equal(sum(is.na(x$council_stock)), 1L + sum(is.na(suppressMessages(sh_lahs("council_stock", file = sh_example("lahs"), years = 2023))$council_stock)))
  # A year without the stray cell: still numbers, and nothing to report.
  other <- suppressMessages(sh_lahs("council_stock", file = f, years = 2022))
  expect_true(is.numeric(other$council_stock))
  long <- suppressMessages(sh_lahs("council_stock", file = f, years = 2023, format = "long", drop = "none"))
  expect_equal(sum(long$flag %in% "[text]"), 1L)
  expect_equal(long$raw[long$flag %in% "[text]"], "see note")
})

test_that("the release reported on loading is not the one before the red team", {
  expect_true(utils::packageVersion("socialhousingR") >= "0.0.0.9001")
})
