# Regression tests for the practicality review of 11 December 2026.

# 1. One code for one place, whichever source it comes from ------------------

test_that("old and new codes for the same place become one on the latest boundaries", {
  got <- current_codes(c("E08000016", "E08000019", "E08000038", "E07000026", "E09000012", NA, "X1"))
  expect_equal(got, c("E08000038", "E08000039", "E08000038", "E06000063", "E09000012", NA, "X1"))
  both <- current_codes(c("E08000016", "E07000026"), c("Barnsley", "Allerdale"))
  expect_equal(both$name, c("Barnsley", "Cumberland"))
  # Only a code replaced without a change of area is matched on any boundaries.
  expect_equal(recoded(c("E08000016", "E08000019", "E07000026", "E09000012")),
               c("E08000038", "E08000039", "E07000026", "E09000012"))
})

test_that("sales on the latest boundaries use the same codes as the other sources", {
  row <- function(code, name, cur, units) data.frame(
    LA_Code = code, LA_Name = name, LAD24CD = cur, LAD24NM = name, Year = "2023-24", Provider = "LA",
    `Disposal Type` = "Sale", `Disposal Detail Tier 1` = "Right to Buy",
    `Disposal Detail Tier 2` = "Right to Buy", `Disposal Detail Tier 3` = "Right to Buy",
    Units = units, check.names = FALSE, stringsAsFactors = FALSE)
  d <- rbind(row("E08000016", "Barnsley", "E08000016", "10"),
             row("E07000026", "Allerdale", "E07000026", "3"),
             row("E07000028", "Carlisle", "E07000028", "4"),
             row("E09000012", "Hackney", "E09000012", "5"))
  f <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(d, f, row.names = FALSE)
  x <- suppressMessages(sh_sales(geography = "latest", file = f))
  expect_setequal(x$la_code, c("E08000038", "E06000063", "E09000012"))
  expect_equal(x$value[x$la_code == "E06000063"], 7)
  expect_equal(x$la_name[x$la_code == "E06000063"], "Cumberland")
  kept <- suppressMessages(sh_sales(file = f))
  expect_true("E08000016" %in% kept$la_code)
})

test_that("sh_rsh() can give the codes the other sources use", {
  expect_true("geography" %in% names(formals(sh_rsh)))
  skip_if_not_installed("readxl")
  x <- suppressMessages(sh_rsh("ha_social_stock", file = sh_example("rsh"), geography = "latest"))
  y <- suppressMessages(sh_rsh("ha_social_stock", file = sh_example("rsh")))
  expect_equal(x$la_code, current_codes(y$la_code))
  expect_error(sh_rsh("ha_social_stock", file = sh_example("rsh"), geography = 2015),
               class = "socialhousingR_bad_argument")
})

test_that("the shapes for a map carry the latest codes", {
  skip_if_not_installed("sf")
  sq <- function(x) sf::st_polygon(list(rbind(c(x, 0), c(x + 1, 0), c(x + 1, 1), c(x, 1), c(x, 0))))
  shp <- sf::st_sf(code = c("E08000016", "E09000012"), geometry = sf::st_sfc(sq(0), sq(2), crs = 4326))
  out <- map_boundaries(shp, FALSE, c("E08000038", "E09000012"))
  expect_setequal(out$la_code, c("E08000038", "E09000012"))
})

# 2. Quarterly Right to Buy on the latest boundaries --------------------------

test_that("an empty cell for an authority that did not exist yet does not blank the total", {
  row <- function(code, name, value, raw) data.frame(
    nation = "England", la_code = code, la_name = name, year = "2019-20", year_start = 2019L,
    quarter = 1L, period_start = as.Date("2019-04-01"), period_end = as.Date("2019-06-30"),
    frequency = "quarterly", status = "final", measure = "rtb_sales", code = "live_table_691",
    landlord = "local_authority", unit = "dwellings", value = value, raw = raw, flag = NA_character_,
    stringsAsFactors = FALSE)
  # Buckinghamshire began in 2020-21; its four districts ran to 2019-20.
  x <- rbind(row("E07000004", "Aylesbury Vale", 5, "5"), row("E07000005", "Chiltern", 2, "2"),
             row("E07000006", "South Bucks", 1, "1"), row("E07000007", "Wycombe", 4, "4"),
             row("E06000060", "Buckinghamshire", NA, ".."), row("E09000012", "Hackney", 9, "9"))
  out <- live_to_current(x)
  expect_equal(out$value[out$la_code == "E06000060"], 12)
  expect_equal(out$flag[out$la_code == "E06000060"], "[aggregated]")
  # A district with no figure in a year it did exist still leaves the total empty.
  x$value[x$la_code == "E07000005"] <- NA
  expect_true(is.na(live_to_current(x)$value[live_to_current(x)$la_code == "E06000060"]))
})

# 3. Supply with the zeros filled in ------------------------------------------

test_that("sh_supply(complete = TRUE) has a row for every authority and year", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  gaps <- suppressMessages(sh_supply(tenure = "social rent", by = "none", geography = "latest"))
  full <- suppressMessages(sh_supply(tenure = "social rent", by = "none", geography = "latest",
                                     complete = TRUE))
  n_la <- length(unique(gaps$la_code[!is.na(gaps$la_code)]))
  n_yr <- length(unique(gaps$year_start))
  expect_lt(nrow(gaps[!is.na(gaps$la_code), ]), n_la * n_yr)
  expect_equal(nrow(full[!is.na(full$la_code), ]), n_la * n_yr)
  expect_equal(sum(full$value), sum(gaps$value))
  expect_false(anyNA(full$value))
  expect_true(any(full$value == 0))
  expect_false(anyNA(full$la_name))
  # As published, an authority has no rows before it first appears.
  pub <- suppressMessages(sh_supply(tenure = "social rent", by = "none", complete = TRUE))
  all_rows <- suppressMessages(sh_supply(by = "none"))
  first <- tapply(all_rows$year_start, all_rows$la_code, min)
  placed <- !is.na(pub$la_code)
  expect_true(all(pub$year_start[placed] >= first[pub$la_code[placed]]))
  expect_equal(sum(pub$value), sum(gaps$value))
  by_tenure <- suppressMessages(sh_supply(years = 2023, geography = "latest", complete = TRUE))
  expect_equal(nrow(by_tenure[!is.na(by_tenure$la_code), ]),
               length(unique(by_tenure$la_code[!is.na(by_tenure$la_code)])) * length(unique(by_tenure$tenure)))
})

# 4. Excel files can be read after a plain install ----------------------------

test_that("readxl is installed with the package", {
  imports <- utils::packageDescription("socialhousingR")$Imports
  expect_match(imports, "readxl")
})

# 6. One word for the landlord, and `la` for places ---------------------------

test_that("sh_supply() says landlord, and still takes provider", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_supply(by = "landlord", years = 2023))
  expect_true("landlord" %in% names(x))
  expect_false("provider" %in% names(x))
  old <- suppressMessages(sh_supply(by = "provider", years = 2023))
  expect_equal(old$value, x$value)
  one <- suppressMessages(sh_supply(landlord = "local_authority", by = "none", years = 2023))
  same <- suppressMessages(sh_supply(provider = "local_authority", by = "none", years = 2023))
  expect_equal(one$value, same$value)
})

# 5. sh_find() puts the measure most people mean first ------------------------

test_that("a search leads with the headline measure, not a partial count", {
  built <- suppressMessages(sh_find("social rent homes built"))
  expect_equal(built$source[1], "supply")
  expect_equal(built$name[1], "social_rent_completions")
  rent <- suppressMessages(sh_find("council rent"))
  expect_equal(rent$name[1], "council_weekly_rent")
  expect_match(rent$how[1], "sh_rents", fixed = TRUE)
  expect_equal(suppressMessages(sh_find("waiting list"))$name[1], "waiting_list")
  expect_equal(suppressMessages(sh_find("council stock"))$name[1], "council_stock")
  # Counts of homes not reported to Homes England come after everything else.
  partial <- grepl("^Counts only homes not reported", built$see_also)
  expect_true(all(which(partial) > max(which(!partial))))
})

test_that("sh_compare() takes la, and still takes authorities", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs("council_stock"))
  two <- unique(x$la_name)[1:2]
  a <- suppressMessages(sh_compare(x, la = two, variable = "council_stock"))
  b <- suppressMessages(sh_compare(x, authorities = two, variable = "council_stock"))
  expect_equal(a, b)
  expect_equal(names(formals(sh_compare))[2], "la")
  expect_error(sh_compare(x, la = NA_character_, variable = "council_stock"), "`la`")
})

# 8. The help says what a join does to the source line and the notes ----------

test_that("the help for sh_notes() says a join keeps only the first table's notes", {
  rd <- testthat::test_path("..", "..", "man", "sh_notes.Rd")
  txt <- if (file.exists(rd)) {
    readLines(rd)
  } else {
    db <- tools::Rd_db("socialhousingR")
    paste(unlist(db[["sh_notes.Rd"]]), collapse = "")
  }
  expect_true(any(grepl("After a join", txt, fixed = TRUE)))
  # And it is true: the second table's notes do not survive.
  withr::local_options(socialhousingR.use_samples = TRUE)
  a <- suppressMessages(sh_lahs("council_stock", years = 2023))
  b <- suppressMessages(sh_lahs("waiting_list", years = 2023))
  both <- merge(a, b[c("la_code", "waiting_list")], by = "la_code")
  expect_false("waiting_list" %in% suppressMessages(sh_notes(a))$name)
})

# 2b. An empty cell counts as none only where LAHS records no sales ------------

test_that("an empty cell is none where LAHS records no Right to Buy sales, and NA otherwise", {
  row <- function(code, name, value) data.frame(
    nation = "England", la_code = code, la_name = name, year = "2019-20", year_start = 2019L,
    quarter = 1L, period_start = as.Date("2019-04-01"), period_end = as.Date("2019-06-30"),
    frequency = "quarterly", status = "final", measure = "rtb_sales", code = "live_table_691",
    landlord = "local_authority", unit = "dwellings", value = value,
    raw = ifelse(is.na(value), "..", as.character(value)), flag = NA_character_,
    stringsAsFactors = FALSE)
  # North Yorkshire began in 2023-24. Hambleton and Ryedale had transferred
  # their homes and the table leaves their cells empty.
  x <- rbind(row("E07000163", "Craven", 3), row("E07000164", "Hambleton", NA),
             row("E07000165", "Harrogate", 20), row("E07000166", "Richmondshire", 8),
             row("E07000167", "Ryedale", NA), row("E07000168", "Scarborough", 0),
             row("E07000169", "Selby", 16), row("E09000012", "Hackney", 9))
  published <- sum(x$value, na.rm = TRUE)

  # With nothing from LAHS, the area stays empty.
  bare <- live_to_current(x)
  expect_true(is.na(bare$value[bare$la_code == "E06000065"]))
  expect_equal(bare$flag[bare$la_code == "E06000065"], "[incomplete]")

  # LAHS records no sales for both: the area is complete, and England on
  # today's boundaries equals the published total.
  none <- data.frame(la_code = c("E07000164", "E07000167"), year_start = 2019L)
  out <- live_to_current(x, none)
  expect_equal(out$value[out$la_code == "E06000065"], 47)
  expect_equal(out$flag[out$la_code == "E06000065"], "[aggregated]")
  expect_equal(sum(out$value), published)

  # LAHS covers only one of them: the other is still not known.
  one <- live_to_current(x, none[1, ])
  expect_true(is.na(one$value[one$la_code == "E06000065"]))
  # A different year in LAHS does not count.
  other_year <- live_to_current(x, transform(none, year_start = 2018L))
  expect_true(is.na(other_year$value[other_year$la_code == "E06000065"]))

  # The council-years come from LAHS. Zero sales count. A missing sales
  # figure counts only where the council owned no homes or a handful, and
  # is marked as assumed. A missing figure with real stock does not count.
  y <- rbind(x, row("E07000166", "Richmondshire", NA))
  y$value[y$la_code == "E07000166"] <- NA
  local_mocked_bindings(sh_lahs = function(...) data.frame(
    la_code = c("E07000164", "E07000167", "E07000163", "E07000166"), year_start = 2019L,
    rtb_sales = c(0, NA, 0, NA), council_stock = c(0, 0, 3, 1500), stringsAsFactors = FALSE))
  got <- rtb_no_sales(y)
  expect_equal(got$la_code, c("E07000164", "E07000167"))
  expect_equal(got$assumed, c(FALSE, TRUE))
  local_mocked_bindings(sh_lahs = function(...) data.frame(
    la_code = c("E07000164", "E07000167"), year_start = 2019L,
    rtb_sales = c(NA, NA), council_stock = c(51, 100), stringsAsFactors = FALSE))
  few <- rtb_no_sales(x)
  expect_equal(few$la_code, "E07000164")      # 51 homes counts, 100 does not

  # An assumed zero is flagged on the area, merged or not, and never hidden.
  both <- data.frame(la_code = c("E07000164", "E07000167"), year_start = 2019L, assumed = c(FALSE, TRUE))
  a <- live_to_current(x, both)
  expect_equal(a$value[a$la_code == "E06000065"], 47)
  expect_equal(a$flag[a$la_code == "E06000065"], "[assumed zero]")
  expect_false("[assumed zero]" %in% out$flag)   # recorded zeros are not assumptions
  solo <- rbind(row("E09000012", "Hackney", NA))
  s1 <- live_to_current(solo, data.frame(la_code = "E09000012", year_start = 2019L, assumed = TRUE))
  expect_equal(s1$value, 0)
  expect_equal(s1$flag, "[assumed zero]")
  # If LAHS cannot be read, nothing is filled.
  local_mocked_bindings(sh_lahs = function(...) stop("no connection"))
  expect_message(got <- rtb_no_sales(x), "could not be read")
  expect_null(got)
})

test_that("England's quarterly Right to Buy sales are the same on today's boundaries", {
  skip_on_cran()
  dir <- sh_cache_dir()
  have <- function(id) length(list.files(dir, pattern = paste0("^", id, "\\.(ods|xlsx|csv)$"))) > 0
  skip_if(!have("live_table_691") || !have("lahs"), "Live table 691 and LAHS are not in the cache")
  withr::local_options(rlib_message_verbosity = "quiet")
  pub <- suppressWarnings(sh_live_table(691, drop = "none"))
  cur <- suppressWarnings(sh_live_table(691, drop = "none", geography = "latest"))
  by_year <- function(d) tapply(d$value, d$year_start, sum, na.rm = TRUE)
  expect_equal(by_year(cur)[["2019"]], by_year(pub)[["2019"]])
  expect_equal(by_year(cur)[["2012"]], by_year(pub)[["2012"]])
  # Every year, 2006-07 and 2007-08 included. In those two LAHS has no
  # sales figure for councils that had transferred their homes, and the
  # cells are counted as none by assumption and flagged.
  expect_equal(by_year(cur), by_year(pub))
  expect_equal(by_year(cur)[["2006"]], 17684)
  expect_equal(by_year(cur)[["2007"]], 12044)
  expect_false(any(cur$flag %in% "[incomplete]"))
  expect_true(all(cur$year_start[cur$flag %in% "[assumed zero]"] %in% 2006:2007))
  q <- suppressWarnings(sh_rtb_quarterly(geography = "latest"))
  expect_true("flag" %in% names(q))
  expect_true(all(c("Cornwall", "Wiltshire", "North Yorkshire") %in% q$la_name[q$year_start == 2006]))
})

test_that("the maintainer has a working address", {
  d <- utils::packageDescription("socialhousingR")
  # An installed package has Maintainer; a source tree has only Authors@R.
  who <- paste(c(d$Maintainer, d[["Authors@R"]]), collapse = " ")
  expect_match(who, "neftalem.emanuel@nuffield.ox.ac.uk", fixed = TRUE)
  expect_false(grepl("noreply", who))
})

test_that("finance rows carry the authority's name, never its code or a nought", {
  got <- finance_names(c("E07000223", "E07000223", "E47000007", "E47000007", "E47000007", "n/a", NA, "E99999998"),
                       c("Adur DC", "E07000223", "West Midlands PTA", "0", "West Midlands Combined Authority",
                         "A fire authority", "Somewhere", "0"))
  expect_equal(got[1:2], c("Adur", "Adur"))                                  # the lookup's name
  expect_equal(got[3:5], rep("West Midlands Combined Authority", 3))         # its latest name in the series
  expect_equal(got[6:7], c("A fire authority", "Somewhere"))                 # no code to go by
  expect_equal(got[8], "E99999998")                                          # nothing better is known
  skip_on_cran()
  dir <- sh_cache_dir()
  have <- function(id) length(list.files(dir, pattern = paste0("^", id, "\\.(ods|xlsx|csv)$"))) > 0
  skip_if(!have("revenue") || !have("capital"), "The finance files are not in the cache")
  withr::local_options(rlib_message_verbosity = "quiet")
  e <- new.env()
  suppressWarnings(sh_load("finance", envir = e))
  expect_false(any(e$finance$la_name == "0" | grepl("^E[0-9]{8}$", e$finance$la_name)))
  coded <- e$finance[grepl("^E[0-9]{8}$", e$finance$la_code), ]
  expect_false(anyDuplicated(coded[c("la_code", "year")]) > 0L)
  expect_equal(nrow(unique(coded[c("la_code", "la_name")])), length(unique(coded$la_code)))
})
