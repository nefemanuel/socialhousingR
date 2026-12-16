test_that("sh_load() lists the tables and loads nothing unless asked", {
  e <- new.env()
  l <- sh_load(envir = e)
  expect_true(all(c("lahs", "finance", "sales", "supply", "rsh", "ha_homes", "hbt",
                    "rents", "rtb", "core") %in% l$name))
  expect_length(ls(e), 0)
})

test_that("sh_load() puts the tables asked for where it is told", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  e <- new.env()
  out <- suppressMessages(sh_load(c("lahs", "sales", "supply"), envir = e))
  expect_setequal(ls(e), c("lahs", "sales", "supply"))
  expect_equal(out$rows, c(nrow(e$lahs), nrow(e$sales), nrow(e$supply)))
  expect_s3_class(e$sales, "data.frame")
  expect_equal(sum(e$sales$la_rtb_sales, na.rm = TRUE),
               { long <- suppressMessages(sh_sales("local_authority")); sum(long$value[long$disposal_scheme == "Right to Buy"], na.rm = TRUE) })
  # Years and a prefix
  suppressMessages(sh_load("sales", years = 2020, prefix = "sh_", envir = e))
  expect_true("sh_sales" %in% ls(e))
  expect_equal(unique(e$sh_sales$year_start), 2020L)
  # At the default, the tables land where the function is called from
  f <- function() { suppressMessages(sh_load("sales")); exists("sales", inherits = FALSE) }
  expect_true(f())
  expect_false(exists("sales", envir = globalenv(), inherits = FALSE))
})

test_that("sh_load() skips a table that cannot be read and loads the rest", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  local_mocked_bindings(sh_hbt = function(...) stop("no connection"))
  e <- new.env()
  expect_warning(out <- suppressMessages(sh_load(c("hbt", "sales"), envir = e)), "hbt")
  expect_equal(ls(e), "sales")
  expect_equal(out$name, "sales")
})

test_that("sh_load() refuses a name it does not know", {
  expect_error(sh_load("everything"), class = "socialhousingR_bad_argument")
  expect_error(sh_load("sales", prefix = "1 x"), class = "socialhousingR_bad_argument")
})

test_that("the loaded supply table has a column for each activity, landlord and tenure", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  e <- new.env()
  suppressMessages(sh_load("supply", envir = e))
  expect_false(any(c("tenure", "landlord", "activity", "value") %in% names(e$supply)))
  done <- grep("^completions_", names(e$supply), value = TRUE)
  expect_true(length(done) > 1L && any(grepl("^starts_", names(e$supply))))
  expect_equal(sum(e$supply[done]), sum(suppressMessages(sh_supply(by = "none"))$value))
  # one row for each council and year, with none where nothing was built
  expect_false(anyDuplicated(e$supply[c("la_code", "la_name", "year")]) > 0L)
  every <- suppressMessages(sh_supply(by = "none", complete = TRUE))
  expect_equal(nrow(e$supply), nrow(unique(every[c("la_code", "la_name", "year")])))
  expect_false(anyNA(e$supply[done]))
})

wide_checks <- function(x, info) {
  expect_false(any(c("value", "measure") %in% names(x)), info = info)
  expect_false(anyDuplicated(x[c("la_code", "la_name", "period_start")]) > 0L, info = info)
  vars <- sh_notes(x)$name
  expect_true(length(vars) >= 1L && all(vars %in% names(x)), info = info)
  expect_true(all(vapply(x[vars], is.numeric, logical(1))), info = info)
}

test_that("a table of one figure to a row becomes one of a column to a variable", {
  long <- tibble::tibble(
    nation = "England", la_code = c("E1", "E1", "E1", "E2", "E1"), la_name = c("A", "A", "A", "B", "A"),
    year = c("2020-21", "2020-21", "2021-22", "2020-21", "2020-21"),
    year_start = c(2020L, 2020L, 2021L, 2020L, 2020L),
    period_start = as.Date(c("2020-04-01", "2020-04-01", "2021-04-01", "2020-04-01", "2020-04-01")),
    kind = c("x", "y", "x", "y", "x"), value = c(1, 2, 3, NA, 10))
  w <- load_wide(long, long$kind, load_notes(long$kind, paste("About", long$kind)))
  expect_equal(nrow(w), 2L)                                     # B has no figure at all, so no row
  expect_equal(names(w)[7:8], c("x", "y"))
  a20 <- w[w$la_name == "A" & w$year_start == 2020L, ]
  expect_equal(c(a20$x, a20$y), c(11, 2))                       # the two x figures are added
  expect_true(is.na(w$y[w$la_name == "A" & w$year_start == 2021L]))   # absent stays empty
  z <- load_wide(long, long$kind, load_notes(long$kind, paste("About", long$kind)), fill = 0)
  expect_equal(z$y[z$la_name == "A" & z$year_start == 2021L], 0)
  expect_equal(sh_notes(w)$name, c("x", "y"))
})

test_that("the loaded sales and supply tables have a column to a variable", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  e <- new.env()
  suppressMessages(sh_load(c("sales", "supply"), envir = e))
  wide_checks(e$sales, "sales"); wide_checks(e$supply, "supply")
  expect_true("la_rtb_sales" %in% names(e$sales))
  long <- suppressMessages(sh_sales(type = c("sale", "demolition")))
  expect_equal(sum(e$sales[sh_notes(e$sales)$name], na.rm = TRUE), sum(long$value, na.rm = TRUE))
  expect_s3_class(suppressMessages(sh_plot(suppressMessages(sh_totals(e$sales, variable = "la_rtb_sales")))), "ggplot")
})

test_that("the loaded finance, rent and tenure tables have a column to a variable", {
  skip_on_cran()
  dir <- sh_cache_dir()
  have <- function(id) length(list.files(dir, pattern = paste0("^", id, "\\.(ods|xlsx|csv)$"))) > 0
  skip_if(!all(vapply(c("revenue", "capital", "live_table_104", "live_table_115", "live_table_702",
                        "live_table_704"), have, logical(1))), "The files are not in the cache")
  withr::local_options(rlib_message_verbosity = "quiet")
  e <- new.env()
  suppressWarnings(sh_load(c("finance", "ha_homes", "hbt", "rents"), envir = e))
  for (t in ls(e)) wide_checks(e[[t]], t)
  expect_true(all(c("ta_gross", "hra_spend") %in% names(e$finance)))
  expect_equal(utils::tail(names(e$rents), 2), c("council_rent", "ha_rent"))
  expect_true("ha_homes" %in% names(e$ha_homes))
  expect_true(all(c("owner_occupied", "local_authority") %in% names(e$hbt)))
  f <- suppressWarnings(sh_housing_finance("ta_gross", authorities = "all"))
  expect_equal(sum(e$finance$ta_gross, na.rm = TRUE), sum(f$value, na.rm = TRUE))
  # councils, the GLA and combined authorities only: no police, fire, park or waste bodies
  expect_true(all(grepl("^E(06|07|08|09|10|12|47)[0-9]{6}$", e$finance$la_code)))
  expect_false(any(grepl("Police|Fire|National Park|Waste", e$finance$la_name)))
  expect_equal(sum(e$ha_homes$ha_homes, na.rm = TRUE), sum(suppressWarnings(sh_ha_homes())$value, na.rm = TRUE))
  expect_equal(sum(e$rents$ha_rent, na.rm = TRUE), sum(suppressWarnings(sh_live_table(704))$value, na.rm = TRUE))
  p <- sh_plot(sh_totals(e$finance, variable = "ta_gross"))
  expect_equal(p$labels$y, "\u00a3 thousand")
  expect_equal(sh_plot(e$rents, variable = "ha_rent", la = "Hackney")$labels$y, "\u00a3 per week")
})

test_that("sh_totals() takes a measure, so the full LAHS table can be totalled", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  lahs <- suppressMessages(sh_lahs())
  one <- suppressMessages(sh_totals(lahs, variable = "rtb_sales"))
  same <- suppressMessages(sh_totals(suppressMessages(sh_lahs("rtb_sales"))))
  expect_equal(one$rtb_sales, same$rtb_sales)
  expect_false("council_stock" %in% names(one))
  expect_error(sh_totals(lahs, variable = "rtb_sale"), class = "socialhousingR_bad_argument")
  # A long table: rows are picked by measure
  s <- suppressMessages(sh_supply(by = "none"))
  expect_equal(suppressMessages(sh_totals(s, variable = unique(s$measure)[1]))$value,
               suppressMessages(sh_totals(s))$value)
})

test_that("sh_rtb() puts the quarters beside the annual figures, one row a council and year", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  annual <- suppressMessages(sh_lahs(c("rtb_sales", "rtb_sale_price", "rtb_discount"),
                                     years = 2019))
  q <- do.call(rbind, lapply(1:4, function(k) data.frame(
    la_code = annual$la_code, la_name = annual$la_name, year_start = 2019L, quarter = k,
    rtb_sales = k, rtb_receipts = 100 * k, stringsAsFactors = FALSE)))
  q <- q[!(q$la_code == annual$la_code[2] & q$quarter == 3), ]
  local_mocked_bindings(sh_rtb_quarterly = function(...) q)
  x <- suppressMessages(sh_rtb(years = 2019))
  expect_equal(nrow(x), nrow(annual))
  expect_false(anyDuplicated(paste(x$la_code, x$year_start)) > 0)
  expect_equal(x$rtb_sales, annual$rtb_sales)
  expect_equal(x$rtb_sales_q4, rep(4, nrow(x)))
  expect_equal(x$rtb_receipts_q2, rep(200, nrow(x)))
  expect_true(is.na(x$rtb_sales_q3[2]))
  # Quarterly on its own is the long table
  expect_equal(sh_rtb("quarterly", years = 2019), q)
  # Years outside the quarterly tables do not ask for them
  local_mocked_bindings(sh_rtb_quarterly = function(...) stop("should not be called"))
  old <- suppressMessages(sh_rtb(years = 1990))
  expect_false("rtb_sales_q1" %in% names(old))
})

test_that("sh_rtb() still gives the annual figures when the quarterly tables cannot be read", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  local_mocked_bindings(sh_rtb_quarterly = function(...) stop("no connection"))
  expect_message(x <- sh_rtb(years = 2019), "could not be read")
  expect_true("rtb_sales" %in% names(x))
  expect_false("rtb_sales_q1" %in% names(x))
  e <- new.env()
  expect_message(sh_load("rtb", years = 2019, envir = e), "annual figures only")
  expect_true(exists("rtb", envir = e))
})

test_that("a wide table still says where it came from after dplyr drops what it carries", {
  bare <- function(...) data.frame(la_code = "E1", la_name = "A", year_start = 2020L, ..., check.names = FALSE)
  expect_equal(guess_source(bare(ha_homes = 1)), "Live Table 115")
  expect_equal(guess_source(bare(council_rent = 1, ha_rent = 2)), "Live Table 702, Live Table 704")
  expect_equal(guess_source(bare(owner_occupied = 1, private_rented = 2)), "Live Table 104")
  expect_equal(guess_source(bare(completions_la_social_rent = 1)), "Affordable housing supply open data")
  expect_equal(guess_source(bare(la_rtb_sales = 1)), "Social housing sales and demolitions")
  expect_match(guess_source(bare(ta_gross = 1)), "Revenue outturn")
})

test_that("loaded tables by local authority have the region after the name", {
  withr::local_options(socialhousingR.use_samples = TRUE)
  e <- new.env()
  suppressMessages(sh_load(c("lahs", "sales", "supply"), envir = e))
  for (t in ls(e)) {
    x <- e[[t]]
    expect_equal(match("region", names(x)), match("la_name", names(x)) + 1L, info = t)
    expect_true(all(stats::na.omit(x$region) %in% sh_la_lookup()$region_name), info = t)
    expect_false(is.null(attr(x, "sh_source")), info = t)
  }
  expect_false(anyNA(e$lahs$region))
  lk <- sh_la_lookup()
  expect_equal(e$lahs$region, lk$region_name[match(e$lahs$la_code, lk$la_code)])
  # the region column does the work of sh_totals(by = "region")
  by_hand <- tapply(e$lahs$council_stock, list(e$lahs$region, e$lahs$year), sum, na.rm = TRUE)
  tot <- suppressMessages(sh_totals(e$lahs, variable = "council_stock", by = "region"))
  one <- tot[!is.na(tot$council_stock), ][1, ]
  expect_equal(unname(by_hand[one$la_name, one$year]), one$council_stock)
})

# The checks every loaded table has to pass, whatever it holds.
table_faults <- function(x) {
  out <- character()
  if (!all(c("la_code", "la_name") %in% names(x))) return(out)
  nm <- x$la_name; cd <- x$la_code
  if (any(is.na(nm) | !nzchar(trimws(nm)) | grepl("^[0-9]+$", nm) | grepl("^[EWSNK][0-9]{8}$", nm))) out <- c(out, "a name that is empty, a number or a code")
  real <- !is.na(cd) & grepl("^[EWSNK][0-9]{8}$", cd)
  pairs <- unique(x[real, c("la_code", "la_name")])
  if (anyDuplicated(pairs$la_code)) out <- c(out, "a code with two names")
  key <- do.call(paste, x[real, intersect(c("la_code", "period_start", "quarter"), names(x))])
  if (anyDuplicated(key)) out <- c(out, "two rows for one place and period")
  if ("region" %in% names(x)) {
    pr <- unique(x[real & !is.na(x$region), c("la_code", "region")])
    if (anyDuplicated(pr$la_code)) out <- c(out, "a code in two regions")
  }
  out
}

test_that("the checks on a loaded table catch a code for a name, two spellings and split rows", {
  ok <- data.frame(la_code = c("E06000023", "E06000023"), la_name = "Bristol, City of",
                   period_start = as.Date(c("2020-04-01", "2021-04-01")))
  expect_length(table_faults(ok), 0L)
  expect_match(table_faults(transform(ok, la_name = c("Bristol, City of", "0"))), "empty, a number or a code", all = FALSE)
  expect_match(table_faults(transform(ok, la_name = c("Bristol, City of", "Bristol, City Of"))), "two names", all = FALSE)
  expect_match(table_faults(transform(ok, period_start = period_start[1])), "two rows", all = FALSE)
})

test_that("a council spelled two ways comes out as one row with one name", {
  long <- tibble::tibble(
    nation = "England", la_code = "E06000058",
    la_name = c("Bournemouth, Christchurch & Poole", "Bournemouth, Christchurch and Poole"),
    year = "2020-21", year_start = 2020L, period_start = as.Date("2020-04-01"),
    kind = c("x", "y"), value = c(1, 2))
  w <- load_wide(long, long$kind, load_notes(long$kind, long$kind))
  expect_equal(nrow(w), 1L)
  expect_equal(c(w$x, w$y), c(1, 2))
  # a place with no figure at all is left out
  gone <- rbind(long, transform(long[1, ], la_code = "E06000001", la_name = "Hartlepool", value = NA_real_))
  expect_equal(nrow(load_wide(gone, gone$kind, load_notes(gone$kind, gone$kind))), 1L)
})

test_that("every loaded table passes the checks, on both sets of boundaries", {
  skip_on_cran()
  dir <- sh_cache_dir()
  have <- function(id) length(list.files(dir, pattern = paste0("^", id, "\\.(ods|xlsx|csv)$"))) > 0
  skip_if(!all(vapply(c("lahs", "revenue", "capital", "rsh", "live_table_115", "live_table_702",
                        "live_table_704"), have, logical(1))), "The files are not in the cache")
  withr::local_options(rlib_message_verbosity = "quiet")
  for (geo in c("as_published", "latest")) {
    e <- new.env()
    suppressWarnings(sh_load(c("lahs", "finance", "sales", "supply", "rtb", "rsh", "ha_homes", "rents"),
                             geography = geo, envir = e))
    for (t in ls(e)) expect_equal(table_faults(e[[t]]), character(), info = paste(t, geo))
  }
})

test_that("only bodies that spend on housing are kept in the finance table", {
  x <- data.frame(
    la_code = c("E07000223", "E07000223", "E10000002", "E10000099", "E47000001", "E47000099",
                "E23000001", "E31000001", "n/a", "E12000007"),
    value = c(0, 0, 5, 0, 12, NA, 4976, 10, 0, 3), stringsAsFactors = FALSE)
  kept <- unique(finance_spenders(x)$la_code)
  expect_setequal(kept, c("E07000223", "E10000002", "E47000001", "E12000007"))
})

test_that("loaded tables have a region on every row and no placeholder rows", {
  skip_on_cran()
  dir <- sh_cache_dir()
  have <- function(id) length(list.files(dir, pattern = paste0("^", id, "\\.(ods|xlsx|csv)$"))) > 0
  skip_if(!all(vapply(c("lahs", "revenue", "capital", "supply", "live_table_702", "live_table_704"),
                      have, logical(1))), "The files are not in the cache")
  withr::local_options(rlib_message_verbosity = "quiet")
  e <- new.env()
  sh_load(c("finance", "supply", "rents", "rtb"), envir = e)
  for (t in c("finance", "supply", "rents", "rtb")) expect_false(anyNA(e[[t]]$region), info = t)
  # A rent of nought is a blank, so the Isles of Scilly have one row a year.
  expect_false(any(e$rents$council_rent == 0 | e$rents$ha_rent == 0, na.rm = TRUE))
  scilly <- e$rents[e$rents$la_name == "Isles of Scilly", ]
  expect_false(any(duplicated(scilly$year)))
  expect_false(any(duplicated(e$rents[c("la_name", "year")])))
  # Right to Buy begins in 1980-81.
  expect_equal(min(e$rtb$year_start), 1980)
  # The miscoded North Yorkshire return sits under the county's own code.
  expect_false("E10000022" %in% e$finance$la_code)
})

test_that("the loaded core table has no empty notes column", {
  skip_on_cran()
  skip_if(!length(list.files(sh_cache_dir(), pattern = "^core_")), "The files are not in the cache")
  withr::local_options(rlib_message_verbosity = "quiet")
  e <- new.env()
  sh_load("core", envir = e)
  expect_false("notes" %in% names(e$core))
  expect_false(is.null(attr(e$core, "sh_source")))
})

test_that("the loaded finance table gives each authority's class and names county councils", {
  skip_on_cran()
  dir <- sh_cache_dir()
  have <- function(id) length(list.files(dir, pattern = paste0("^", id, "\\.(ods|xlsx|csv)$"))) > 0
  skip_if(!all(vapply(c("revenue", "capital"), have, logical(1))), "The files are not in the cache")
  withr::local_options(rlib_message_verbosity = "quiet")
  e <- new.env()
  sh_load("finance", geography = "latest", envir = e)
  x <- e$finance
  expect_equal(names(x)[match("la_name", names(x)) + 1:2], c("region", "class"))
  expect_false(anyNA(x$class))
  expect_setequal(unique(x$class[grepl("^E10", x$la_code)]), "Shire County")
  expect_true(all(grepl("County Council$", x$la_name[x$class == "Shire County"])))
  expect_equal(unique(x$la_name[x$la_code == "E06000066"]), "Somerset")
  expect_equal(unique(x$la_name[x$la_code == "E10000027"]), "Somerset County Council")
  # On latest boundaries no two bodies share a name.
  pairs <- unique(x[c("la_code", "la_name")])
  expect_false(any(duplicated(pairs$la_name)))
  expect_equal(unique(x$class[x$la_name == "Hackney"]), "London Borough")
})
