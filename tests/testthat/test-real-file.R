# Runs only when a copy of the real LAHS open data file is available:
# either in tests/testthat/fixtures/ (kept out of the built package and
# out of git) or at the path in the SOCIALHOUSING_LAHS_FILE environment
# variable. Expected values are for the file updated 25 June 2026.
real_lahs <- function() {
  env <- Sys.getenv("SOCIALHOUSING_LAHS_FILE")
  if (nzchar(env) && file.exists(env)) return(env)
  hit <- list.files(test_path("fixtures"), pattern = "^LAHS_open_data.*\\.csv$",
                    full.names = TRUE)
  if (length(hit)) hit[[1]] else NA_character_
}

test_that("the real LAHS file gives the published totals", {
  f <- real_lahs()
  skip_if(is.na(f), "Real LAHS file not available")
  x <- sh_lahs(c("a1a", "cc1a"), file = f)
  skip_if(max(x$year_start) != 2024, "Expected values are for the 2024-25 release")
  expect_equal(nrow(x), 16075)
  expect_equal(length(unique(x$la_code)), 376)
  expect_equal(sum(x$cc1a[x$year_start == 2024]), 1340527)
  expect_equal(sum(x$a1a[x$year_start == 2024]), 1573536)
})

test_that("merging boundaries preserves totals on the real file", {
  f <- real_lahs()
  skip_if(is.na(f), "Real LAHS file not available")
  withr::local_options(rlib_message_verbosity = "quiet")
  pub <- sh_lahs(section = c("a", "cc"), file = f)
  cur <- sh_lahs(section = c("a", "cc"), file = f, geography = "current")
  expect_equal(length(unique(cur$la_code[cur$year_start == max(cur$year_start)])),
               length(unique(pub$la_code[pub$year_start == max(pub$year_start)])))
  for (v in c("council_stock", "waiting_list")) {
    a <- tapply(pub[[v]], pub$year_start, sum)
    b <- tapply(cur[[v]], cur$year_start, sum)
    ok <- !is.na(a) & !is.na(b)
    expect_equal(a[ok], b[ok])
  }
})

test_that("every variable in the real file has a landlord label", {
  f <- real_lahs()
  skip_if(is.na(f), "Real LAHS file not available")
  cols <- names(utils::read.csv(f, nrows = 1, check.names = FALSE))
  vars <- socialhousingR:::lahs_layout(as.data.frame(as.list(rlang::set_names(cols))))$variables
  meta <- socialhousingR:::sh_extdata("lahs_variables.csv")
  expect_setequal(tolower(vars), tolower(meta$code))
})

# Real revenue outturn files, if present (Revenue_Outturn_time_series_data*.csv
# and Revenue_Outturn_metadata*.ods). Expected values are for version 4 of
# the data set (September 2026).
real_fixture <- function(pattern) {
  hit <- list.files(test_path("fixtures"), pattern = pattern, full.names = TRUE)
  if (length(hit)) hit[[1]] else NA_character_
}

test_that("the real revenue outturn file gives the published figures", {
  f <- real_fixture("^Revenue_Outturn_time_series_data.*\\.csv$")
  skip_if(is.na(f), "Real revenue outturn file not available")
  rep <- "RO4_hraexprepair_net_tot_cst"
  x <- sh_revenue(rep, file = f, authorities = "all")
  skip_if(max(x$year_start) != 2025, "Expected values are for the 2025-26 release")
  expect_equal(sum(x[[rep]][x$year_start == 2024], na.rm = TRUE), 2675202)
  expect_equal(x[[rep]][x$la_name == "Islington" & x$year_start == 2024], 57397)
  tot <- sh_revenue(rep, file = f, totals = TRUE, authorities = "all")
  expect_equal(tot[[rep]][tot$la_code == "E92000001" & tot$year_start == 2024], 2675202)
  withr::local_options(rlib_message_verbosity = "quiet")
  cur <- sh_revenue(rep, file = f, geography = "current")
  pub <- sh_revenue(rep, file = f)
  expect_equal(sum(cur[[rep]][cur$year_start == 2017], na.rm = TRUE),
               sum(pub[[rep]][pub$year_start == 2017], na.rm = TRUE))
})

test_that("the real revenue metadata file can be read", {
  f <- real_fixture("^Revenue_Outturn_metadata.*\\.ods$")
  skip_if(is.na(f), "Real revenue metadata file not available")
  d <- sh_dictionary("revenue", file = f)
  expect_gt(nrow(d), 2500)
  expect_equal(d$description[d$code == "RO4_hraexprepair_net_tot_cst"],
               "HRA expenditure - Repairs and maintenance")
})

test_that("the real LAHS dictionary file can be read", {
  f <- real_fixture("^LAHS_accessible_open_data.*\\.ods$")
  skip_if(is.na(f), "Real LAHS dictionary file not available")
  d <- sh_dictionary("lahs", file = f)
  expect_equal(nrow(d), 605)
  expect_equal(d$description[d$code == "cc1a"],
               "Households on housing register (or waiting list)")
  expect_false(any(d$landlord == "unclassified" & !d$code %in%
                     c("d1d", "d14a", "fb1aa", "f13ea", "f16xa", "f16xb", "f16xc")))
})

# Real capital outturn files, if present (Capital_time_series_data*.csv and
# Metadata_COR_time_series*.ods). Expected values are for the March 2026 file.
test_that("the real capital outturn file gives the published figures", {
  f <- real_fixture("^Capital_time_series_data.*\\.csv$")
  skip_if(is.na(f), "Real capital outturn file not available")
  v <- "EandR1_houshratot_exptot"
  x <- sh_capital(v, file = f, authorities = "all")
  skip_if(max(x$year_start) != 2024, "Expected values are for the 2024-25 release")
  expect_equal(sum(x[[v]][x$year_start == 2018], na.rm = TRUE), 3544026)
  expect_equal(sum(x[[v]][x$year_start == 2024], na.rm = TRUE), 6870701)
  expect_equal(x[[v]][x$la_name == "Islington" & x$year_start == 2024], 182345)
  tot <- sh_capital(v, file = f, totals = TRUE, authorities = "all")
  expect_equal(tot[[v]][tot$la_name == "England (grossed)" & tot$year_start == 2024], 6940219)
})

test_that("the real capital metadata file can be read", {
  f <- real_fixture("^Metadata_COR_time_series.*\\.ods$")
  skip_if(is.na(f), "Real capital metadata file not available")
  d <- sh_dictionary("capital", file = f)
  expect_gt(nrow(d), 2400)
  expect_equal(d$description[d$code == "EandR1_houshratot_exptot"],
               "Housing (HRA) - Total capital expenditure")
})

# Real annual RO4 workbooks, if present.
test_that("real annual RO4 workbooks are read consistently", {
  skip_if_not_installed("readxl")
  files <- list.files(test_path("fixtures"), pattern = "RO4.*\\.xlsx?$", full.names = TRUE)
  files <- files[!grepl("^sample_", basename(files))]
  skip_if(length(files) == 0, "Real RO4 workbooks not available")
  for (f in files) {
    x <- sh_ro4_annual(f)
    expect_false(anyDuplicated(x[, c("la_lgf_code", "line", "measure")]) > 0)
    housing <- x[x$la_class %in% c("SD", "UA", "MD", "L"), ]
    expect_false(anyNA(housing$la_code))
    expect_false(anyDuplicated(housing[, c("la_code", "line", "measure")]) > 0)
    pick <- function(m) x$value[x$measure == m & !grepl("^TOTAL", x$line)]
    if (all(c("empl", "run_exp", "tot_exp") %in% x$measure)) {
      expect_lt(max(abs(pick("tot_exp") - pick("empl") - pick("run_exp")), na.rm = TRUE), 1.5)
    }
  }
  y16 <- files[grepl("2016-17", files)]
  if (length(y16)) {
    x <- sh_ro4_annual(y16[1])
    rep <- x[x$line == "Repairs and maintenance", ]
    expect_equal(round(sum(rep$value, na.rm = TRUE)), 1737940)
  }
})

# Real annual COR workbooks, if present.
test_that("real annual COR workbooks are read consistently", {
  skip_if_not_installed("readxl")
  files <- list.files(test_path("fixtures"), pattern = "COR.*\\.xlsx?$", full.names = TRUE,
                      ignore.case = TRUE)
  files <- files[!grepl("^sample_", basename(files))]
  skip_if(length(files) == 0, "Real COR workbooks not available")
  for (f in files) {
    x <- sh_cor_annual(f, items = "all")
    expect_false(is.na(unique(x$year_start)))
    expect_false(anyDuplicated(x[, c("la_lgf_code", "sheet", "group", "measure", "item")]) > 0)
    housing <- x[x$la_class %in% c("SD", "UA", "MD", "L", "LB"), ]
    expect_false(anyNA(housing$la_code))
  }
  c1 <- files[grepl("COR1__2007-08", files)]
  c4 <- files[grepl("COR4__2007-08", files)]
  if (length(c1) && length(c4)) {
    a <- sh_cor_annual(c1[1]); b <- sh_cor_annual(c4[1])
    parts <- a[a$sheet == "All Data(1)" & a$group == "Total Housing", ]
    fixed <- a[a$group == "Total Housing" & a$measure == "Total payments on fixed assets", ]
    total <- a[a$group == "Total Housing" & a$measure == "Total Expenditure", ]
    cor4 <- b[b$group %in% "Housing" & grepl("^COR1/2 \\(col. 9\\)", b$measure), ]
    expect_equal(round(sum(parts$value)), round(sum(fixed$value)))       # components add up to the total
    expect_equal(round(sum(total$value)), 5007865)
    expect_equal(round(sum(cor4$value)), 5007865)                 # COR4 repeats the COR1 total
  }
})

# The joined series on real files, if the modern files and workbooks are present.
test_that("the joined finance series is continuous across old and new sources", {
  skip_if_not_installed("readxl")
  rv <- real_fixture("^Revenue_Outturn_time_series_data.*\\.csv$")
  cp <- real_fixture("^Capital_time_series_data.*\\.csv$")
  wb <- list.files(test_path("fixtures"), pattern = "\\.xlsx?$", full.names = TRUE)
  wb <- wb[!grepl("^sample_", basename(wb))]
  skip_if(is.na(rv) || is.na(cp) || length(wb) == 0, "Real files not available")
  x <- suppressMessages(sh_housing_finance("all", annual_files = wb, revenue_file = rv, capital_file = cp))
  expect_false(anyDuplicated(x[, c("la_code", "year_start", "measure")]) > 0)
  tot <- tapply(x$value, list(x$measure, x$year_start), sum)
  if (all(c("2016", "2017") %in% colnames(tot))) {
    # Housing Revenue Account repairs: last annual workbook against first multi-year figure
    expect_lt(abs(tot["hra_repairs", "2017"] / tot["hra_repairs", "2016"] - 1), 0.1)
    expect_equal(round(tot["hra_repairs", "2016"]), 1737940)
  }
  if ("2024" %in% colnames(tot) && "homelessness_gross" %in% rownames(tot)) {
    # Published gross homelessness spending for 2024-25 was 3.7 billion pounds.
    expect_equal(round(tot["homelessness_gross", "2024"] / 1e5), 37)
  }
  # No measure should jump implausibly between consecutive years.
  for (cn in rownames(tot)) {
    v <- tot[cn, ]
    v <- v[!is.na(v) & names(v) != as.character(max(x$year_start))]
    # Small net figures swing a lot, so only large measures are checked.
    if (length(v) > 1 && min(v) > 5e5) expect_lt(max(abs(diff(v)) / utils::head(v, -1)), 0.7)
  }
})

test_that("every component line in the finance rules exists in the real revenue file", {
  f <- real_fixture("^Revenue_Outturn_time_series_data.*\\.csv$")
  skip_if(is.na(f), "Real revenue outturn file not available")
  cols <- tolower(names(utils::read.csv(f, nrows = 1, check.names = FALSE)))
  comps <- socialhousingR:::sh_extdata("finance_components.csv")
  stems <- comps$pattern[comps$kind == "modern"]
  found <- lapply(c(net_cur_exp = "net_cur_exp", tot_exp = "tot_exp"), function(m) {
    tolower(paste0("RO4_housgfcfhml_", stems, "_", m)) %in% cols
  })
  # Every line is found for at least one of the two measures. The
  # publisher names hostels differently for each, so both spellings are
  # listed and each measure must find one of them.
  expect_true(all(found$net_cur_exp | found$tot_exp),
              info = paste(stems[!(found$net_cur_exp | found$tot_exp)], collapse = ", "))
  hostels <- grepl("^hst_incl_rcpt", stems)
  expect_true(any(found$net_cur_exp[hostels]))
  expect_true(any(found$tot_exp[hostels]))
  others <- !hostels
  expect_true(all(found$net_cur_exp[others]), info = paste(stems[others][!found$net_cur_exp[others]], collapse = ", "))
  expect_true(all(found$tot_exp[others]), info = paste(stems[others][!found$tot_exp[others]], collapse = ", "))
})

test_that("net temporary accommodation spending includes hostels", {
  f <- real_fixture("^Revenue_Outturn_time_series_data.*\\.csv$")
  skip_if(is.na(f), "Real revenue outturn file not available")
  net <- sh_housing_finance("ta_net", revenue_file = f, years = 2023, history = FALSE)
  parts <- sh_revenue(years = 2023, file = f, format = "long", drop = "missing")
  parts <- parts[grepl("_(ngt_prv_mng_acc|prv_acc_lsd|hst_incl_rcpt|bb_htls|la_ha_stk|any_oth_temp_acc)_net_cur_exp$", parts$code), ]
  expect_equal(length(unique(parts$code)), 6L)
  expect_equal(sum(net$value), sum(parts$value))
})

test_that("temporary accommodation lines add up to the published subtotal", {
  f <- real_fixture("^Revenue_Outturn_time_series_data.*\\.csv$")
  skip_if(is.na(f), "Real revenue outturn file not available")
  sub <- sh_revenue("ta_subtotal_gross", file = f, format = "long", drop = "missing")
  mine <- sh_housing_finance("ta_gross", revenue_file = f, years = unique(sub$year_start))
  expect_equal(sum(mine$value), sum(sub$value))
})
