fx <- function(name) test_path("fixtures", name)

test_that("plain names resolve to publisher codes and both are returned", {
  al <- socialhousingR:::sh_extdata("aliases.csv")
  expect_false(anyDuplicated(paste(al$source, al$name)) > 0)
  expect_equal(socialhousingR:::resolve_names(c("waiting_list", "a1a"), "lahs"), c("cc1a", "a1a"))
  expect_null(socialhousingR:::resolve_names(NULL, "lahs"))

  x <- sh_lahs(measures = "council_stock", file = fx("sample_lahs.csv"), format = "long", drop = "none")
  expect_equal(unique(x$measure), "council_stock")
  expect_equal(unique(x$code), "a1a")
  w <- sh_lahs(measures = "council_stock", file = fx("sample_lahs.csv"))
  expect_true("council_stock" %in% names(w))
})

test_that("revenue items can be asked for by plain name", {
  x <- sh_revenue("gf_housing_net", file = fx("sample_revenue.csv"), format = "long", drop = "none")
  expect_equal(unique(x$measure), "gf_housing_net")
  expect_equal(unique(x$code), "RO4_housgfcftot_net_cur_exp")
  expect_error(sh_revenue("no_such_thing", file = fx("sample_revenue.csv")), "no_such_thing")
})

test_that("the catalogue can be searched across sources", {
  hit <- sh_find("waiting list")
  expect_true("lahs" %in% hit$source)
  expect_false("live_table" %in% hit$source)
  expect_equal(hit$name[1], "waiting_list")
  expect_true(all(c("source", "name", "code", "label", "landlord", "how") %in% names(hit)))
  fin <- sh_find("temporary accommodation", source = "finance")
  expect_setequal(fin$name, c("ta_net", "ta_gross"))
  expect_equal(nrow(sh_find("zzzz not a thing")), 0L)
  expect_error(sh_find("rent", source = "nowhere"))
  # every plain name in the alias list appears in the catalogue
  cat <- socialhousingR:::sh_extdata("measures.csv")
  al <- socialhousingR:::sh_extdata("aliases.csv")
  expect_true(all(al$name %in% cat$name))
})

test_that("finance measures have short names and accept the old ones", {
  m <- sh_housing_finance()
  expect_true(all(c("ta_gross", "hra_repairs", "gf_housing_net", "capital_housing") %in% m$measure))
  expect_true(all(nchar(m$measure) <= 20))
  expect_false(anyDuplicated(m$measure) > 0)
  withr::local_options(rlib_message_verbosity = "quiet")
  x <- sh_housing_finance("gf_housing_net_current", history = FALSE,
                          revenue_file = fx("sample_revenue.csv"),
                          capital_file = fx("sample_capital.csv"))
  expect_equal(unique(x$measure), "gf_housing_net")
  expect_error(sh_housing_finance("nonsense", history = FALSE,
                                  revenue_file = fx("sample_revenue.csv")), "sh_housing_finance")
})

test_that("the shipped history reproduces published totals", {
  h <- socialhousingR:::finance_history()
  expect_gt(nrow(h), 50000)
  expect_false(anyNA(h$la_code))
  expect_false(anyDuplicated(h[c("la_code", "year_start", "concept")]) > 0)
  housing <- h[socialhousingR:::finance_is_housing(h$la_class), ]
  total <- function(d, m, y) sum(d$value[d$concept == m & d$year_start == y]) / 1000
  # National Audit Office (2017): 845m on temporary accommodation and
  # 1.15bn on homelessness in 2015-16; 2.77bn on housing services.
  expect_equal(total(housing, "ta_gross", 2015), 841, tolerance = 0.001)
  expect_equal(total(housing, "homelessness_gross", 2015), 1140, tolerance = 0.001)
  expect_equal(total(housing, "gf_housing_gross", 2015), 2772, tolerance = 0.001)
  # Institute for Fiscal Studies (2019) counts every council.
  expect_equal(total(h, "gf_housing_net", 2009), 2730, tolerance = 0.001)
  expect_equal(total(housing, "gf_housing_net", 2009), 2513, tolerance = 0.001)
  # capital goes back to 2000-01, revenue to 2007-08
  expect_equal(min(h$year_start[h$concept == "capital_housing"]), 2000L)
  expect_equal(min(h$year_start[h$concept == "gf_housing_net"]), 2007L)
  # temporary accommodation can never exceed homelessness, which contains it
  ta <- tapply(housing$value[housing$concept == "ta_gross"], housing$year_start[housing$concept == "ta_gross"], sum)
  hm <- tapply(housing$value[housing$concept == "homelessness_gross"], housing$year_start[housing$concept == "homelessness_gross"], sum)
  expect_true(all(ta <= hm[names(ta)]))
})

test_that("counties are added when all authorities are requested", {
  h <- socialhousingR:::finance_history()
  expect_true(any(h$la_class == "SC"))
  expect_true(all(c("SD", "UA", "MD") %in% h$la_class))
})

test_that("topic functions and per-person figures work", {
  expect_error(sh_stock(landlord = "nobody"))
  expect_error(sh_rents(landlord = "nobody"))
  spend <- data.frame(la_code = c("A", "B"), year_start = 2015L, value = c(100, 50))
  pop <- data.frame(la_code = "A", year_start = 2015L, population = 20)
  expect_warning(out <- sh_per_person(spend, pop), "No population")
  expect_equal(out$per_person, c(5, NA))
  expect_error(sh_per_person(spend, data.frame(la_code = "A")))
  expect_error(sh_per_person(spend, rbind(pop, pop)), "more than one row")
  real <- sh_deflate(spend[1, ], base_year = 2015)
  expect_equal(sh_per_person(real, pop, value = "value_real")$per_person, 5)
})

test_that("every variable has one plain name that leads back to its code", {
  al <- sh_extdata("aliases.csv")
  m <- sh_extdata("measures.csv")
  for (src in c("lahs", "revenue", "capital")) {
    a <- al[al$source == src, ]
    expect_false(anyDuplicated(tolower(a$name)) > 0, label = paste(src, "names are unique"))
    codes <- unique(m$code[m$source == src & nzchar(m$code)])
    expect_true(all(tolower(codes) %in% tolower(a$code)), label = paste(src, "codes all named"))
    expect_equal(tolower(resolve_names(plain_names(codes, src), src)), tolower(codes))
  }
  expect_true(all(grepl("^[a-z0-9_]+$", al$name)))
})

test_that("asking for everything gives plain names, and names = 'code' gives codes", {
  f <- fx("sample_lahs.csv")
  plain <- sh_lahs(file = f)
  expect_true(all(c("council_stock", "council_stock_31_march") %in% names(plain)))
  expect_false("a1a" %in% names(plain))
  code <- sh_lahs(names = "code", file = f)
  expect_true(all(c("a1a", "a2ia") %in% names(code)))
  expect_equal(unname(as.list(plain)), unname(as.list(code)), ignore_attr = TRUE)
  expect_equal(names(sh_lahs("a1a", file = f))[11], "a1a")
  expect_equal(names(sh_lahs("a1a", names = "plain", file = f))[11], "council_stock")
  expect_equal(names(sh_lahs("council_stock", names = "code", file = f))[11], "a1a")
  long <- sh_lahs(section = "a", format = "long", drop = "none", file = f)
  expect_true("council_stock" %in% long$measure)
  expect_true("a1a" %in% long$code)
  rev <- sh_revenue(file = fx("sample_revenue.csv"))
  expect_true("hra_repairs" %in% names(rev))
})

test_that("sh_notes gives the meaning of each measure with its code in brackets", {
  x <- sh_lahs(c("council_stock", "a2ia"), file = fx("sample_lahs.csv"))
  n <- sh_notes(x)
  expect_equal(n$name, c("council_stock", "a2ia"))
  expect_equal(n$code, c("a1a", "a2ia"))
  expect_match(n$note[1], "^Local authority owned dwellings.*\\(a1a\\)$")
  expect_match(n$note[2], "\\(a2ia\\)$")
  expect_equal(nrow(sh_notes(x[c("la_code", "la_name", "year_start", "council_stock")])), 1)
  fin <- sh_housing_finance("hra_repairs", revenue_file = fx("sample_revenue.csv"),
                            capital_file = fx("sample_capital.csv"))
  expect_match(sh_notes(fin)$note, "repairs")
  expect_error(sh_notes(data.frame(a = 1)), class = "socialhousingR_bad_argument")
})

test_that("tables, comparisons and plots say where they came from", {
  x <- sh_lahs(c("council_stock", "a2ia"), file = fx("sample_lahs.csv"))
  expect_s3_class(x, "sh_tbl")
  expect_equal(source_line(x), "LAHS (a1a, a2ia)")
  expect_equal(unname(pillar::tbl_sum(x)["Source"]), "LAHS (a1a, a2ia)")
  expect_true(any(grepl("Source: +LAHS \\(a1a, a2ia\\)", format(x))))
  la <- unique(x$la_name)[1:2]
  expect_message(sh_compare(x, la, "council_stock"), "Source: LAHS \\(a1a\\)")
  expect_message(sh_compare(x, la, "a1a"), "Source: LAHS \\(a1a\\)")
  lt <- sh_live_table(115, file = fx("sample_live_table_115.ods"))
  expect_equal(source_line(lt), "Live Table 115")
  skip_if_not_installed("ggplot2")
  expect_message(p <- sh_plot(x, la = la, variable = "council_stock"), "Source: LAHS \\(a1a\\)")
  expect_equal(p$labels$title, "Council stock")
  expect_equal(p$labels$y, "Homes")
  expect_match(p$labels$caption, "\\(a1a\\)")
  expect_match(p$labels$caption, "Source: MHCLG, Local Authority Housing Statistics \\(a1a\\)")
  expect_message(sh_plot(lt, la = unique(lt$la_name)[1]), "Source: Live Table 115")
  everything <- sh_lahs(file = fx("sample_lahs.csv"))
  expect_match(source_line(everything), "^LAHS \\(.* more\\)$|^LAHS \\(")
})
