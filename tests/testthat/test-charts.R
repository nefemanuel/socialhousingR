toy <- function() {
  data.frame(
    la_code = rep(c("E09000012", "E09000019", "E08000035", "E07000084"), each = 3),
    la_name = rep(c("Hackney", "Islington", "Leeds", "Basingstoke and Deane"), each = 3),
    year_start = rep(2000:2002, 4),
    measure = "rtb_sales",
    value = c(410, 520, 610, 380, 450, 500, 900, 950, 990, 60, 70, 80),
    stringsAsFactors = FALSE
  )
}

test_that("areas can be chosen by name, code or region", {
  x <- toy()
  expect_equal(unique(sh_areas(x, la = c("hackney", "E09000019"))$la_name), c("Hackney", "Islington"))
  expect_equal(unique(sh_areas(x, region = "London")$la_name), c("Hackney", "Islington"))
  expect_equal(unique(sh_areas(x, region = "south east england")$la_name), "Basingstoke and Deane")
  expect_equal(unique(sh_areas(x, region = "E12000003")$la_name), "Leeds")
  expect_equal(unique(sh_areas(x, region = "Yorkshire")$la_name), "Leeds")
  expect_equal(nrow(sh_areas(x, la = "Leeds", region = "London")), 9)
  expect_error(sh_areas(x, la = "Atlantis"), class = "socialhousingR_bad_argument")
  expect_error(sh_areas(x, region = "north"), class = "socialhousingR_bad_argument")
  expect_error(sh_areas(x, region = "Narnia"), class = "socialhousingR_bad_argument")
  expect_error(sh_areas(data.frame(a = 1), la = "Leeds"), class = "socialhousingR_bad_argument")
  expect_equal(sum(sh_areas()$kind == "region"), 9L)
})

test_that("every authority in the lookup has a region", {
  lk <- sh_la_lookup()
  expect_false(anyNA(lk$region_code))
  expect_equal(lk$region_name[lk$la_name == "Hackney"], "London")
})

test_that("sh_plot draws one line per chosen authority", {
  skip_if_not_installed("ggplot2")
  p <- sh_plot(toy(), la = c("Hackney", "Islington"), years = 2000:2001)
  expect_s3_class(p, "ggplot")
  d <- ggplot2::layer_data(p, 1)
  expect_equal(length(unique(d$group)), 2)
  expect_equal(sort(unique(d$x)), c(2000, 2001))
  expect_equal(sort(d$y), c(380, 410, 450, 520))
  # it is an ordinary ggplot: layers can be added
  expect_s3_class(p + ggplot2::labs(title = "Right to Buy"), "ggplot")
})

test_that("sh_plot adds split rows together and says so", {
  skip_if_not_installed("ggplot2")
  x <- toy()
  x$scheme <- "a"
  y <- x
  y$scheme <- "b"
  expect_message(p <- sh_plot(rbind(x, y), la = "Hackney"), "added together")
  expect_equal(ggplot2::layer_data(p, 1)$y, c(820, 1040, 1220))
})

test_that("sh_plot takes wide tables and several measures", {
  skip_if_not_installed("ggplot2")
  w <- toy()
  w$a1a <- w$value
  w$cc1a <- w$value * 2
  w$value <- NULL
  w$measure <- NULL
  expect_error(sh_plot(w, la = "Hackney"), class = "socialhousingR_bad_argument")
  p <- sh_plot(w, la = "Hackney", variable = c("a1a", "cc1a"))
  expect_equal(nrow(ggplot2::layer_data(p, 1)), 6)
  expect_error(sh_plot(w, la = "Hackney", variable = "zzz"), class = "socialhousingR_bad_argument")
  expect_error(sh_plot(toy(), la = "Hackney", years = 1950), class = "socialhousingR_no_data")
  expect_error(sh_plot(toy(), la = "Hackney", variable = "nope"), class = "socialhousingR_bad_argument")
})

squares <- function(codes) {
  polys <- lapply(seq_along(codes), function(i) {
    sf::st_polygon(list(rbind(c(i, 0), c(i + 1, 0), c(i + 1, 1), c(i, 1), c(i, 0))))
  })
  sf::st_sf(LAD24CD = codes, LAD24NM = paste("Area", seq_along(codes)),
            geometry = sf::st_sfc(polys, crs = 4326))
}

test_that("sh_map joins figures to supplied boundaries", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("sf")
  shp <- squares(c("E09000012", "E09000019", "E08000035", "E07000084", "E06000001"))
  p <- sh_map(toy(), boundaries = shp)
  expect_s3_class(p, "ggplot")
  expect_equal(p$labels$subtitle, "England, 2002-03")
  expect_equal(p$data$value[match("E09000012", p$data$la_code)], 610)
  expect_true(is.na(p$data$value[p$data$la_code == "E06000001"]))

  london <- sh_map(toy(), year = 2000, region = "London", boundaries = shp)
  expect_equal(sort(london$data$la_code), c("E09000012", "E09000019"))
  two <- sh_map(toy(), year = "2001-02", la = c("Leeds", "Hackney"), boundaries = shp)
  expect_equal(sort(two$data$value), c(520, 950))
})

test_that("sh_map reads a boundary file and explains bad boundaries", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("sf")
  shp <- squares(c("E09000012", "E09000019"))
  f <- withr::local_tempfile(fileext = ".geojson")
  sf::st_write(shp, f, quiet = TRUE)
  expect_message(p <- sh_map(toy(), boundaries = f), "not on the map")
  expect_equal(nrow(p$data), 2)
  expect_error(sh_map(toy(), boundaries = squares(c("X1", "X2"))),
               class = "socialhousingR_bad_argument")
  expect_error(sh_map(toy(), boundaries = 1), class = "socialhousingR_bad_argument")
  expect_error(sh_map(toy(), year = 2000:2001, boundaries = shp), class = "socialhousingR_bad_argument")
  two <- rbind(toy(), transform(toy(), measure = "other"))
  expect_error(sh_map(two, boundaries = shp), "one variable")
})

test_that("downloaded boundaries are tidied to the package's columns", {
  skip_if_not_installed("sf")
  out <- boundary_tidy(squares(c("E09000012", "E07000084")), "la")
  expect_equal(names(sf::st_drop_geometry(out)), c("la_code", "la_name", "region_code", "region_name"))
  expect_equal(out$region_name, c("London", "South East"))
  good <- withr::local_tempfile(fileext = ".geojson")
  sf::st_write(squares("E09000012"), good, quiet = TRUE)
  expect_true(boundary_file_ok(good))
  bad <- withr::local_tempfile(fileext = ".geojson")
  writeLines('{"error":{"code":400,"message":"Invalid URL"}}', bad)
  expect_false(boundary_file_ok(bad))
})

test_that("a boundary file in the publisher's own format is read and mapped", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("sf")
  f <- test_path("fixtures", "sample_boundaries.geojson")
  expect_true(boundary_file_ok(f))
  tidy <- boundary_tidy(sf::st_read(f, quiet = TRUE), "la")
  expect_equal(sort(tidy$la_name), c("Camden", "Hackney", "Islington"))
  expect_equal(unique(tidy$region_name), "London")
  p <- sh_map(toy(), year = 2001, la = c("Hackney", "Islington"), boundaries = f)
  expect_equal(sort(p$data$la_code), c("E09000012", "E09000019"))
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

test_that("a cached boundary file is used without downloading", {
  skip_if_not_installed("sf")
  dir <- withr::local_tempdir()
  withr::local_envvar(R_USER_CACHE_DIR = dir)
  dest <- file.path(sh_cache_dir(), "boundaries_la.geojson")
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  file.copy(test_path("fixtures", "sample_boundaries.geojson"), dest)
  b <- sh_boundaries("la")
  expect_s3_class(b, "sf")
  expect_equal(nrow(b), 3)
  expect_named(sf::st_drop_geometry(b), c("la_code", "la_name", "region_code", "region_name"))
})

test_that("labels on plots and maps can be changed with labs()", {
  skip_if_not_installed("ggplot2")
  p <- sh_plot(toy(), la = "Hackney") + ggplot2::labs(y = "Homes sold", colour = "Council")
  b <- ggplot2::ggplot_build(p)
  expect_equal(b$plot$labels$y, "Homes sold")
  expect_equal(p$scales$get_scales("y")$name, ggplot2::waiver())
  skip_if_not_installed("sf")
  m <- sh_map(toy(), boundaries = test_path("fixtures", "sample_boundaries.geojson")) +
    ggplot2::labs(fill = "Homes")
  expect_equal(m$labels$fill, "Homes")
  expect_equal(m$scales$get_scales("fill")$name, ggplot2::waiver())
})

test_that("charts carry a plain title, the place and year, a unit and a short caption", {
  skip_if_not_installed("ggplot2")
  expect_equal(chart_title("ha_social_rent_net"), "Housing association social rent, net")
  expect_equal(chart_unit("vacancy_rate", data.frame(meaning = "Vacant homes as a percentage of homes"), "value"), "%")
  expect_equal(chart_unit("ha_social_rent_net", data.frame(meaning = "average weekly net rent"), "value"), "£ per week")
  expect_equal(chart_unit("waiting_list", data.frame(meaning = "Households on housing register"), "value"), "Households")
  expect_null(chart_unit("evictions", data.frame(meaning = "Evictions carried out"), "value"))
  expect_equal(chart_labels("%")(c(1, 2.54)), c("1.0%", "2.5%"))
  expect_equal(chart_labels("£ per week")(1234), "£1,234")
  expect_equal(chart_source("LAHS (a1a)"), "Source: MHCLG, Local Authority Housing Statistics (a1a).")
  expect_equal(chart_source("Regulator of Social Housing SDR (Avg_GN_net_rent)"),
               "Source: Regulator of Social Housing, Statistical Data Return.")
  d <- data.frame(la_code = "E09000012", la_name = "Hackney")
  expect_equal(chart_where(NULL, "london", NULL, NULL, d), "London")
  expect_equal(chart_where(NULL, NULL, "kent", "west yorkshire", d), "Kent and West Yorkshire Combined Authority")
  expect_equal(chart_where(NULL, NULL, NULL, NULL, d), "England")
  m <- chart_meaning(data.frame(name = "vacancy_rate", stringsAsFactors = FALSE,
    meaning = "Vacant council homes as a percentage of council homes in the area. Calculated by socialhousingR: 100 * e1a / a1a. Both are counted on the same basis."))
  expect_equal(m, "Vacant council homes as a percentage of council homes in the area. Calculated: 100 * e1a / a1a.")
})

test_that("money in thousands of pounds says so on the axis", {
  expect_equal(chart_unit("ta_gross", data.frame(meaning = "Temporary accommodation: total (gross) expenditure."), "value"),
               "£ thousand")
  expect_equal(chart_unit("rtb_discount", data.frame(meaning = "Right to Buy dwellings discount (GBP 000's)"), "value"),
               "£ thousand")
  expect_equal(chart_labels("£ thousand")(2650923), "2,650,923")
  # Pounds are still pounds
  expect_equal(chart_unit("some_price", data.frame(meaning = "Average sale price"), "value"), "£")
})

test_that("a map of change puts the middle colour at zero", {
  three <- c("#2166AC", "#F7F7F7", "#B2182B")
  expect_equal(map_midpoint(c(-50, 10, 150), three), c(0, 0.25, 1))
  expect_null(map_midpoint(c(5, 10, 150), three))       # all rises: spread evenly
  expect_null(map_midpoint(c(-50, 10, 150), c("navy", "gold")))
  expect_null(map_midpoint(c(NA_real_, NA_real_), three))
})

test_that("a chart still names its source after dplyr has dropped it", {
  skip_if_not_installed("dplyr")
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs("council_stock"))
  bare <- as.data.frame(x)
  attr(bare, "sh_source") <- NULL
  attr(bare, "sh_notes") <- NULL
  expect_equal(source_line(bare), "LAHS")
  # Live tables are told by their code, sales and supply by their columns
  live <- data.frame(la_code = "E09000012", code = "live_table_115", measure = "housing_association_stock",
                     value = 1, stringsAsFactors = FALSE)
  expect_equal(source_line(live), "Live Table 115")
  expect_match(chart_source(source_line(live)), "Source: MHCLG, Live Table 115.", fixed = TRUE)
  s <- as.data.frame(suppressMessages(sh_sales())); attr(s, "sh_source") <- NULL
  expect_match(source_line(s), "sales and demolitions")
  # A table of the user's own has no source to give
  expect_null(source_line(data.frame(a = 1)))
  # A grouped change, as in the README, keeps a source
  if (requireNamespace("dplyr", quietly = TRUE)) {
    g <- dplyr::ungroup(dplyr::mutate(dplyr::group_by(x, la_code), change = council_stock - council_stock[1]))
    expect_equal(source_line(g), "LAHS")
  }
})

test_that("a table joined from two files names both", {
  x <- data.frame(a = 1)
  attr(x, "sh_source") <- list(list(source = "Live Table 702"), list(source = "Live Table 704"))
  expect_equal(source_line(x), "Live Table 702, Live Table 704")
})

test_that("a chart in real terms says which year's prices", {
  skip_if_not_installed("ggplot2")
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs("rtb_discount", years = 2015:2022))
  x <- suppressMessages(sh_deflate(sh_totals(x), value = "rtb_discount"))
  long <- data.frame(la_code = x$la_code, la_name = x$la_name, year = x$year, year_start = x$year_start,
                     measure = "rtb_discount", value = x$rtb_discount, value_real = x$value_real,
                     price_year = x$price_year, stringsAsFactors = FALSE)
  p <- suppressMessages(sh_plot(long, value = "value_real"))
  expect_match(p$labels$title, "real terms, 2025-26 prices", fixed = TRUE)
  long$price_year <- NULL
  expect_match(suppressMessages(sh_plot(long, value = "value_real"))$labels$title, "(real terms)", fixed = TRUE)
})

test_that("charts cite their source unless told not to", {
  skip_if_not_installed("ggplot2")
  withr::local_options(socialhousingR.use_samples = TRUE)
  x <- suppressMessages(sh_lahs("council_stock"))
  two <- unique(x$la_name)[1:2]
  on <- suppressMessages(sh_plot(x, la = two))
  expect_match(on$labels$caption, "Source: MHCLG", fixed = TRUE)
  off <- suppressMessages(sh_plot(x, la = two, cite = FALSE))
  expect_null(off$labels$caption)
  # the user's own caption then stands alone
  own <- off + ggplot2::labs(caption = "My caption")
  expect_equal(own$labels$caption, "My caption")
  expect_error(sh_plot(x, la = two, cite = "no"), class = "socialhousingR_bad_argument")
  expect_true(isTRUE(formals(sh_plot)$cite) && isTRUE(formals(sh_map)$cite))
})

test_that("maps cite their source unless told not to", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("sf")
  shp <- squares(c("E09000012", "E09000019", "E08000035", "E07000084", "E06000001"))
  on <- suppressMessages(sh_map(toy(), boundaries = shp))
  expect_true(nzchar(on$labels$caption))
  off <- suppressMessages(sh_map(toy(), boundaries = shp, cite = FALSE))
  expect_null(off$labels$caption)
})

test_that("a table of many columns asks which one to plot, in plain words", {
  skip_if_not_installed("ggplot2")
  withr::local_options(socialhousingR.use_samples = TRUE)
  e <- new.env()
  suppressMessages(sh_load("lahs", envir = e))
  err <- tryCatch(sh_plot(e$lahs, region = "London", la = -c("Hackney", "Islington")), error = function(e) e)
  expect_s3_class(err, "socialhousingR_bad_argument")
  msg <- paste(cli::ansi_strip(conditionMessage(err)), collapse = " ")
  expect_match(msg, "Say which column to plot with .variable")
  expect_match(msg, "columns of figures")
  expect_no_match(msg, "wide table|a1a")
  expect_s3_class(suppressMessages(sh_plot(e$lahs, variable = "council_stock", region = "London",
                                           la = -c("Hackney", "Islington"))), "ggplot")
})

test_that("variable names the column, and the earlier name measure still works", {
  skip_if_not_installed("ggplot2")
  withr::local_options(socialhousingR.use_samples = TRUE)
  e <- new.env()
  suppressMessages(sh_load("lahs", envir = e))
  for (f in list(sh_plot, sh_map, sh_totals, sh_compare)) {
    expect_true(all(c("variable", "measure") %in% names(formals(f))))
  }
  new <- suppressMessages(sh_totals(e$lahs, variable = "council_stock"))
  old <- suppressMessages(sh_totals(e$lahs, measure = "council_stock"))
  expect_equal(new, old)
  p1 <- suppressMessages(sh_plot(e$lahs, variable = "council_stock", la = "Hackney"))
  p2 <- suppressMessages(sh_plot(e$lahs, measure = "council_stock", la = "Hackney"))
  expect_equal(p1$data, p2$data)
  expect_equal(use_variable("a", NULL), "a")
  expect_equal(suppressMessages(use_variable(NULL, "b")), "b")
  expect_equal(suppressMessages(use_variable("a", "b")), "a")
  rlang::reset_message_verbosity("socialhousingR_measure_variable")
  expect_message(use_variable(NULL, "b"), "is now .variable")
})

test_that("a period is added up or averaged for each place", {
  x <- toy()
  tot <- summarise_period(x, "total")
  expect_equal(tot$value[match(c("Hackney", "Leeds"), tot$la_name)], c(410 + 520 + 610, 900 + 950 + 990))
  avg <- summarise_period(x, "average")
  expect_equal(avg$value[match("Islington", avg$la_name)], mean(c(380, 450, 500)))
  expect_equal(nrow(tot), 4L)
  # a place missing a year has no total, but an average of the years it has
  gap <- x[!(x$la_name == "Leeds" & x$year_start == 2001), ]
  expect_true(is.na(summarise_period(gap, "total")$value[summarise_period(gap, "total")$la_name == "Leeds"]))
  expect_equal(summarise_period(gap, "average")$value[summarise_period(gap, "average")$la_name == "Leeds"], mean(c(900, 990)))
  # other words for the same thing
  expect_equal(check_summarise("cumulative"), "total")
  expect_equal(check_summarise("sum"), "total")
  expect_equal(check_summarise("mean"), "average")
  expect_null(check_summarise(NULL))
  expect_error(check_summarise("median"), class = "socialhousingR_bad_argument")
  # councils that merged are added together on the new code before the period is summed
  old <- data.frame(la_code = c("E07000026", "E07000028", "E06000063"), la_name = c("Allerdale", "Carlisle", "Cumberland"),
                    year_start = c(2022L, 2022L, 2023L), measure = "rtb_sales", value = c(10, 20, 40))
  m <- summarise_period(old, "total")
  expect_equal(m$value[m$la_code == "E06000063"], 70)
})

test_that("sh_map() and sh_plot() draw a total or an average over several years", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("sf")
  shp <- squares(c("E09000012", "E09000019", "E08000035", "E07000084"))
  p <- suppressMessages(sh_map(toy(), years = 2000:2002, summarise = "total", boundaries = shp))
  expect_equal(p$data$value[match("E09000012", p$data$la_code)], 1540)
  expect_match(p$labels$subtitle, "total 2000-01 to 2002-03")
  expect_match(p$labels$caption, "^Total of the 3 years 2000-01 to 2002-03\\.")
  a <- suppressMessages(sh_map(toy(), years = 2000:2001, summarise = "average", boundaries = shp))
  expect_equal(a$data$value[match("E08000035", a$data$la_code)], 925)
  expect_match(a$labels$subtitle, "average 2000-01 to 2001-02")
  expect_match(a$labels$caption, "^Yearly average over the 2 years 2000-01 to 2001-02\\.")
  # several years with no word on what to do with them
  err <- tryCatch(sh_map(toy(), years = 2000:2002, boundaries = shp), error = function(e) e)
  expect_s3_class(err, "socialhousingR_bad_argument")
  expect_match(paste(cli::ansi_strip(conditionMessage(err)), collapse = " "), "summarise")
  # one year the old way still works, by either name
  expect_equal(suppressMessages(sh_map(toy(), years = 2001, boundaries = shp))$data$value,
               suppressMessages(sh_map(toy(), year = 2001, boundaries = shp))$data$value)
  # a rent can be averaged over years but not added up
  rent <- transform(toy(), measure = "ha_rent")
  attr(rent, "sh_notes") <- data.frame(name = "ha_rent", code = NA, meaning = "Average weekly rent, in pounds per week.")
  expect_false(period_addable("\u00a3 per week")); expect_false(period_addable("%")); expect_true(period_addable("Homes")); expect_true(period_addable(NULL))
  expect_error(suppressMessages(sh_map(rent, years = 2000:2002, summarise = "total", boundaries = shp)), "cannot be added")
  expect_s3_class(suppressMessages(sh_map(rent, years = 2000:2002, summarise = "average", boundaries = shp)), "ggplot")
  b <- suppressMessages(sh_plot(toy(), years = 2000:2002, summarise = "total"))
  expect_s3_class(b, "ggplot")
  expect_equal(nrow(b$data), 4L)
  expect_equal(b$data$value[b$data$la_name == "Hackney"], 1540)
  expect_true(any(vapply(b$layers, function(l) inherits(l$geom, "GeomCol") || inherits(l$geom, "GeomBar"), logical(1))))
  expect_match(b$labels$subtitle, "total 2000-01 to 2002-03")
  expect_match(b$labels$caption, "^Total of the 3 years")
  expect_no_match(suppressMessages(sh_map(toy(), year = 2001, boundaries = shp))$labels$caption, "Total|average")
})

test_that("one place with several variables in one unit is one chart, a line for each", {
  skip_if_not_installed("ggplot2")
  x <- data.frame(la_code = "E92000001", la_name = "England", year_start = rep(2000:2004, 2),
                  measure = rep(c("council_stock", "ha_homes"), each = 5), value = c(50, 48, 47, 45, 44, 20, 22, 23, 25, 27))
  attr(x, "sh_notes") <- data.frame(name = c("council_stock", "ha_homes"), code = NA,
                                    meaning = c("Council homes.", "Housing association homes."))
  p <- suppressMessages(sh_plot(x))
  expect_null(p$facet$params$facets)
  expect_setequal(unique(p$data$series), c("Council stock", "Housing association homes"))
  expect_equal(p$labels$y, "Homes")
  # two places still get a panel for each variable
  two <- rbind(x, transform(x, la_code = "E09000012", la_name = "Hackney"))
  attr(two, "sh_notes") <- attr(x, "sh_notes")
  expect_false(is.null(suppressMessages(sh_plot(two))$facet$params$facets))
})

test_that("smooth draws a curve through every figure and leaves the points off", {
  skip_if_not_installed("ggplot2")
  p <- suppressMessages(sh_plot(toy(), la = "Hackney"))
  s <- suppressMessages(sh_plot(toy(), la = "Hackney", smooth = TRUE))
  geoms <- function(q) vapply(q$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomPoint" %in% geoms(p)); expect_false("GeomPoint" %in% geoms(s))
  x <- transform(toy()[1:3, ], series = la_name, x = year_start)
  x <- rbind(x, transform(x, year_start = year_start + 3L, x = x + 3L, value = c(100, 700, 650)))
  cv <- smooth_series(x)
  expect_gt(nrow(cv), nrow(x))
  at <- function(v) cv$value[which.min(abs(cv$x - v))]
  expect_equal(vapply(x$x, at, numeric(1)), x$value, tolerance = 0.03)   # through every figure
  expect_true(min(cv$value) >= min(x$value) - 1e-8 && max(cv$value) <= max(x$value) + 1e-8)   # no overshoot
  expect_error(sh_plot(toy(), smooth = "yes"), class = "socialhousingR_bad_argument")
})

test_that("the loaded tenure table has one row a year", {
  skip_on_cran()
  dir <- sh_cache_dir()
  skip_if(!length(list.files(dir, pattern = "^live_table_104\\.(ods|xlsx)$")), "Live table 104 is not in the cache")
  withr::local_options(rlib_message_verbosity = "quiet")
  e <- new.env()
  suppressWarnings(sh_load("hbt", envir = e))
  expect_false(anyDuplicated(e$hbt$year) > 0L)
  expect_equal(e$hbt$local_authority[e$hbt$year == "1980-81"], 5118000)   # the April 1981 census figure
  p <- sh_plot(e$hbt, variable = c("owner_occupied", "local_authority"), years = 1969:2024)
  expect_null(p$facet$params$facets)
  expect_equal(p$labels$y, "Homes")
})

test_that("a chart or map that leaves places out names them in its caption", {
  skip_if_not_installed("ggplot2")
  expect_equal(left_caption(c("Hackney", "Islington")), "Leaving out Hackney and Islington.")
  expect_equal(left_caption("Leeds"), "Leaving out Leeds.")
  expect_null(left_caption(character()))
  expect_match(gsub("\n", " ", left_caption(LETTERS[1:12])), "Leaving out A, B, C, D, E, F and 6 more\\.")
  p <- suppressMessages(sh_plot(toy(), region = "London", la = -"Hackney"))
  expect_match(p$labels$caption, "Leaving out Hackney\\.")
  expect_no_match(paste(p$labels$title, p$labels$subtitle), "leaving out|Leaving out")
  expect_equal(unique(p$data$la_name), "Islington")
  skip_if_not_installed("sf")
  shp <- squares(c("E09000012", "E09000019", "E08000035", "E07000084"))
  m <- suppressMessages(sh_map(toy(), year = 2001, la = -c("Leeds", "Hackney"), boundaries = shp))
  expect_match(m$labels$caption, "Leaving out Hackney and Leeds\\.")
  b <- suppressMessages(sh_plot(toy(), la = -"Leeds", years = 2000:2002, summarise = "total"))
  expect_match(b$labels$caption, "Leaving out Leeds\\.")
  expect_no_match(paste(suppressMessages(sh_plot(toy(), region = "London"))$labels$caption, ""), "Leaving out")
})

test_that("summarise = \"change\" gives the change from the first year to the last", {
  x <- toy()
  ch <- summarise_period(x, "change")
  expect_equal(ch$value[match(c("Hackney", "Leeds"), ch$la_name)], 100 * c(610 / 410 - 1, 990 / 900 - 1))
  # the years in between do not matter, and a place without the first or last year has no change
  expect_equal(summarise_period(x[x$year_start != 2001, ], "change")$value, ch$value)
  gap <- x[!(x$la_name == "Leeds" & x$year_start == 2002), ]
  g <- summarise_period(gap, "change")
  expect_true(is.na(g$value[g$la_name == "Leeds"]))
  expect_equal(attr(g, "partial"), 1L)
  # a figure that is itself a percentage changes in percentage points
  pts <- summarise_period(x, "change", additive = FALSE, points = TRUE)
  expect_equal(pts$value[pts$la_name == "Hackney"], 610 - 410)
  expect_true(change_points("%")); expect_false(change_points("Homes")); expect_false(change_points(NULL))
  expect_equal(check_summarise("change"), "change")
  expect_equal(period_caption("change", c(2009L, 2024L), 16L), "Percentage change between 2009-10 and 2024-25.")
  expect_equal(period_caption("change", c(2009L, 2024L), 16L, TRUE), "Change in percentage points between 2009-10 and 2024-25.")
  # merged councils are added together in each year before the change is worked out
  old <- data.frame(la_code = c("E07000026", "E07000028", "E06000063"), la_name = c("Allerdale", "Carlisle", "Cumberland"),
                    year_start = c(2022L, 2022L, 2023L), measure = "stock", value = c(10, 30, 50))
  m <- summarise_period(old, "change")
  expect_equal(m$value[m$la_code == "E06000063"], 25)
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("sf")
  shp <- squares(c("E09000012", "E09000019", "E08000035", "E07000084"))
  p <- suppressMessages(sh_map(x, years = 2000:2002, summarise = "change", boundaries = shp))
  expect_equal(p$data$value[match("E09000012", p$data$la_code)], 100 * (610 / 410 - 1))
  expect_equal(p$labels$fill, "% change")
  expect_match(p$labels$subtitle, "change 2000-01 to 2002-03")
  expect_match(p$labels$caption, "^Percentage change between 2000-01 and 2002-03\\.")
  # the first and last year alone give the same map
  expect_equal(suppressMessages(sh_map(x, years = c(2000, 2002), summarise = "change", boundaries = shp))$data$value, p$data$value)
  b <- suppressMessages(sh_plot(x, years = 2000:2002, summarise = "change"))
  expect_equal(b$labels$x, "% change")
  expect_equal(b$data$value[b$data$la_name == "Leeds"], 10)
  # a rent can change, though it cannot be added
  rent <- transform(x, measure = "ha_rent")
  attr(rent, "sh_notes") <- data.frame(name = "ha_rent", code = NA, meaning = "Average weekly rent, in pounds per week.")
  expect_s3_class(suppressMessages(sh_map(rent, years = 2000:2002, summarise = "change", boundaries = shp)), "ggplot")
})

wide_toy <- function() {
  data.frame(
    la_code = c("E09000012", "E09000019", "E08000035", "E07000084", "E08000016"),
    la_name = c("Hackney", "Islington", "Leeds", "Basingstoke and Deane", "Barnsley"),
    year_start = 2024L,
    vacancy_rate = c(2, 3, 1.5, 100, 4),
    council_stock = c(20000, 25000, 50000, 1, 18000),
    stringsAsFactors = FALSE
  )
}

test_that("sh_map draws a hexagon for each local authority", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("sf")
  hx <- hex_layout()
  expect_equal(nrow(hx), 296L)
  expect_false(anyDuplicated(hx$la_code) > 0L)
  expect_false(anyNA(hx$la_name))
  # every hexagon is the same size, and no two sit in the same place
  area <- as.numeric(sf::st_area(hx))
  expect_lt(diff(range(area)) / mean(area), 1e-6)
  expect_equal(nrow(unique(sh_extdata("hex_la.csv")[c("x", "y")])), 296L)
  # the layout has the councils of the boundaries, on the same codes
  expect_setequal(hx$la_code, unique(sh_la_lookup()$current_code[sh_la_lookup()$last_year == max(sh_la_lookup()$last_year)]))

  p <- suppressMessages(sh_map(wide_toy(), variable = "vacancy_rate", shape = "hex"))
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 296L)
  # Barnsley is found on its new code though the table has the old one
  expect_equal(p$data$value[p$data$la_name == "Barnsley"], 4)
  expect_match(p$labels$caption, "One hexagon for each local authority", fixed = TRUE)
  expect_no_match(p$labels$caption, "Boundaries: Office", fixed = TRUE)
  london <- suppressMessages(sh_map(wide_toy(), variable = "vacancy_rate", shape = "hex", region = "London"))
  expect_equal(nrow(london$data), 33L)
  expect_error(sh_map(wide_toy(), variable = "vacancy_rate", shape = "hex",
                      boundaries = test_path("fixtures", "sample_boundaries.geojson")),
               class = "socialhousingR_bad_argument")
  expect_error(sh_map(wide_toy(), variable = "vacancy_rate", shape = "round"))
})

test_that("min_base greys the places whose figure rests on very little", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("sf")
  p <- suppressMessages(sh_map(wide_toy(), variable = "vacancy_rate", shape = "hex",
                               min_base = c(council_stock = 1000)))
  v <- stats::setNames(p$data$value, p$data$la_name)
  expect_true(is.na(v[["Basingstoke and Deane"]]))
  expect_equal(v[["Hackney"]], 2)
  expect_match(p$labels$caption, "Grey: council stock under 1,000 (1 place).", fixed = TRUE)
  # without it the rate of 100 per cent on one home is drawn
  q <- suppressMessages(sh_map(wide_toy(), variable = "vacancy_rate", shape = "hex"))
  expect_equal(q$data$value[q$data$la_name == "Basingstoke and Deane"], 100)
  expect_error(sh_map(wide_toy(), variable = "vacancy_rate", shape = "hex", min_base = 1000),
               class = "socialhousingR_bad_argument")
  expect_error(sh_map(wide_toy(), variable = "vacancy_rate", shape = "hex", min_base = c(homes = 1000)),
               class = "socialhousingR_bad_argument")
  expect_error(suppressMessages(sh_map(wide_toy(), variable = "vacancy_rate", shape = "hex",
                                       min_base = c(council_stock = 1e6))),
               class = "socialhousingR_no_data")
})

test_that("sh_plot(rank = TRUE) puts one year in order", {
  skip_if_not_installed("ggplot2")
  p <- suppressMessages(sh_plot(wide_toy(), variable = "vacancy_rate", rank = TRUE))
  expect_s3_class(p, "ggplot")
  d <- ggplot2::layer_data(p, 1)
  expect_equal(d$x, sort(wide_toy()$vacancy_rate))
  expect_equal(levels(p$data$la_name)[5], "Basingstoke and Deane")
  q <- suppressMessages(sh_plot(wide_toy(), variable = "vacancy_rate", rank = TRUE,
                                min_base = c(council_stock = 1000)))
  expect_equal(nrow(q$data), 4L)
  expect_match(q$labels$caption, "Left out: council stock under 1,000 (1 place).", fixed = TRUE)
  # many places: a dot each, in order, with the three highest named
  many <- data.frame(la_code = sprintf("X%03d", 1:40), la_name = sprintf("Place %02d", 1:40),
                     year_start = 2024L, measure = "rtb_sales", value = c(40:1), stringsAsFactors = FALSE)
  m <- suppressMessages(sh_plot(many, rank = TRUE))
  expect_equal(ggplot2::layer_data(m, 1)$y, 1:40)
  expect_equal(ggplot2::layer_data(m, 2)$label, c("Place 03", "Place 02", "Place 01"))
  # the latest year is taken when several are in the table
  expect_message(r <- sh_plot(toy(), rank = TRUE), "2002-03")
  expect_equal(sort(ggplot2::layer_data(r, 1)$x), c(80, 500, 610, 990))
  expect_error(sh_plot(toy(), rank = TRUE, summarise = "total"), class = "socialhousingR_bad_argument")
  expect_error(sh_plot(toy(), min_base = c(council_stock = 10)), class = "socialhousingR_bad_argument")
  expect_error(sh_plot(toy(), rank = NA), class = "socialhousingR_bad_argument")
})
