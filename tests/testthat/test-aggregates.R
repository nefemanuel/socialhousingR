agg_file <- function() {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(c(
    "local_authority,local_authority_code,LAD24NM,LAD24CD,Year,status,a1a,a2ia,e2dc,e2db,e2dd,e2de,e1a",
    "Hackney,E09000012,Hackney,E09000012,2021-22,Submitted,\"21,000\",\"20,000\",400,150,[z],[z],420",
    "Hackney,E09000012,Hackney,E09000012,2022-23,Submitted,\"20,900\",\"20,000\",500,[z],120,80,418",
    "Islington,E09000019,Islington,E09000019,2021-22,Submitted,\"25,000\",0,300,[x],[z],[z],250",
    "Islington,E09000019,Islington,E09000019,2022-23,Submitted,\"25,000\",\"24,000\",240,[z],60,[x],[x]"
  ), path)
  path
}

test_that("an aggregate follows the return across a change in the question", {
  out <- suppressMessages(sh_lahs("vacant_unavailable_all", file = agg_file()))
  hackney <- out[out$la_name == "Hackney", ]
  expect_equal(hackney$vacant_unavailable_all[hackney$year_start == 2021], 150)
  expect_equal(hackney$vacant_unavailable_all[hackney$year_start == 2022], 200)
})

test_that("a missing part gives a missing result, never a partial sum", {
  out <- suppressMessages(sh_lahs("vacant_unavailable_all", file = agg_file()))
  expect_true(all(is.na(out$vacant_unavailable_all[out$la_name == "Islington"])))
})

test_that("rates are worked out and are missing when divided by zero", {
  out <- suppressMessages(sh_lahs(c("vacancy_rate", "vacancy_rate_owned"), file = agg_file()))
  # In-area basis: e1a / a1a, available in every year.
  expect_equal(out$vacancy_rate[out$la_name == "Hackney"], c(2, 2))
  expect_equal(out$vacancy_rate[out$la_name == "Islington"], c(1, NA))
  # Owned basis: e2dc / a2ia.
  expect_equal(out$vacancy_rate_owned[out$la_name == "Hackney"], c(2, 2.5))
  expect_true(is.na(out$vacancy_rate_owned[out$la_name == "Islington" & out$year_start == 2021]))
  expect_equal(out$vacancy_rate_owned[out$la_name == "Islington" & out$year_start == 2022], 1)
})

test_that("the long-run vacancy rate starts with the return, not in 2011", {
  agg <- sh_aggregates("vacancy")
  expect_equal(agg$start_year[agg$name == "vacancy_rate"], 1979L)
  expect_equal(agg$start_year[agg$name == "vacant_over_6mo_rate"], 1989L)
  expect_match(agg$calculation[agg$name == "vacant_over_6mo_rate"], "1989-90 to 2010-11: 100 * e2cc / a1a", fixed = TRUE)
})

test_that("aggregates sit next to published measures in the order asked", {
  out <- suppressMessages(sh_lahs(c("council_stock", "vacancy_rate", "e2dc"), file = agg_file()))
  expect_equal(names(out)[11:13], c("council_stock", "vacancy_rate", "e2dc"))
  expect_equal(out$council_stock[1], 21000)
})

test_that("the notes say how each aggregate was made", {
  out <- suppressMessages(sh_lahs(c("council_stock", "vacant_unavailable_all"), file = agg_file()))
  notes <- sh_notes(out)
  expect_match(notes$note[notes$name == "vacant_unavailable_all"], "Calculated by socialhousingR")
  expect_match(notes$note[notes$name == "vacant_unavailable_all"], "e2dd + e2de", fixed = TRUE)
  expect_match(notes$note[notes$name == "council_stock"], "(a1a)", fixed = TRUE)
  expect_match(source_line(out), "LAHS (a1a; calculated from e2db, e2dd, e2de)", fixed = TRUE)
})

test_that("the long layout marks calculated rows", {
  out <- suppressMessages(sh_lahs(c("vacancy_rate", "council_stock"), file = agg_file(), format = "long"))
  calc <- out[out$measure == "vacancy_rate", ]
  expect_true(all(calc$flag == "[calculated]"))
  expect_equal(nrow(calc), 4)
  expect_equal(sum(out$measure == "council_stock"), 4)
})

test_that("aggregates are told to the user and can be found", {
  rlang::reset_message_verbosity("socialhousingR_aggregates")
  expect_message(sh_lahs("vacancy_rate", file = agg_file()), "calculated by this package")
  expect_true("vacancy_rate" %in% sh_find("vacant percentage")$name)
  expect_true("vacancy_rate" %in% sh_aggregates("vacant")$name)
  expect_error(sh_aggregates(1), class = "socialhousingR_bad_argument")
})

test_that("every aggregate has a method, valid years and a name of its own", {
  spec <- aggregate_spec()
  al <- sh_extdata("aliases.csv")
  expect_false(any(spec$name %in% al$name))
  expect_true(all(nzchar(spec$method) & nzchar(spec$label)))
  expect_true(all(nchar(spec$name) <= 40))
  expect_true(all(is.na(spec$to_year) | spec$to_year >= spec$from_year))
  cat <- sh_extdata("measures.csv")
  known <- tolower(cat$code[cat$source == "lahs"])
  expect_true(all(aggregate_codes(spec$formula) %in% known))
  expect_equal(nrow(sh_aggregates()), length(unique(spec$name)))
})
