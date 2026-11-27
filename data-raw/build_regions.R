# Add each authority's region to inst/extdata/la_lookup.csv, taken from
# the LAHS open data. Run from the package root with the real LAHS CSV in
# tests/testthat/fixtures/.
f <- list.files("tests/testthat/fixtures", pattern = "^LAHS_.*\\.csv$", full.names = TRUE)[1]
x <- utils::read.csv(f, colClasses = "character", check.names = FALSE)
r <- unique(x[c("LAD24CD", "region_code", "region_name")])
stopifnot(!anyDuplicated(r$LAD24CD))
lk <- utils::read.csv("inst/extdata/la_lookup.csv", colClasses = "character")
lk$region_code <- r$region_code[match(lk$current_code, r$LAD24CD)]
lk$region_name <- r$region_name[match(lk$current_code, r$LAD24CD)]
stopifnot(!anyNA(lk$region_code))
utils::write.csv(lk, "inst/extdata/la_lookup.csv", row.names = FALSE)
