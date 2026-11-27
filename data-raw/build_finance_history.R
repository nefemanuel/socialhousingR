# Builds inst/extdata/finance_history.csv.gz: the housing finance measures
# for the years before the multi-year data sets begin, read once from the
# annual RO4, RS, RSX and COR workbooks so that users do not need them.
#
# Run from the package folder after data-raw/download_workbooks.R and
# data-raw/download_history.R, with the package loaded (devtools::load_all()):
#
#   source("data-raw/build_finance_history.R")

folders <- c("tests/testthat/fixtures",
             list.dirs("tests/testthat/fixtures/history", recursive = TRUE))
files <- socialhousingR:::finance_files(folders[dir.exists(folders)])
files <- files[!grepl("^sample_|Live_Table", basename(files))]

cw <- socialhousingR:::sh_extdata("finance_concepts.csv")
composite <- cw[!is.na(cw$components) & nzchar(cw$components), , drop = FALSE]
single <- cw[is.na(cw$components) | !nzchar(cw$components), , drop = FALSE]
comps <- socialhousingR:::sh_extdata("finance_components.csv")

# Only years before these are taken from workbooks.
modern_start <- c(revenue = 2017L, capital = 2018L)

parts <- suppressWarnings(socialhousingR:::finance_annual_parts(
  files, single, composite, comps, modern_start, authorities = "all"))
hist <- do.call(rbind, lapply(parts, function(p) {
  p[c("la_code", "la_name", "la_class", "year", "concept", "value", "source_item")]
}))
hist <- hist[!is.na(hist$value), ]

# A year can have the same measure from two summary forms; keep one.
summary_src <- grepl("Housing services \\(GFRA only\\)", hist$source_item)
hist <- hist[!(summary_src & duplicated(hist[c("la_code", "year", "concept")])), ]
hist <- hist[!duplicated(hist[c("la_code", "year", "concept")]), ]
hist <- hist[order(hist$concept, hist$year, hist$la_code), ]

con <- gzfile("inst/extdata/finance_history.csv.gz", "w", encoding = "UTF-8")
utils::write.csv(hist, con, row.names = FALSE)
close(con)
message(nrow(hist), " rows; years ", min(hist$year), " to ", max(hist$year), "; ",
        length(unique(hist$la_code)), " authorities.")
