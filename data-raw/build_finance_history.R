# Builds inst/extdata/finance_history.csv.gz: the housing finance measures
# for the years before the multi-year data sets begin, read once from the
# annual RO4, RS, RSX and COR workbooks so that users do not need them.
#
# The workbooks are the ones listed in inst/extdata/finance_workbooks.csv,
# which records the link and GOV.UK page of each. Every row of the series
# keeps the name of the workbook it was read from, in `source_file`.
#
# Run from the package folder with the package loaded (devtools::load_all()):
#
#   source("data-raw/build_finance_history.R")
#
# Set `folder` to a folder that already holds the workbooks to skip the
# download.

if (!exists("folder")) folder <- NULL
books <- if (is.null(folder)) {
  socialhousingR::sh_finance_workbooks(download = TRUE)$path
} else {
  file.path(folder, socialhousingR::sh_finance_workbooks()$file)
}
files <- socialhousingR:::finance_files(books[!is.na(books) & file.exists(books)])

cw <- socialhousingR:::sh_extdata("finance_concepts.csv")
composite <- cw[!is.na(cw$components) & nzchar(cw$components), , drop = FALSE]
single <- cw[is.na(cw$components) | !nzchar(cw$components), , drop = FALSE]
comps <- socialhousingR:::sh_extdata("finance_components.csv")

# Only years before these are taken from workbooks.
modern_start <- c(revenue = 2017L, capital = 2018L)

parts <- suppressWarnings(socialhousingR:::finance_annual_parts(
  files, single, composite, comps, modern_start, authorities = "all"))
hist <- do.call(rbind, lapply(parts, function(p) {
  p[c("la_code", "la_name", "la_class", "year_start", "concept", "value", "source_item", "source_file")]
}))
hist <- hist[!is.na(hist$value), ]

# A year can have the same measure from two summary forms; keep one.
summary_src <- grepl("Housing services \\(GFRA only\\)", hist$source_item)
hist <- hist[!(summary_src & duplicated(hist[c("la_code", "year_start", "concept")])), ]
hist <- hist[!duplicated(hist[c("la_code", "year_start", "concept")]), ]
hist <- hist[order(hist$concept, hist$year_start, hist$la_code), ]

con <- gzfile("inst/extdata/finance_history.csv.gz", "w", encoding = "UTF-8")
utils::write.csv(hist, con, row.names = FALSE)
close(con)
message(nrow(hist), " rows; years ", min(hist$year_start), " to ", max(hist$year_start), "; ",
        length(unique(hist$la_code)), " authorities; ",
        length(unique(hist$source_file)), " workbooks.")
