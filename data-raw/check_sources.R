# Monthly check, run by .github/workflows/check-sources.yaml.
#
# For every source the package can fetch: finds the newest file on GOV.UK,
# writes the link (and, for sources that move each year, the page) into
# inst/extdata/sources.csv if it has changed, then reads the new file with
# the package. Prints a report in Markdown and writes it to
# source-report.md. Exits with status 1 if a link could not be found or a
# file could not be read, so that the workflow can open an issue.
#
# Run it by hand from the package root with: Rscript data-raw/check_sources.R

suppressMessages(pkgload::load_all(".", quiet = TRUE))
options(socialhousingR.registry = FALSE, socialhousingR.check_days = FALSE,
        socialhousingR.cache_dir = file.path(tempdir(), "sh_cache"))

path <- "inst/extdata/sources.csv"
src <- utils::read.csv(path, colClasses = "character", na.strings = "", check.names = FALSE,
                       encoding = "UTF-8")
todo <- which(src$status == "available" & !is.na(src$file_pattern))
lines <- c("# Source check", "", paste("Run on", format(Sys.Date(), "%e %B %Y")), "")
changed <- character(); failed <- character()

for (i in todo) {
  id <- src$id[i]
  latest <- govuk_latest(src[i, , drop = FALSE], timeout = 60)
  if (is.null(latest)) {
    failed <- c(failed, id)
    lines <- c(lines, sprintf("- **%s**: no file matching `%s` was found on %s", id,
                              src$file_pattern[i], src$release_page[i]))
    next
  }
  if (!identical(latest$url, src$fallback_url[i])) {
    changed <- c(changed, id)
    lines <- c(lines, sprintf("- **%s**: new file `%s`", id, basename(latest$url)))
    src$fallback_url[i] <- latest$url
    if (!is.na(src$collection_page[i])) src$release_page[i] <- latest$page
  }
}

if (length(changed)) {
  utils::write.csv(src, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  suppressMessages(pkgload::load_all(".", quiet = TRUE))
}

# Read each source that has a reader, to catch a change of layout.
readers <- list(
  lahs = function() sh_lahs(c("council stock", "waiting list", "vacancy rate")),
  sales = function() sh_sales(),
  supply = function() sh_supply(),
  rsh = function() sh_rsh("all"),
  rsh_landlords = function() sh_rsh("all", level = "landlord"),
  core_tenancies = function() sh_core("1a"),
  core_tenants = function() sh_core("3a", "tenants"),
  revenue = function() sh_revenue(),
  capital = function() sh_capital(),
  rsh_release = function() sh_rsh("rent net", level = "landlord"),
  live_table_104 = function() sh_live_table(104),
  live_table_115 = function() sh_live_table(115),
  live_table_116 = function() sh_live_table(116),
  live_table_600 = function() sh_live_table(600),
  live_table_702 = function() sh_live_table(702),
  live_table_704 = function() sh_live_table(704),
  live_table_691 = function() sh_live_table(691)
)
lines <- c(lines, "", "## Reading each source", "")
for (id in names(readers)) {
  res <- tryCatch({
    x <- suppressWarnings(suppressMessages(readers[[id]]()))
    sprintf("%s rows, years %s to %s", format(nrow(x), big.mark = ","),
            if ("year_start" %in% names(x)) min(x$year_start, na.rm = TRUE) else "-",
            if ("year_start" %in% names(x)) max(x$year_start, na.rm = TRUE) else "-")
  }, error = function(e) {
    failed <<- c(failed, id)
    paste("FAILED:", conditionMessage(e))
  })
  lines <- c(lines, sprintf("- %s: %s", id, res))
}

lines <- c(lines, "", sprintf("%d link(s) changed, %d problem(s).", length(changed), length(unique(failed))))
writeLines(lines, "source-report.md")
cat(lines, sep = "\n")
if (length(failed)) quit(status = 1)
