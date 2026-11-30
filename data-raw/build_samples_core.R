# Build inst/extdata/samples/core_tenancies_sample.ods: three tables copied
# unchanged from the CORE tenancies summary tables, with the contents and
# notes sheets, as a minimal OpenDocument spreadsheet.
# Rscript data-raw/build_samples_core.R <path to the published .ods>
devtools::load_all(quiet = TRUE)
src <- commandArgs(TRUE)[1]
keep <- c("Table_1a", "Table_1c", "Table_2c")
esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
sheet <- function(name, rows) {
  paste0('<table:table table:name="', name, '">', paste(vapply(rows, function(r) {
    paste0("<table:table-row>", paste0('<table:table-cell office:value-type="string"><text:p>',
           esc(ifelse(is.na(r), "", r)), "</text:p></table:table-cell>", collapse = ""), "</table:table-row>")
  }, character(1)), collapse = ""), "</table:table>")
}
rows_of <- function(s) ods_sheet_rows(src, paste0('"', s, '"'))
contents <- rows_of("Contents")
contents <- contents[vapply(contents, function(r) !grepl("^Table", r[1]) || gsub(" ", "_", r[1]) %in% keep, logical(1))]
body <- c(sheet("Cover", list("CORE Social Housing Lettings Tenancies: a sample of three tables, figures unchanged")),
          sheet("Contents", contents), sheet("Notes", rows_of("Notes")),
          vapply(keep, function(s) sheet(s, rows_of(s)), character(1)))
xml <- paste0('<?xml version="1.0" encoding="UTF-8"?><office:document-content xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" xmlns:table="urn:oasis:names:tc:opendocument:xmlns:table:1.0" xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0" office:version="1.2"><office:body><office:spreadsheet>',
              paste(body, collapse = ""), "</office:spreadsheet></office:body></office:document-content>")
tmp <- tempfile(); dir.create(file.path(tmp, "META-INF"), recursive = TRUE)
writeLines("application/vnd.oasis.opendocument.spreadsheet", file.path(tmp, "mimetype"), sep = "")
writeLines(xml, file.path(tmp, "content.xml"), useBytes = TRUE)
writeLines('<?xml version="1.0" encoding="UTF-8"?><manifest:manifest xmlns:manifest="urn:oasis:names:tc:opendocument:xmlns:manifest:1.0" manifest:version="1.2"><manifest:file-entry manifest:full-path="/" manifest:media-type="application/vnd.oasis.opendocument.spreadsheet"/><manifest:file-entry manifest:full-path="content.xml" manifest:media-type="text/xml"/></manifest:manifest>', file.path(tmp, "META-INF", "manifest.xml"))
out <- normalizePath("inst/extdata/samples", mustWork = TRUE)
old <- setwd(tmp); utils::zip(file.path(out, "core_tenancies_sample.ods"), c("mimetype", "content.xml", "META-INF/manifest.xml"), flags = "-q -X"); setwd(old)
