# Downloads the annual RO4 and COR workbooks that sh_housing_finance() can
# join to the modern data, into tests/testthat/fixtures/ (kept out of the
# built package and out of git). Run from the package folder:
#
#   source("data-raw/download_workbooks.R")
#
# Files already present are skipped. Links were read from the GOV.UK
# release pages on 26 November 2026. Files are saved under names that
# state the form and year.

base <- "https://assets.publishing.service.gov.uk/media/"
workbooks <- c(
  # Revenue outturn, housing services (RO4)
  "RO4_2009-10.xls"  = "5a7eb9c140f0b62305b82c89/RO4.xls",
  "RO4_2010-11.xls"  = "5a79a7b640f0b63d72fc7768/Revenue_Outturn__RO4__data_2010-11_by_LA_-_27-Nov-2012-v2.xls",
  "RO4_2011-12.xls"  = "5a7cce6440f0b6629523bed3/Revenue_Outturn__RO4__data_2011-12_by_LA_-_Revised_28-Nov-2013.xls",
  "RO4_2013-14.xls"  = "5a7ed4d740f0b6230268bd12/Revenue_Outturn__RO4__data_2013-14_by_LA.xls",
  "RO4_2014-15.xls"  = "5a8196a2ed915d74e33ff068/Revenue_Outturn__RO4__data_2014-15_by_LA_-_19-Nov-2015.xls",
  "RO4_2015-16.xlsx" = "5a81e417ed915d74e34009c6/RO4_2015-16_data_by_LA_-_Revision.xlsx",
  # Revenue outturn summaries for 2007-08 (no RO4 was published for that year)
  "RSX_2007-08.xls"  = "5a78c8bd40f0b62b22cbcc4f/1718916.xls",
  "RS_2007-08.xls"   = "5a74b79ce5274a3cb28669c6/1718946.xls",
  # Capital outturn: spending and receipts by service (COR1)
  "COR1_2008-09.xls"  = "5a78f89eed915d0422066c8b/1719204.xls",
  "COR1_2009-10.xls"  = "5a79e564ed915d042206bd29/1821113.xls",
  "COR1_2010-11.xls"  = "5a79540fe5274a3864fd60d5/2016359.xls",
  "COR1_2011-12.xls"  = "5a79065040f0b676f4a7d447/Capital_outturn_return__COR1__2011-12_Capital_Expenditure___Receipts_by_Service___Category_for_England.xls",
  "COR1_2012-13.xls"  = "5a74dd9ee5274a59fa715902/LA_drop-down_capital_expenditure_and_receipts_COR1_2012-13_by_service_breakdown.xls",
  "COR1_2014-15.xls"  = "5a80b760ed915d74e33fbff9/LA_drop-down_capital_expenditure_and_receipts_COR1_2014-15_by_service_breakdown.xls",
  "COR1_2015-16.xls"  = "5a802cf340f0b62302691f5e/LA_drop-down_capital_expenditure_and_receipts_COR1_2015-16_by_service_breakdown.xls",
  "COR1_2016-17.xlsx" = "5a82bed640f0b62305b941fd/COR1-2_Total_payments_on_fixed_assets_Total_expenditure___Total_receipts.xlsx",
  # Capital outturn: totals and financing (COR4)
  "COR4_2008-09.xls"  = "5a79084eed915d042206741d/1719274.xls",
  "COR4_2009-10.xls"  = "5a790025ed915d07d35b4147/1821128.xls",
  "COR4_2010-11.xls"  = "5a78a33a40f0b62b22cbb95e/2016372.xls",
  "COR4_2011-12.xls"  = "5a78ac9440f0b62b22cbbe0e/LA_drop-down_capital_expenditure_receipts__financing_COR4_2011-12.xls",
  "COR4_2012-13.xls"  = "5a7c0e7fed915d41476227f2/LA_drop-down_capital_expenditure_receipts_and_financing_COR4_2012-13.xls",
  "COR4_2014-15.xls"  = "5a7f3df8ed915d74e33f536c/LA_drop-down_capital_expenditure_receipts_and_financing_COR4_2014-15.xls",
  "COR4_2015-16.xls"  = "5a7f5d02ed915d74e33f5f8b/LA_drop-down_capital_expenditure_receipts_and_financing_COR4_2015-16.xls",
  "COR4_2016-17.xlsx" = "5a81eb8a40f0b62305b91838/COR4_Total_capital_expenditure___receipts_Financing___Prudential_information.xlsx"
)

dest_dir <- file.path("tests", "testthat", "fixtures")
if (!dir.exists(dest_dir)) stop("Run this from the package folder (the one with DESCRIPTION).")

done <- character(); failed <- character()
for (name in names(workbooks)) {
  dest <- file.path(dest_dir, name)
  if (file.exists(dest) && file.info(dest)$size > 10000) next
  ok <- tryCatch({
    utils::download.file(paste0(base, workbooks[[name]]), dest, mode = "wb", quiet = TRUE)
    file.info(dest)$size > 10000
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (isTRUE(ok)) done <- c(done, name) else {
    failed <- c(failed, name)
    if (file.exists(dest)) file.remove(dest)
  }
}
message("Downloaded ", length(done), " workbook(s); ",
        length(workbooks) - length(done) - length(failed), " already present.")
if (length(failed)) message("Could not download: ", paste(failed, collapse = ", "))
