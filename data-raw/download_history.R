# Downloads the longer-run files that take the package further back and
# wider: capital outturn for 2000-01 to 2006-07, the housing live tables
# by local authority, and the social housing sales open data. Files go to
# tests/testthat/fixtures/history/ (kept out of the built package and out
# of git). Run from the package folder:
#
#   source("data-raw/download_history.R")
#
# Files already present are skipped. Links were read from the GOV.UK
# pages on 26 November 2026.

base <- "https://assets.publishing.service.gov.uk/media/"
files <- c(
  # Capital outturn, individual authorities, 2000-01 to 2006-07 (zip)
  "capital_2000-01_to_2006-07.zip" = "5a7ce534e5274a724f0be2ae/2000-01_to_2006-07_capital_expenditure_individual_LA_data.zip",
  # Live tables: rents, lettings and tenancies
  "Live_Table_600.ods"  = "6a2be263e50716856ed4afc4/Live_Table_600.ods",
  "Live_Table_602.ods"  = "6a2be281c39255c595b507bc/Live_Table_602.ods",
  "Live_Table_603.ods"  = "6a2be2a6d95ffddb05d4af62/Live_Table_603.ods",
  "Live_Table_702.xlsx" = "682c2f5c02662c6f8ec24475/Live_Table_702.xlsx",
  "Live_Table_704.xlsx" = "682c2f658999f671f3c24443/Live_Table_704.xlsx",
  "LA_stock_and_rents_2011-12_to_2018-19.ods" = "682c2f3b02662c6f8ec24474/Local_authority_dwelling_stock_and_average_weekly_rents_2011-12_to_2018-19.ods",
  # Live tables: dwelling stock
  "Live_Table_104.ods" = "6a0dcbcc40a9c699fd826eec/LiveTable104.ods",
  "Live_Table_109.ods" = "6ac3c719c9bd185c481eca13/LiveTable109.ods",
  "Live_Table_100.ods" = "6a0dcbb05c3c79da61662e38/LiveTable100.ods",
  "Live_Table_115.ods" = "6913374dd7081798fa18ad7c/Live_Table_115.ods",
  "Live_Table_116.ods" = "6a2bf3b215f2a70fac7e5e9f/Live_Table_116.ods",
  "Live_Table_612.ods" = "6a2bf45cd95ffddb05d4af8d/Live_Table_612.ods",
  "Live_Table_615.ods" = "6a2bf816e50716856ed4afdd/Live_Table_615.ods",
  # Social housing sales: open data and tables by local authority
  "SHSD_Open_Data_1980_2025.csv" = "6a2c1dcb1f6fa5c3377e5eac/SHSD_Open_Data_1980_2025.csv",
  "SHSD_data_dictionary.odt"     = "698b708d235b57593bc1bea6/Social_Housing_Sales_and_Demolitions_open_data_-_data_dictionary.odt",
  "Right_to_Buy_sales_open_data.csv"        = "6a703ce18319ab05f7caa304/Right_to_Buy_sales_open_data.csv",
  "Right_to_Buy_replacements_open_data.csv" = "6a703d1f8319ab05f7caa305/Right_to_Buy_replacements_open_data.csv",
  "Right_to_Buy_sales_data_dictionary.ods"  = "6a709f88e348732cfe958bd5/Right_to_Buy_sales_open_data_-_data_dictionary.ods",
  "Live_Table_691_quarterly_2021_Q4.ods" = "60eeb4388fa8f50c7450eb4b/Live_Table_691_2021_Q4.ods",
  "Live_Table_692_quarterly_2021_Q4.ods" = "60eeb44de90e0764d0ab7cea/Live_Table_692_2021_Q4.ods",
  "Live_Table_693_quarterly_2021_Q4.ods" = "60eeb45c8fa8f50c7ca55aea/Live_Table_693_2021_Q4.ods",
  "Live_Table_648.xlsx" = "5a7f23cbe5274a2e8ab4a5b5/LT_648.xlsx",
  "Live_Table_685.xlsx" = "5de7cdb7e5274a06d71f0402/LT_685_-_discontinued.xlsx"
)

dest <- file.path("tests", "testthat", "fixtures", "history")
if (!dir.exists(file.path("tests", "testthat", "fixtures"))) {
  stop("Run this from the package folder (the one containing DESCRIPTION).")
}
dir.create(dest, showWarnings = FALSE)

done <- 0L; skipped <- 0L; failed <- character()
for (name in names(files)) {
  target <- file.path(dest, name)
  if (file.exists(target)) { skipped <- skipped + 1L; next }
  ok <- tryCatch({
    utils::download.file(paste0(base, files[[name]]), target, mode = "wb", quiet = TRUE)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (ok && file.exists(target) && file.size(target) > 0) {
    done <- done + 1L
  } else {
    unlink(target)
    failed <- c(failed, name)
  }
}

zip <- file.path(dest, "capital_2000-01_to_2006-07.zip")
if (file.exists(zip)) {
  utils::unzip(zip, exdir = file.path(dest, "capital_2000-01_to_2006-07"))
}

message("Downloaded ", done, " file(s); ", skipped, " already present.")
if (length(failed)) message("Could not download: ", paste(failed, collapse = ", "))
