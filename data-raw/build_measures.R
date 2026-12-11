# Builds inst/extdata/measures.csv, the catalogue searched by sh_find().
# Needs the real dictionary files; run from the package folder with the
# package loaded and the paths below pointing at local copies.
#
#   source("data-raw/build_measures.R")

fx <- Sys.getenv("SOCIALHOUSING_FIXTURES", "tests/testthat/fixtures")
pick <- function(pattern) list.files(fx, pattern = pattern, full.names = TRUE)[1]

al <- socialhousingR:::sh_extdata("aliases.csv")
alias <- function(source, code) al$name[match(paste(source, tolower(code)), paste(al$source, tolower(al$code)))]
clean <- function(x) gsub("\\s+", " ", gsub("£", "GBP ", x))

lahs <- socialhousingR::sh_dictionary("lahs", file = pick("^LAHS_accessible.*\\.ods$"))
m_lahs <- data.frame(source = "lahs", name = alias("lahs", lahs$code), code = lahs$code,
                     label = clean(lahs$description), landlord = lahs$landlord,
                     start_year = lahs$start_year, end_year = lahs$end_year,
                     how = sprintf('sh_lahs("%s")', ifelse(is.na(alias("lahs", lahs$code)), lahs$code, alias("lahs", lahs$code))))

rev <- socialhousingR::sh_dictionary("revenue", file = pick("^Revenue_Outturn_metadata.*\\.ods$"))
rev <- rev[rev$form == "RO4", ]
m_rev <- data.frame(source = "revenue", name = alias("revenue", rev$code), code = rev$code,
                    label = clean(rev$description), landlord = rev$landlord,
                    start_year = rev$start_year, end_year = rev$end_year,
                    how = sprintf('sh_revenue("%s")', ifelse(is.na(alias("revenue", rev$code)), rev$code, alias("revenue", rev$code))))

cap <- socialhousingR::sh_dictionary("capital", file = pick("^Metadata_COR.*\\.ods$"))
cap <- cap[grepl("hous|hra|mrr", cap$code, ignore.case = TRUE), ]
m_cap <- data.frame(source = "capital", name = alias("capital", cap$code), code = cap$code,
                    label = clean(cap$description), landlord = cap$landlord,
                    start_year = cap$start_year, end_year = cap$end_year,
                    how = sprintf('sh_capital("%s")', ifelse(is.na(alias("capital", cap$code)), cap$code, alias("capital", cap$code))))

fin <- socialhousingR::sh_housing_finance()
series <- socialhousingR::sh_housing_finance("all", authorities = "all")
finance_first_year <- tapply(series$year_start[!is.na(series$value)], series$measure[!is.na(series$value)], min)
m_fin <- data.frame(source = "finance", name = fin$measure, code = NA_character_,
                    label = fin$label, landlord = fin$landlord,
                    # The first year each measure has a figure, read from the series itself.
                    start_year = finance_first_year[fin$measure], end_year = NA_integer_,
                    how = sprintf('sh_housing_finance("%s")', fin$measure))

lt <- socialhousingR::sh_live_table()
m_lt <- data.frame(source = "live_table", name = lt$measure, code = paste0("live_table_", lt$table),
                   label = lt$title, landlord = lt$landlord,
                   start_year = NA_integer_, end_year = NA_integer_,
                   how = sprintf("sh_live_table(%s)", lt$table))

m_sales <- data.frame(source = "sales", name = c("sales", "demolitions"), code = NA_character_,
                      label = c("Sales of social housing by scheme: Right to Buy, other sales to sitting tenants, low cost home ownership, other sales",
                                "Demolitions of social housing"),
                      landlord = "local_authority and housing_association", start_year = 1980L, end_year = NA_integer_,
                      how = c('sh_sales(type = "sale")', 'sh_sales(type = "demolition")'))

out <- rbind(m_fin, m_lt, m_sales, m_lahs, m_rev, m_cap)
utils::write.csv(out, "inst/extdata/measures.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")
message(nrow(out), " measures written.")
