# Adds `additive` to inst/extdata/measures.csv: TRUE when figures for
# several authorities can be added together (counts and money), FALSE when
# they cannot (averages, rates, percentages, costs per home, and answers in
# words). sh_totals() and the boundary code read this column by name and by
# code, so an average is never summed however its column is named.
#
# Run after build_measures.R and build_names.R, from the package root:
# Rscript data-raw/build_additive.R

m <- utils::read.csv("inst/extdata/measures.csv", stringsAsFactors = FALSE, check.names = FALSE)

# LAHS: averages, rates, percentages and costs per home.
lahs_averages <- c(
  "b4ab",   # average value of shared ownership initial equity
  "b4ac",   # average shared ownership initial equity stake percentage
  "b4bb",   # average equity stake of staircasing transactions
  "cc3aa",  # years of residency required
  "f16c", "f16ac", "f16bc", "f16cc", "f16dc", "f16xc",   # cost per dwelling
  "f16e",   # percentage of stock inspected
  "f17a",   # proportion of homes non-decent
  "g1a",    # average relet time in days
  "h13a",   # arrears as a percentage of the rent roll
  "h14a"    # rent collection rate
)
# LAHS: questions answered in words (yes or no, a method, a rating band).
lahs_words <- c(
  "a0a", "a0b", "cc1cz", "cc2a", "cc2b", "cc2ba", "cc3c", "cc3ca", "cc3cb", "cc3cc",
  "cc4a", "cc4aa", "cc6b", "cc7a", "cc8a", "cc9a", "cc9aa", "cc10a", "f1a", "fb1aa",
  "f2daa", "f16ad", "f16ae", "f16bd", "f16be", "f16cd", "f16ce", "f16dd", "f16de", "f16f"
)
# Live tables of average weekly rents.
rent_tables <- c("live_table_702", "live_table_704")

code <- tolower(ifelse(is.na(m$code), "", m$code))
m$additive <- TRUE
m$additive[m$source == "lahs" & code %in% c(lahs_averages, lahs_words)] <- FALSE
m$additive[m$source == "live_table" & code %in% rent_tables] <- FALSE

# A LAHS measure whose wording says average, percentage, proportion or rate
# and is not in the lists above is new: stop so it is classified by hand.
wording <- grepl("average|percentage|proportion|per dwelling| rate$|as % of", tolower(m$label))
unseen <- m$source == "lahs" & wording & m$additive
if (any(unseen)) {
  stop("Classify by hand: ", paste(m$code[unseen], collapse = ", "))
}

utils::write.csv(m, "inst/extdata/measures.csv", row.names = FALSE)
