# Adds `next_code` to inst/extdata/la_lookup.csv: the authority each one
# became first when it was abolished. boundary_map() follows this chain a
# year at a time, so an authority merged twice (Taunton Deane into Somerset
# West and Taunton in 2019, then into Somerset in 2023) lands in the right
# place for any year in between.
#
# The successor is the authority with the same current code that began the
# year after this one ended. The script stops if that is not exactly one
# authority, which is the moment to fill the column in by hand.
#
# Run from the package root: Rscript data-raw/build_next_code.R

lk <- utils::read.csv("inst/extdata/la_lookup.csv", colClasses = "character", na.strings = "")
first <- as.integer(lk$first_year)
last <- as.integer(lk$last_year)
latest <- max(last)

lk$next_code <- NA_character_
for (i in which(last < latest)) {
  cand <- lk$la_code[lk$current_code == lk$current_code[i] & first == last[i] + 1L]
  if (length(cand) != 1L) {
    stop("No single successor for ", lk$la_code[i], " ", lk$la_name[i], ": ", paste(cand, collapse = ", "))
  }
  lk$next_code[i] <- cand
}

front <- c("la_code", "la_name", "current_code", "current_name", "next_code")
lk <- lk[c(front, setdiff(names(lk), front))]
utils::write.csv(lk, "inst/extdata/la_lookup.csv", row.names = FALSE, na = "")
