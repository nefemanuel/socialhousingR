# Builds inst/extdata/lahs_variables.csv.
#
# Source: the Data_Dictionary sheet of the LAHS accessible open data file
# (1978-79 to 2024-25, updated 25 June 2026), read on 26 November 2026.
# Each variable was classified from its dictionary entry with these rules,
# applied in order:
#   1. description says "owned by Private Registered Providers"  -> housing_association
#   2. description says "owned by non-registered providers"      -> other_provider
#   3. description says owned by the local authority             -> local_authority
#   4. Scope is "Housing Revenue Account stock only"             -> local_authority (basis: scope)
#   5. section F and description is about private sector homes   -> private_sector
#   6. description names PRP dwellings / other public sector / LA stock / Right to Buy
#   7. description is about the housing register or allocations  -> area
#   8. section default: B -> local_authority; CC and I -> area   (basis: section)
#   9. otherwise                                                  -> unclassified
# The compact file holds code, class:basis, start year, end year.

x <- scan("data-raw/lahs_variables_compact_full.txt", what = "", sep = ";", quiet = TRUE)
p <- do.call(rbind, strsplit(paste0(x, ", "), ","))
cls <- do.call(rbind, strsplit(paste0(p[, 2], " "), ":"))
landlord <- c(L = "local_authority", H = "housing_association", O = "other_provider",
              P = "private_sector", A = "area", U = "unclassified")[cls[, 1]]
basis <- c(d = "description", s = "scope", c = "section")[trimws(cls[, 2])]
out <- data.frame(
  code = p[, 1],
  section = sub("[0-9].*$", "", p[, 1]),
  landlord = unname(landlord),
  landlord_basis = unname(basis),
  start_year = trimws(p[, 3]),
  end_year = trimws(p[, 4])
)
stopifnot(nrow(out) == 605, !anyDuplicated(out$code))
write.csv(out, "inst/extdata/lahs_variables.csv", row.names = FALSE, na = "", quote = FALSE)
