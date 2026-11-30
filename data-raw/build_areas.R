# Add each current authority's county and combined authority to
# inst/extdata/la_lookup.csv, from two Office for National Statistics
# lookups (Open Geography Portal, Open Government Licence v3.0):
#   Local Authority District to County (April 2024) Lookup in EN
#   Local Authority District to Combined Authority (May 2025) Lookup in EN
# Saved as returned by the ArcGIS REST service, with
#   .../services/<name>/FeatureServer/0/query?where=1%3D1&outFields=*&returnGeometry=false&f=json
# for <name> = LAD24_CTY24_EN_LU and LAD25_CAUTH25_EN_LU.
# Run from the package root.
read_lu <- function(path) {
  x <- paste(readLines(path, warn = FALSE), collapse = "")
  att <- regmatches(x, gregexpr('"attributes":\\{[^}]*\\}', x))[[1]]
  field <- function(a, f) sub(paste0('.*"', f, '":"([^"]*)".*'), "\\1", a)
  nm <- unique(unlist(regmatches(att[1], gregexpr('"[A-Z0-9]+(CD|NM)"', att[1]))))
  nm <- gsub('"', "", nm)
  out <- as.data.frame(lapply(nm, function(f) field(att, f)), stringsAsFactors = FALSE)
  names(out) <- nm
  out
}
cty <- read_lu("data-raw/ons/LAD24_CTY24_EN_LU.json")
ca <- read_lu("data-raw/ons/LAD25_CAUTH25_EN_LU.json")
lk <- utils::read.csv("inst/extdata/la_lookup.csv", colClasses = "character", na.strings = "")
lk$county_code <- cty$CTY24CD[match(lk$current_code, cty$LAD24CD)]
lk$county_name <- cty$CTY24NM[match(lk$current_code, cty$LAD24CD)]
lk$combined_authority_code <- ca$CAUTH25CD[match(lk$current_code, ca$LAD25CD)]
lk$combined_authority_name <- ca$CAUTH25NM[match(lk$current_code, ca$LAD25CD)]
# Barnsley and Sheffield were given new codes in 2023; match those by name.
by_name <- is.na(lk$county_code) & lk$current_name %in% cty$LAD24NM[!cty$LAD24CD %in% lk$current_code]
lk$county_code[by_name] <- cty$CTY24CD[match(lk$current_name[by_name], cty$LAD24NM)]
lk$county_name[by_name] <- cty$CTY24NM[match(lk$current_name[by_name], cty$LAD24NM)]
cat("county lookups not matched to a current authority:", setdiff(cty$LAD24CD, lk$current_code), "\n")
cat("combined authority lookups not matched:", setdiff(ca$LAD25CD, lk$current_code), "\n")
utils::write.csv(lk, "inst/extdata/la_lookup.csv", row.names = FALSE, na = "")
