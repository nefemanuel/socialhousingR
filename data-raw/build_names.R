# Gives every LAHS variable and every housing line of the revenue and
# capital outturn data sets a plain name, built from the publisher's own
# description. Writes them to inst/extdata/aliases.csv (name to code) and
# into the `name` column of inst/extdata/measures.csv.
#
# Names already in aliases.csv were chosen by hand and are kept. A name
# is first shortened by replacing stock phrases (see `swap`). One still
# longer than 40 characters keeps its first three words and as many of its
# last words as fit. Names that would still be the same end in the
# publisher's code, so every name is unique within its source.
#
# Run from the package root, after data-raw/build_measures.R:
#
#   source("data-raw/build_names.R")

swap <- c(
  # Units and asides: the notes give them in full.
  "\\(gbp ?0*'?s?\\)" = "", "gbp 000'?s?" = "", "\\(y or n\\)" = "", "\\(e2 version\\)" = "e2",
  "\\(e2 total\\)" = "e2", "\\(hh?s?rs\\)" = "", "\\(according to the hhsrs\\)" = "",
  "\\(using the census definition" = "", "\\(data from e&r1\\)" = "",
  # Specific phrases first: the general rules further down would break them.
  "vacant dwellings owned by (the |your )?local authority" = "vacant",
  "vacant shared accommodation owned by (the |your )?local authority" = "vacant shared",
  "number of dwellings owned by your local authority that had" = "council homes",
  "vacant for 0 ?- ?6 weeks" = "under 6wk", "vacant for 6 weeks ?[-,] ?6 months" = "6wk to 6mo",
  "vacant for over 6 months" = "over 6mo", "units units" = "units",
  "\\(lines [^)]*\\)" = "", "sub-total" = "subtotal",
  "([0-9])\\+ bedrooms?" = "\\1bed plus",
  "property, plant and equipment, of which for housing" = "housing assets",
  "value of assets held (in|by the)" = "", "total value of assets held" = "total",
  "capital financing requirement as at 1 april [0-9]{4}" = "cfr start",
  "capital financing requirement as at 31 march [0-9]{4}" = "cfr end",
  "as at 31 march" = "", "amount, of which attributable to (the )?hra" = "hra share",
  "excluding from other local authorities" = "not from other councils",
  "rent rebates to hra tenants" = "hra rebates",
  "([0-9]) bedrooms?" = "\\1bed", "more than ([0-9]) bedrooms" = "over \\1bed",
  # Who owns it, and how it was paid for.
  "not reported to (the )?homes england or the greater london authority" = "",
  "funded without developer contributions" = "nodev",
  "funded with developer contributions" = "dev",
  "without developer contributions" = "nodev",
  "with developer contributions and right to buy receipts" = "dev rtb",
  "with developer contributions" = "dev",
  "owned by (the |your )?local authorit(y|ies)" = "council",
  "owned by private registered providers" = "ha",
  "owned by non-registered providers" = "other",
  "private registered providers?" = "ha",
  "non-registered providers?" = "other providers",
  # Affordable housing supply (sections I and J).
  "non-new build provision of (new )?affordable housing" = "non new",
  "new build affordable housing" = "newbuild",
  "provision of affordable housing" = "affordable supply",
  "affordable home ownership" = "home ownership", "intermediate rent" = "intermediate",
  "london affordable rent" = "london rent",
  "in populations of less than 3,000 people" = "small settlements",
  "rural exception sites" = "rural exception",
  # Changes to council stock (section K).
  "gains to rental local authority housing revenue account stock" = "hra gain",
  "losses to rental local authority housing revenue account stock" = "hra loss",
  "gains to local authority ownership stock" = "owned gain",
  "losses to local authority ownership stock" = "owned loss",
  "change (in|of) tenure" = "tenure change",
  # Vacant homes (section E).
  "vacant dwellings owned by local authority" = "vacant",
  "vacant shared accommodation owned by local authority" = "vacant shared",
  "temporarily unavailable for letting" = "temp unavailable",
  "permanently unavailable for letting" = "perm unavailable",
  "unavailable for letting" = "unavailable",
  "available for letting" = "available",
  "in local authority geographical area" = "in area",
  # Stock condition (section F).
  "number of dwellings owned by your local authority that had" = "council homes",
  "over the year" = "", "during (the )?year" = "",
  "houses in multiple occupation \\(hmos\\)" = "hmo",
  "private rented sector" = "prs",
  "category 1 hazards" = "cat1 hazards",
  "energy performance certificate \\(epc\\)" = "epc",
  "provide an estimate of the total number of" = "estimated",
  "state the actual number of" = "", "how many" = "",
  "non-decent" = "nondecent",
  # Waiting lists and lettings (sections C and D).
  "households on (the )?housing register \\(or waiting list\\)" = "waiting list",
  "housing register \\((or )?waiting list\\)" = "waiting list",
  "with reasonable preference through" = "preference",
  "requiring" = "", "an unspecified number of bedrooms or on the register more than once" = "unspecified bedrooms",
  "dwellings let to" = "lets", "dwellings let" = "lets",
  "existing social tenants" = "existing tenants",
  "new tenants to social housing" = "new tenants",
  "who have moved from outside the local authority area" = "from outside area",
  "uk armed forces community" = "armed forces",
  # Sales (section B).
  "right to buy" = "rtb", "dwellings sold" = "sales", "sale price" = "price",
  "other sales to sitting tenants" = "sitting tenant sales",
  # Revenue outturn.
  "net current expenditure" = "net", "total expenditure" = "spend", "running expenses" = "running",
  "employees" = "staff", "total income" = "income", "sales, fees and charges" = "fees",
  "management and support services" = "mgmt",
  "temporary accommodation" = "ta", "bed ?(and|/) ?breakfast accommodation" = "bnb",
  "bed and breakfast" = "bnb",
  "private sector accommodation leased by (the )?authority or by" = "private leased by council or",
  "private managed accommodation leased by the authority" = "private managed leased",
  "accommodation within the authority's own stock" = "own stock",
  "nightly paid, privately managed accommodation" = "nightly paid",
  "housing benefits?" = "hb", "discretionary payments" = "discretionary",
  "housing strategy, advice and enabling" = "housing strategy",
  "\\(including reception centres, emergency units and refuges\\)" = "",
  "homelessness services: " = "homelessness ", "homelessness: " = "homelessness ",
  "housing revenue account" = "hra", "\\(non-hra\\)" = "non hra", "\\(hra\\)" = "hra",
  # Capital outturn.
  "housing hra -" = "hra", "housing non hra -" = "non hra", "total housing -" = "housing",
  "new construction, conversion & renovation" = "construction",
  "acquisition of land & existing buildings" = "land buildings",
  "vehicles, plant, furniture & equipment" = "vehicles equipment",
  "plant, furniture & equipment" = "equipment",
  "intangible fixed assets" = "intangibles", "tangible fixed assets" = "fixed assets",
  "loans (or|&) other financial assistance" = "loans",
  "acquisition of share or loan capital" = "share capital",
  "amount, of which used to finance hra capital expenditure" = "financing hra",
  "amount, of which attributable to the hra" = "hra share",
  "total capital expenditure" = "capital spend", "total capital receipts" = "receipts",
  "of which" = "", "excluding to" = "not to", "including" = "",
  "total borrowing & credit arrangements not supported by central government" = "unsupported borrowing",
  "total resources used to finance capital expenditure" = "total financing",
  # General.
  "local authorit(y|ies)" = "council",
  "affordable housing" = "affordable",
  "number of " = "", "total number of " = "total ",
  "dwellings" = "homes", "dwelling" = "home",
  "expenditure" = "spend", "&" = " and ", "\\+" = " and ", "%" = " percent "
)
stop_words <- c("the", "of", "a", "an", "by", "to", "in", "for", "and", "or", "your", "all",
                "that", "which", "are", "is", "as", "at", "on", "from", "their", "this", "be",
                "with", "using", "including", "those", "any", "have", "has", "does", "do", "it")

plain_name <- function(label, cap = 40) {
  x <- tolower(label)
  x <- gsub("'s\\b", "", x, perl = TRUE)
  for (i in seq_along(swap)) x <- gsub(names(swap)[i], swap[[i]], x, perl = TRUE)
  x <- gsub("[^a-z0-9]+", " ", x)
  vapply(strsplit(trimws(x), " +"), function(w) {
    w <- w[!w %in% stop_words & nzchar(w)]
    w[w == "nodev"] <- "no_dev"
    full <- paste(w, collapse = "_")
    if (nchar(full) <= cap) return(full)
    # Too long: keep how the description starts and how it ends, because
    # the end is what tells similar variables apart.
    head <- w[seq_len(min(3L, length(w)))]
    rest <- w[-seq_along(head)]
    tail <- character()
    for (k in rev(rest)) {
      if (nchar(paste(c(head, k, tail), collapse = "_")) > cap) break
      tail <- c(k, tail)
    }
    paste(c(head, tail), collapse = "_")
  }, character(1))
}

m <- utils::read.csv("inst/extdata/measures.csv", stringsAsFactors = FALSE, check.names = FALSE)
al <- utils::read.csv("inst/extdata/aliases.csv", stringsAsFactors = FALSE)
hand <- al[!duplicated(paste(al$source, tolower(al$code))), ]

for (src in c("lahs", "revenue", "capital")) {
  all_rows <- which(m$source == src & nzchar(m$code))
  # A code can be listed twice when its description changed; name it once.
  rows <- all_rows[!duplicated(tolower(m$code[all_rows]))]
  nm <- plain_name(m$label[rows])
  nm[!nzchar(nm)] <- "measure"
  h <- hand[hand$source == src, ]
  kept <- match(tolower(m$code[rows]), tolower(h$code))
  nm[!is.na(kept)] <- h$name[kept[!is.na(kept)]]
  # Names shared by several codes, or that clash with a hand-picked name
  # for another code, are told apart by the code.
  # A name shared by several codes is first given more room; if the longer
  # names still match, they are told apart by the (end of the) code.
  is_clash <- function(nm) (duplicated(nm) | duplicated(nm, fromLast = TRUE) | nm %in% h$name) & is.na(kept)
  clash <- is_clash(nm)
  nm[clash] <- plain_name(m$label[rows][clash], cap = 60)
  clash <- is_clash(nm)
  short_code <- sub("^.*_([^_]+_[^_]+)$", "\\1", tolower(m$code[rows]))
  nm[clash] <- paste(mapply(plain_name, m$label[rows][clash], 40 - nchar(short_code[clash]) - 1L),
                     short_code[clash], sep = "_")
  # Last resort (the same line reported on two forms): add the form.
  clash <- is_clash(nm)
  form <- tolower(sub("[_-].*$", "", m$code[rows]))
  nm[clash] <- paste(mapply(plain_name, m$label[rows][clash], 40 - nchar(form[clash]) - 1L),
                     form[clash], sep = "_")
  if (anyDuplicated(nm)) { d <- nm %in% nm[duplicated(nm)]; print(data.frame(nm = nm[d], code = m$code[rows][d], label = substr(m$label[rows][d], 1, 90))); stop("duplicate names") }
  m$name[all_rows] <- nm[match(tolower(m$code[all_rows]), tolower(m$code[rows]))]
}

keep_hand <- al[!al$source %in% c("lahs", "revenue", "capital"), ]
new <- m[m$source %in% c("lahs", "revenue", "capital") & nzchar(m$code), c("source", "name", "code")]
new <- new[!duplicated(paste(new$source, tolower(new$code))), ]
# Second names chosen by hand for a code that already has one still work.
extra <- al[al$source %in% c("lahs", "revenue", "capital") &
              !paste(al$source, al$name) %in% paste(new$source, new$name), ]
out <- rbind(new, extra, keep_hand)
utils::write.csv(out, "inst/extdata/aliases.csv", row.names = FALSE, quote = FALSE)
utils::write.csv(m, "inst/extdata/measures.csv", row.names = FALSE)
message(nrow(new), " names written; longest is ", max(nchar(new$name)), " characters.")
