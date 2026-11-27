# Gives every LAHS variable and every housing line of the revenue and
# capital outturn data sets a plain name, built from the publisher's own
# description. Writes them to inst/extdata/aliases.csv (name to code) and
# into the `name` column of inst/extdata/measures.csv.
#
# Names already in aliases.csv were chosen by hand and are kept. A name
# longer than 60 characters keeps its first four words and as many of its
# last words as fit. Names that would still be the same end in the
# publisher's code, so every name is unique within its source.
#
# Run from the package root, after data-raw/build_measures.R:
#
#   source("data-raw/build_names.R")

swap <- c(
  "not reported to homes england or the greater london authority" = "unreported",
  "not reported to the homes england or the greater london authority" = "unreported",
  "funded without developer contributions" = "no developer contributions",
  "funded with developer contributions" = "with developer contributions",
  "without developer contributions" = "no developer contributions",
  "private registered providers?" = "housing association",
  "non-registered providers?" = "other provider",
  "housing revenue account" = "hra",
  "\\(hra\\)" = "hra",
  "local authority" = "council",
  "local authorities" = "council",
  "energy performance certificate \\(epc\\)" = "epc",
  "right to buy" = "rtb",
  "affordable housing" = "affordable",
  "affordable home ownership" = "affordable ownership",
  "housing register \\(or waiting list\\)" = "waiting list",
  "\\(gbp 000'?s\\)" = "gbp thousands",
  "\\(gbp 000\\)" = "gbp thousands",
  "\\(gbp ?\\)" = "gbp",
  "gbp 000'?s" = "gbp thousands",
  "temporary accommodation" = "temporary accom",
  "bed and breakfast" = "b and b",
  "sales, fees and charges" = "fees charges",
  "new construction, conversion & renovation" = "construction",
  "acquisition of land & existing buildings" = "land buildings",
  "plant, furniture & equipment" = "equipment",
  "number of " = "", "total number of " = "total ",
  "dwellings" = "homes", "dwelling" = "home",
  "expenditure" = "spend", "&" = " and ", "\\+" = " and ", "%" = " percent "
)
stop_words <- c("the", "of", "a", "an", "by", "to", "in", "for", "and", "or", "your", "all",
                "that", "which", "are", "is", "as", "at", "on", "from", "their", "this", "be",
                "with", "using", "including", "those", "any", "have", "has", "does", "do", "it")

plain_name <- function(label) {
  x <- tolower(label)
  x <- gsub("'s\\b", "", x, perl = TRUE)
  for (i in seq_along(swap)) x <- gsub(names(swap)[i], swap[[i]], x, perl = TRUE)
  x <- gsub("no developer contributions", "nodevcontrib", x, fixed = TRUE)
  x <- gsub("with developer contributions", "devcontrib", x, fixed = TRUE)
  x <- gsub("[^a-z0-9]+", " ", x)
  vapply(strsplit(trimws(x), " +"), function(w) {
    w <- w[!w %in% stop_words & nzchar(w)]
    w[w == "nodevcontrib"] <- "no_dev_contrib"
    w[w == "devcontrib"] <- "dev_contrib"
    full <- paste(w, collapse = "_")
    if (nchar(full) <= 60) return(full)
    # Too long: keep how the description starts and how it ends, because
    # the end is what tells similar variables apart.
    head <- w[seq_len(min(4L, length(w)))]
    rest <- w[-seq_along(head)]
    tail <- character()
    for (k in rev(rest)) {
      if (nchar(paste(c(head, k, tail), collapse = "_")) > 60) break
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
  clash <- (duplicated(nm) | duplicated(nm, fromLast = TRUE) | nm %in% h$name) & is.na(kept)
  nm[clash] <- paste(nm[clash], tolower(m$code[rows][clash]), sep = "_")
  stopifnot(!anyDuplicated(nm))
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
