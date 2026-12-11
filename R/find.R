#' Search every source for a measure
#'
#' Looks for words in the names, codes and descriptions of everything the
#' package can return, across the Local Authority Housing Statistics,
#' revenue outturn (housing form), capital outturn (housing items), the
#' joined finance series, the live tables and the sales data. Use it to
#' find what something is called before asking for it.
#'
#' @param text One or more words. A row is returned when it contains all
#'   of them, in any order; case is ignored.
#' @param source Optional: keep only `"lahs"`, `"revenue"`, `"capital"`,
#'   `"finance"`, `"live_table"`, `"sales"`, `"supply"`, `"rsh"` or `"core"`.
#'
#' @section Which source comes first:
#' Matches are listed with the first place to look at the top. For money
#' that is the joined finance series ([sh_housing_finance()]). For
#' everything else councils report about their own housing (stock, empty
#' homes, waiting lists, lettings, evictions, sales) it is the Local
#' Authority Housing Statistics ([sh_lahs()]), which is one file with the
#' longest run of years by authority. The live tables follow: use them
#' for England totals, housing associations, average rents and quarterly
#' figures. `see_also` says when another source is the better choice for
#' a row.
#'
#' @return A tibble with one row per match: `source`, `name` (the plain
#'   name to ask for, when there is one), `code` (the publisher's code),
#'   `label`, `landlord`, `start_year`, `end_year`, `how` (the call that
#'   returns it) and `see_also` (when to use a different source).
#' @examples
#' # Everyday words find the publishers' terms
#' sh_find("empty homes")[1:5, c("source", "name", "how")]
#' sh_find("waiting list")[1:5, c("source", "name", "start_year", "how")]
#'
#' # Money comes from the finance series first
#' sh_find("temporary accommodation")[1:3, c("source", "name", "how")]
#'
#' # Housing associations start with the Regulator's data
#' sh_find("housing association rent")[1:3, c("source", "name", "how")]
#'
#' # When another source is the better choice
#' sh_find("council stock")$see_also[1]
#' @export
sh_find <- function(text, source = NULL) {
  if (!is.character(text) || anyNA(text)) {
    cli::cli_abort("{.arg text} must be one or more words to look for.",
                   class = "socialhousingR_bad_argument")
  }
  cat <- sh_extdata("measures.csv")
  cat$additive <- NULL   # read by is_additive(), not part of a search result
  # Totals and rates the package works out are found the same way.
  agg <- sh_aggregates()
  cat <- rbind(cat, data.frame(
    source = "lahs", name = agg$name, code = NA_character_,
    label = paste0(agg$label, " (calculated: ", agg$calculation, ")"),
    landlord = "local_authority", start_year = as.character(agg$start_year),
    end_year = as.character(agg$end_year),
    how = sprintf('sh_lahs("%s")', agg$name), stringsAsFactors = FALSE
  )[names(cat)])
  # So are the newer sources, each of which describes itself.
  rsh <- rsh_spec()
  extra <- data.frame(
    source = c(rep("supply", 4), rep("rsh", nrow(rsh)), rep("core", 2)),
    name = c("affordable_completions", "affordable_starts", "social_rent_completions",
             "social_rent_starts", rsh$name, "lettings", "tenants"),
    code = NA_character_,
    label = c("Affordable homes completed, all tenures, providers and funding (new affordable housing supply)",
              "Affordable homes started (new affordable housing supply)",
              "Social rent homes completed (new supply, new build and acquisitions)",
              "Social rent homes started (new supply)",
              paste0("Housing association (private registered provider): ", rsh$label),
              "New social housing lettings in England by type of letting, tenancy, rent and property (CORE)",
              "New social housing lettings in England by tenant: household, age, income, previous housing (CORE)"),
    landlord = c(rep("local_authority and housing_association", 4),
                 rep("housing_association", nrow(rsh)),
                 rep("local_authority and housing_association", 2)),
    start_year = c("1991", "2015", "1991", "2015", rep("2016", nrow(rsh)), "1995", "2007"),
    end_year = NA_character_,
    how = c("sh_supply()", "sh_supply(activity = \"starts\")", "sh_supply(tenure = \"social rent\")",
            "sh_supply(activity = \"starts\", tenure = \"social rent\")",
            sprintf('sh_rsh("%s")', rsh$name),
            "sh_core(release = \"tenancies\")", "sh_core(release = \"tenants\")"),
    stringsAsFactors = FALSE
  )
  cat <- rbind(cat, extra[names(cat)])
  if (!is.null(source)) {
    bad <- setdiff(source, unique(cat$source))
    if (length(bad)) {
      cli::cli_abort(c("Unknown source{?s}: {.val {bad}}.",
                       "i" = "Choose from {.val {unique(cat$source)}}."))
    }
    cat <- cat[cat$source %in% source, , drop = FALSE]
  }
  words <- unlist(strsplit(tolower(paste(text, collapse = " ")), "\\s+"))
  words <- words[nzchar(words)]
  hay <- tolower(paste(cat$name, cat$code, cat$label, sep = " "))
  hay <- gsub("_", " ", hay, fixed = TRUE)
  keep <- rep(TRUE, nrow(cat))
  score <- integer(nrow(cat))
  # A word has to start a word in the entry: "rent" finds "rents" and
  # "rental" but not "current".
  # Everyday words are also tried as the publishers' terms: "empty" finds
  # "vacant", "homes" finds "dwellings".
  for (w in words) {
    alts <- c(w, find_synonyms[[w]])
    alts <- gsub("_", " ", alts, fixed = TRUE)
    alts <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", alts)
    has <- grepl(paste0("(^|[^a-z0-9])(", paste(alts, collapse = "|"), ")"), hay)
    keep <- keep & has
    if (nchar(w) >= 3L) score <- score + has
  }
  # Nothing has every word: show what has most of them.
  real <- words[nchar(words) >= 3L]
  closest <- !any(keep) && length(real) > 2L && max(score) == length(real) - 1L
  if (closest) {
    keep <- score == max(score)
    cli::cli_inform(c("i" = "Nothing has all of {.val {real}}. These have {max(score)} of the {length(real)} words."))
  }
  out <- cat[keep, , drop = FALSE]
  # The first place to look comes first. For figures by authority that is
  # the Local Authority Housing Statistics; for money it is the joined
  # finance series. Entries with a plain name lead within each.
  # Within a source, a name made of the words typed comes before a match
  # in the description.
  asked <- paste(words, collapse = "_")
  nm <- ifelse(is.na(out$name), "", tolower(out$name))
  in_name <- Reduce(`&`, lapply(words, function(w) grepl(w, nm, fixed = TRUE)), rep(TRUE, nrow(out)))
  # The Regulator's names say "ha" for housing association.
  short <- strsplit(gsub("housing associations?|registered providers?", "ha", paste(words, collapse = " ")), " ")[[1]]
  in_name <- in_name | Reduce(`&`, lapply(short, function(w) grepl(w, nm, fixed = TRUE)), rep(TRUE, nrow(out)))
  rank <- ifelse(nm == asked, 0L, ifelse(in_name, 1L, 2L))
  # A search about housing associations starts with the Regulator's data.
  order_now <- find_order
  if (grepl("housing association|registered provider|(^| )(ha|prp|rsh|regulator)( |$)", paste(words, collapse = " "))) {
    order_now <- c("rsh", setdiff(find_order, "rsh"))
  }
  out$see_also <- find_see_also(out)
  # The measure most people mean comes first, whatever its source: all new
  # affordable homes before the part of them a council reported itself,
  # average rents before rent income. Partial counts come last.
  lead <- paste(out$source, out$name) %in% find_headline
  partial <- !is.na(out$see_also) & grepl("^Counts only homes not reported", out$see_also)
  tier <- ifelse(lead, 0L, ifelse(partial, 2L, 1L))
  out <- out[order(tier, ifelse(lead, rank, 0L), match(out$source, order_now), rank, is.na(out$name)), , drop = FALSE]
  if (!nrow(out)) {
    cli::cli_inform(c(
      "i" = "Nothing matches {.val {paste(words, collapse = ' ')}}.",
      " " = "Try one word, or the publisher's term: {.code sh_find(\"vacant\")}, {.code sh_find(\"waiting\")}, {.code sh_find(\"sales\")}."
    ))
  }
  out$start_year <- suppressWarnings(as.integer(out$start_year))
  out$end_year <- suppressWarnings(as.integer(out$end_year))
  tibble::as_tibble(out)
}

# The headline measure for each subject: the one to reach for first.
find_headline <- c(
  "lahs council_stock", "lahs waiting_list", "lahs rtb_sales", "lahs vacancy_rate",
  "supply affordable_completions", "supply affordable_starts",
  "supply social_rent_completions", "supply social_rent_starts",
  "live_table council_weekly_rent", "live_table housing_association_weekly_rent",
  "live_table housing_association_stock", "live_table dwellings_by_tenure",
  "rsh ha_social_stock", "rsh ha_social_rent_net",
  "sales sales", "sales demolitions",
  "finance hra_repairs", "finance hra_spend", "finance hra_income", "finance hra_rents",
  "finance gf_housing_net", "finance capital_housing", "finance homelessness_net", "finance ta_gross"
)

# The order sources are listed in: first port of call first.
find_order <- c("finance", "lahs", "supply", "rsh", "live_table", "sales", "core", "revenue", "capital")

# When another source is the better choice for a row.
find_see_also <- function(out) {
  note <- rep(NA_character_, nrow(out))
  live <- sh_extdata("live_tables.csv")
  is_live <- out$source == "live_table"
  note[is_live] <- live$lahs[match(sub("^live_table_", "", out$code[is_live]), live$table)]
  code <- ifelse(is.na(out$code), "", tolower(out$code))
  lahs <- out$source == "lahs"
  unreported <- "Counts only homes not reported to Homes England or the Greater London Authority. For all affordable housing supply use sh_supply()."
  note[out$source == "core"] <- "England only. For lettings by authority (councils) search sh_find(\"lettings\", source = \"lahs\")."
  note[out$source == "rsh"] <- "From 31 March 2017. For housing association stock back to 1997 use sh_ha_homes()."
  note[lahs & grepl("^[ij][0-9]", code)] <- unreported
  note[lahs & grepl("^(newbuild|non_new|starts)_", ifelse(is.na(out$name), "", out$name)) & !nzchar(code)] <- unreported
  note[lahs & code == "a1a"] <- "The count by authority. For England's stock by tenure use sh_hbt()."
  note[lahs & code == "cc1a"] <- "The count by authority. A sum of authorities leaves out estimates for missing returns."
  note[lahs & code == "b2aa"] <- "Annual. For quarterly sales and receipts to 2020-21 use sh_rtb_quarterly(); for sales by scheme use sh_sales()."
  note[out$source %in% c("revenue", "capital")] <- "A single line of the return. For headline measures joined across years use sh_housing_finance()."
  note
}

# Everyday words and the terms the publishers use for the same thing.
find_synonyms <- list(
  empty = c("vacant", "void"), empties = c("vacant", "void"), voids = c("vacant", "void"),
  void = "vacant",
  home = "dwelling", homes = c("dwelling", "home"), houses = c("dwelling", "house"),
  properties = "dwelling", property = "dwelling", flats = "flat",
  council = c("local authority", "la "), councils = c("local authority", "council"),
  ha = c("private registered provider", "housing association"),
  association = c("private registered provider", "association"),
  associations = c("private registered provider", "association"),
  rtb = "right to buy", register = c("waiting list", "register"),
  queue = "waiting list", homeless = "homeless", homelessness = "homeless",
  ta = "temporary accommodation", bnb = "bed and breakfast",
  evicted = "eviction", evictions = "eviction",
  lets = "let", lettings = c("let", "lettings"), allocations = c("let", "allocat"),
  built = c("new build", "built"), building = c("new build", "construction"),
  demolished = "demoli", demolitions = "demoli",
  sold = c("sold", "sale"), sales = c("sold", "sale"),
  spending = c("expenditure", "spend"), spend = c("expenditure", "spend"),
  cost = c("expenditure", "cost"), costs = c("expenditure", "cost"),
  debt = c("arrears", "borrowing", "debt"), arrears = "arrears",
  bedroom = c("bedroom", "bed"), bedrooms = c("bedroom", "bed"),
  overcrowded = "overcrowd", overcrowding = "overcrowd",
  repairs = c("repair", "maintenance"), repair = c("repair", "maintenance")
)
