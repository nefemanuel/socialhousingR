# GOV.UK replaces an attachment's URL whenever the file is revised, and
# some statistics move to a new page every year. Two things stay put: the
# page a file is released on, or failing that the collection that lists
# each year's page. So the package asks the GOV.UK Content API for those
# and picks out the current link. Everything here returns NULL if it
# fails, and the caller falls back to the last link known to work.

govuk_get <- function(page, timeout = 30) {
  if (is.null(page) || is.na(page) || !nzchar(page)) return(NULL)
  api <- sub("^https://www\\.gov\\.uk/", "https://www.gov.uk/api/content/", page)
  tryCatch(
    httr2::resp_body_string(httr2::req_perform(
      httr2::req_timeout(httr2::req_user_agent(httr2::request(api), sh_user_agent()), timeout)
    )),
    error = function(e) NULL
  )
}

# The attachment on `page` whose file name matches `pattern`.
govuk_resolve <- function(page, pattern, timeout = 30) {
  if (is.null(pattern) || is.na(pattern) || !nzchar(pattern)) return(NULL)
  txt <- govuk_get(page, timeout)
  if (is.null(txt)) return(NULL)
  govuk_find_asset(txt, pattern)
}

govuk_find_asset <- function(txt, pattern) {
  txt <- gsub("\\/", "/", txt, fixed = TRUE)
  rx <- "https://assets\\.publishing\\.service\\.gov\\.uk/[A-Za-z0-9_./%-]+"
  links <- unique(regmatches(txt, gregexpr(rx, txt))[[1]])
  hit <- links[grepl(pattern, basename(links))]
  if (length(hit) == 0L) NULL else hit[[1]]
}

# The pages a collection lists whose path matches `page_pattern`, newest
# first. "Newest" is read from the last year in the path, which is how
# these annual pages are named.
govuk_find_pages <- function(txt, page_pattern) {
  txt <- gsub("\\/", "/", txt, fixed = TRUE)
  paths <- unique(regmatches(txt, gregexpr("/government/[a-z-]+/[a-z0-9-]+", txt))[[1]])
  paths <- paths[grepl(page_pattern, paths)]
  if (!length(paths)) return(character())
  yr <- vapply(regmatches(paths, gregexpr("[0-9]{4}", paths)), function(y) {
    if (length(y)) max(as.integer(y)) else 0L
  }, integer(1))
  paste0("https://www.gov.uk", paths[order(-yr)])
}

# The newest file for a source: looks through the collection for the
# latest year's page that holds a matching file, then the page stored in
# the registry. Returns list(url, page) or NULL.
govuk_latest <- function(row, timeout = 30) {
  pages <- character()
  if (!is.null(row$collection_page) && !is.na(row$collection_page) && nzchar(row$collection_page)) {
    txt <- govuk_get(row$collection_page, timeout)
    if (!is.null(txt)) pages <- utils::head(govuk_find_pages(txt, row$page_pattern), 3)
  }
  for (page in unique(c(pages, row$release_page))) {
    url <- govuk_resolve(page, row$file_pattern, timeout)
    if (!is.null(url)) return(list(url = url, page = page))
  }
  NULL
}
