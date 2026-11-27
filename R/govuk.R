# GOV.UK replaces an attachment's URL whenever the file is revised. The
# release page is stable, so ask the GOV.UK Content API for that page and
# pick out the current attachment link. Returns NULL if anything fails, in
# which case the caller falls back to the last known URL.
govuk_resolve <- function(page, pattern) {
  if (is.na(page) || is.na(pattern)) return(NULL)
  api <- sub("^https://www\\.gov\\.uk/", "https://www.gov.uk/api/content/", page)
  txt <- tryCatch(
    httr2::resp_body_string(httr2::req_perform(
      httr2::req_timeout(
        httr2::req_user_agent(httr2::request(api), sh_user_agent()), 30
      )
    )),
    error = function(e) NULL
  )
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
