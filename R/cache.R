#' Where downloaded files are kept
#'
#' Downloaded files are kept in a per-user cache directory given by
#' [tools::R_user_dir()]. Set `options(socialhousingR.cache_dir = "path")`
#' to use a different location.
#'
#' @return The path of the cache directory.
#' @seealso [sh_cache_info()] to list what is there, [sh_cache_clear()]
#'   to delete it.
#' @examples
#' sh_cache_dir()
#' @export
sh_cache_dir <- function() {
  getOption("socialhousingR.cache_dir",
            tools::R_user_dir("socialhousingR", "cache"))
}

#' List the files you have downloaded
#'
#' One row for each file the package has put in the download cache, with
#' its size and when it was fetched. Other files in the same folder are
#' not listed.
#'
#' @return A tibble with the `file` name, its `size_mb` and when it was
#'   `modified`.
#' @seealso [sh_cache_dir()], [sh_cache_clear()], and [sh_update()] to
#'   check for newer releases.
#' @examples
#' sh_cache_info()
#' @export
sh_cache_info <- function() {
  dir <- sh_cache_dir()
  files <- cache_own_files(dir)
  info <- file.info(files)
  tibble::tibble(
    file = substring(files, nchar(dir) + 2L),
    size_mb = round(info$size / 1024^2, 2),
    modified = info$mtime
  )
}

#' Delete the downloaded files
#'
#' Deletes the files this package downloaded, and nothing else. Each data
#' set is fetched again the next time it is asked for. If
#' `options(socialhousingR.cache_dir = )` points at a folder that also
#' holds your own files, those are left alone.
#'
#' @param ask `TRUE` asks before deleting, saying how many files and how
#'   much space. The default asks when R is being used interactively.
#' @return The number of files removed, invisibly.
#' @seealso [sh_cache_dir()], [sh_cache_info()]
#' @examplesIf interactive()
#' sh_cache_clear()
#' @export
sh_cache_clear <- function(ask = interactive()) {
  check_flag(ask, "ask")
  dir <- sh_cache_dir()
  files <- cache_own_files(dir)
  if (!length(files)) {
    cli::cli_inform("No downloaded files to remove from {.path {dir}}.")
    return(invisible(0L))
  }
  if (ask) {
    mb <- round(sum(file.info(files)$size, na.rm = TRUE) / 1024^2)
    go <- utils::askYesNo(paste0("Delete ", length(files), " downloaded file", if (length(files) > 1) "s",
                                 " (", mb, " MB) from ", dir, "?"), default = FALSE)
    if (!isTRUE(go)) {
      cli::cli_inform("Nothing was deleted.")
      return(invisible(0L))
    }
  }
  n <- sum(file.remove(files))
  # The folder of annual workbooks goes too, once it is empty.
  books <- file.path(dir, "finance_workbooks")
  if (dir.exists(books) && !length(list.files(books, all.files = TRUE, no.. = TRUE))) unlink(books, recursive = TRUE)
  cli::cli_inform("Removed {n} downloaded file{?s}.")
  invisible(n)
}

# The files in the cache folder that this package wrote: one data file
# for each source (and for each year of a source published a year at a
# time), the notes kept beside it, the list of sources, the map
# boundaries and the annual finance workbooks. Anything else in the
# folder belongs to the user and is never listed or deleted.
cache_own_files <- function(dir = sh_cache_dir()) {
  if (!dir.exists(dir)) return(character())
  ids <- c(sh_extdata("sources.csv")$id, "live_table_116", "live_table_600")
  own <- paste0(
    "^((", paste(ids, collapse = "|"), ")(_[0-9]{4})?\\.(csv|xlsx|xls|ods|zip|url|checked)",
    "|registry_sources\\.(csv|tried)",
    "|boundaries_[a-z_]+\\.geojson",
    "|lahs_dictionary\\.rds)$"
  )
  top <- list.files(dir, full.names = FALSE)
  top <- top[grepl(own, top) & !dir.exists(file.path(dir, top))]
  reg <- sh_extdata("finance_workbooks.csv")
  book_names <- unique(c(reg$file, reg$archive))
  book_names <- book_names[!is.na(book_names) & nzchar(book_names)]
  books <- list.files(file.path(dir, "finance_workbooks"), full.names = FALSE)
  books <- books[books %in% book_names]
  c(file.path(dir, top), if (length(books)) file.path(dir, "finance_workbooks", books))
}

# The list of sources: the copy that came with the package, with links
# brought up to date from the copy on GitHub when that can be reached.
# The GitHub copy is fetched at most once a week, only when a download is
# about to happen, and only links to GOV.UK are accepted from it.
sh_registry <- function() {
  bundled <- sh_extdata("sources.csv")
  where <- getOption("socialhousingR.registry",
                     "https://raw.githubusercontent.com/nefemanuel/socialhousingR/main/inst/extdata/sources.csv")
  if (isFALSE(where) || is.null(where) || !nzchar(where)) return(bundled)
  dir <- sh_cache_dir()
  kept <- file.path(dir, "registry_sources.csv")
  tried <- file.path(dir, "registry_sources.tried")
  age <- function(f) if (file.exists(f)) as.numeric(difftime(Sys.time(), file.info(f)$mtime, units = "days")) else Inf
  if (age(kept) > 7 && age(tried) > 1) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    writeLines(as.character(Sys.time()), tried)
    tmp <- tempfile(fileext = ".csv")
    ok <- tryCatch({
      httr2::req_perform(httr2::req_timeout(
        httr2::req_user_agent(httr2::request(where), sh_user_agent()), 5), path = tmp)
      TRUE
    }, error = function(e) FALSE)
    if (ok && registry_ok(tmp)) file.copy(tmp, kept, overwrite = TRUE)
  }
  if (!file.exists(kept)) return(bundled)
  remote <- tryCatch(utils::read.csv(kept, colClasses = "character", na.strings = "",
                                     encoding = "UTF-8", check.names = FALSE),
                     error = function(e) NULL)
  if (is.null(remote)) return(bundled)
  cols <- intersect(c("release_page", "collection_page", "page_pattern", "file_pattern",
                      "fallback_url", "coverage", "title"), intersect(names(bundled), names(remote)))
  m <- match(bundled$id, remote$id)
  for (col in cols) {
    new <- remote[[col]][m]
    use <- !is.na(m) & !is.na(new) & nzchar(new)
    bundled[[col]][use] <- new[use]
  }
  bundled
}

# A registry file is only used if it has the right columns and every
# link in it points at GOV.UK.
registry_ok <- function(path) {
  x <- tryCatch(utils::read.csv(path, colClasses = "character", na.strings = "",
                                encoding = "UTF-8", check.names = FALSE),
                error = function(e) NULL)
  if (is.null(x) || !all(c("id", "release_page", "file_pattern", "fallback_url") %in% names(x))) return(FALSE)
  links <- unlist(x[intersect(c("release_page", "collection_page", "fallback_url"), names(x))])
  links <- links[!is.na(links) & nzchar(links)]
  all(grepl("^https://(www\\.gov\\.uk|assets\\.publishing\\.service\\.gov\\.uk)/", links))
}

# The small real files that come with the package, by source id.
sample_for <- function(id) {
  file <- c(lahs = "lahs_london.csv", supply = "supply_inner_london.csv",
            sales = "sales_inner_london.csv", rsh = "rsh_inner_london.xlsx",
            core_tenancies = "core_tenancies_sample.ods")[id]
  if (is.na(file)) return(NULL)
  system.file("extdata", "samples", file, package = "socialhousingR", mustWork = TRUE)
}

# Is a downloaded file the kind of file it should be? A sign-in page from
# public Wi-Fi or an error page saved under a data file's name would
# otherwise sit in the cache and make every later call fail. Workbooks
# are checked by their first bytes, a CSV by its header row.
download_looks_right <- function(path, ext) {
  if (!file.exists(path) || isTRUE(file.size(path) < 20)) return(FALSE)
  ext <- tolower(ext)
  bytes <- readBin(path, "raw", n = 8L)
  if (ext %in% c("xlsx", "ods", "zip")) return(identical(bytes[1:4], as.raw(c(0x50, 0x4b, 0x03, 0x04))))
  if (ext == "xls") return(identical(bytes[1:4], as.raw(c(0xd0, 0xcf, 0x11, 0xe0))))
  head <- tryCatch(suppressWarnings(readLines(path, n = 5L, warn = FALSE, encoding = "UTF-8")),
                   error = function(e) character())
  head <- head[nzchar(trimws(head))]
  if (!length(head)) return(FALSE)
  first <- sub("^\ufeff", "", trimws(head[1]))
  if (grepl("^<", first) || any(grepl("<html|<!doctype", tolower(head)))) return(FALSE)
  if (ext == "csv") return(grepl(",", first, fixed = TRUE))
  TRUE
}

# Stop when a download is not a data file, saying what it probably is.
check_download <- function(path, ext, title, url, page = NULL, call = rlang::caller_env()) {
  if (download_looks_right(path, ext)) return(invisible(TRUE))
  cli::cli_abort(c(
    "The download of {.val {title}} is not a {.val {ext}} file, so it was not kept.",
    "i" = "This usually means a sign-in page (public Wi-Fi) or an error page came back instead of the data.",
    "i" = "Tried {.url {url}}.",
    "i" = if (!is.null(page) && !is.na(page)) "Try again, or download the file from {.url {page}} and pass it with {.arg file}." else "Try again in a moment."
  ), class = "socialhousingR_network_error", call = call)
}

# Download one source file into the cache and return its path and URL.
sh_fetch <- function(id, refresh = FALSE) {
  # With options(socialhousingR.use_samples = TRUE) the readers use the
  # samples that come with the package, so that the package's own
  # examples and article can run where there is no internet.
  if (isTRUE(getOption("socialhousingR.use_samples", FALSE))) {
    path <- sample_for(id)
    if (is.null(path)) {
      cli::cli_abort(c(
        "There is no bundled sample for {.val {id}}.",
        "i" = "Turn samples off with {.code options(socialhousingR.use_samples = FALSE)}."
      ), class = "socialhousingR_no_data")
    }
    return(list(path = path, url = NA_character_, retrieved = as.Date(file.info(path)$mtime)))
  }

  dir <- sh_cache_dir()
  bundled <- sh_extdata("sources.csv")
  if (!id %in% bundled$id) abort(paste0("Unknown source id: ", id))
  ext <- tools::file_ext(bundled$fallback_url[bundled$id == id])
  dest <- file.path(dir, paste0(id, ".", ext))
  meta <- file.path(dir, paste0(id, ".url"))

  if (file.exists(dest) && !refresh) {
    url <- if (file.exists(meta)) readLines(meta, warn = FALSE)[1] else bundled$fallback_url[bundled$id == id]
    newer_notice(id, dest, url)
    return(list(path = dest, url = url, retrieved = as.Date(file.info(dest)$mtime)))
  }

  src <- sh_registry()
  row <- src[src$id == id, , drop = FALSE]
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  latest <- govuk_latest(row)
  url <- if (is.null(latest)) row$fallback_url else latest$url

  cli::cli_inform("Downloading {.val {row$title}} from GOV.UK.")
  tmp <- tempfile(fileext = paste0(".", ext))
  get <- function(u) tryCatch({
    httr2::req_perform(
      httr2::req_retry(httr2::req_user_agent(httr2::request(u), sh_user_agent()), max_tries = 3),
      path = tmp
    )
    TRUE
  }, error = function(e) e)
  ok <- get(url)
  # A link found on the page that fails: try the last one known to work.
  if (!isTRUE(ok) && !identical(url, row$fallback_url)) {
    url <- row$fallback_url
    ok <- get(url)
  }

  if (!isTRUE(ok)) {
    cli::cli_abort(c(
      "Could not download {.val {row$title}}.",
      "i" = "Tried {.url {url}}.",
      "i" = "Check your connection, or download the file from {.url {row$release_page}} and pass it with {.arg file}.",
      "x" = conditionMessage(ok)
    ), class = "socialhousingR_network_error")
  }

  check_download(tmp, ext, row$title, url, row$release_page)
  file.copy(tmp, dest, overwrite = TRUE)
  writeLines(url, meta)
  writeLines(as.character(Sys.time()), file.path(dir, paste0(id, ".checked")))
  list(path = dest, url = url, retrieved = Sys.Date())
}

# The file for one year of a source that publishes a page a year. `march`
# is the year the reporting period ends in (2024 for 2023 to 2024).
sh_fetch_year <- function(id, march, refresh = FALSE) {
  src <- sh_registry()
  row <- src[src$id == id, , drop = FALSE]
  ext <- tools::file_ext(row$fallback_url)
  dir <- sh_cache_dir()
  dest <- file.path(dir, paste0(id, "_", march, ".", ext))
  meta <- file.path(dir, paste0(id, "_", march, ".url"))
  if (file.exists(dest) && !refresh) {
    url <- if (file.exists(meta)) readLines(meta, warn = FALSE)[1] else NA_character_
    return(list(path = dest, url = url, retrieved = as.Date(file.info(dest)$mtime)))
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  txt <- govuk_get(row$collection_page)
  pages <- if (is.null(txt)) character() else govuk_find_pages(txt, row$page_pattern)
  page <- pages[grepl(paste0("-", march, "$"), pages)]
  url <- if (length(page)) govuk_resolve(page[1], row$file_pattern) else NULL
  if (is.null(url)) {
    cli::cli_abort(c(
      "Could not find {.val {row$title}} for the year to March {march}.",
      "i" = if (is.null(txt)) "GOV.UK could not be reached. Check your connection." else
        "The years published are listed at {.url {row$collection_page}}."
    ), class = "socialhousingR_network_error")
  }
  cli::cli_inform("Downloading {.val {row$title}} for the year to March {march} from GOV.UK.")
  tmp <- tempfile(fileext = paste0(".", ext))
  ok <- tryCatch({
    httr2::req_perform(
      httr2::req_retry(httr2::req_user_agent(httr2::request(url), sh_user_agent()), max_tries = 3),
      path = tmp
    )
    TRUE
  }, error = function(e) e)
  if (!isTRUE(ok)) {
    cli::cli_abort(c(
      "Could not download {.val {row$title}} for the year to March {march}.",
      "i" = "Tried {.url {url}}.",
      "x" = conditionMessage(ok)
    ), class = "socialhousingR_network_error")
  }
  check_download(tmp, ext, row$title, url, row$collection_page)
  file.copy(tmp, dest, overwrite = TRUE)
  writeLines(url, meta)
  list(path = dest, url = url, retrieved = Sys.Date())
}

# Once a cached file is a month old, look (at most once a week, and only
# briefly) for a newer release, and say so if there is one. Nothing is
# replaced without being asked: a figure should not change under a user
# between one run and the next.
newer_notice <- function(id, dest, url) {
  days <- getOption("socialhousingR.check_days", 30)
  if (isFALSE(days) || is.null(days) || !is.finite(days)) return(invisible(FALSE))
  age <- function(f) if (file.exists(f)) as.numeric(difftime(Sys.time(), file.info(f)$mtime, units = "days")) else Inf
  checked <- file.path(dirname(dest), paste0(id, ".checked"))
  if (age(dest) < days || age(checked) < 7) return(invisible(FALSE))
  writeLines(as.character(Sys.time()), checked)
  src <- tryCatch(sh_registry(), error = function(e) NULL)
  if (is.null(src)) return(invisible(FALSE))
  row <- src[src$id == id, , drop = FALSE]
  latest <- tryCatch(govuk_latest(row, timeout = 6), error = function(e) NULL)
  if (is.null(latest) || identical(latest$url, url)) return(invisible(FALSE))
  cli::cli_inform(c(
    "i" = "A newer file has been published for {.val {row$title}}.",
    " " = "Yours was downloaded on {format(as.Date(file.info(dest)$mtime), '%e %B %Y')}. {.code sh_update()} fetches the new one."
  ))
  invisible(TRUE)
}

#' Check for newer releases and fetch them
#'
#' The package keeps a copy of each file it downloads and goes on using
#' it, so that your figures do not change from one day to the next. The
#' publishers release new files through the year. `sh_update()` looks at
#' every file you have, finds out whether a newer one has been published,
#' and downloads those that have changed.
#'
#' @section How the package keeps up:
#' * Each source has a page on GOV.UK that stays put, or a collection
#'   that lists each year's page. The link to the current file is read
#'   from there at the moment of download, so a new year's release is
#'   found without a new version of the package.
#' * The list of pages is also kept on the package's GitHub repository
#'   and read from there about once a week, so a page that moves can be
#'   corrected for everyone at once. Turn this off with
#'   `options(socialhousingR.registry = FALSE)`.
#' * When a file you hold is more than a month old, the package checks
#'   (at most once a week) whether a newer one exists and says so. Set
#'   the number of days with `options(socialhousingR.check_days = 90)`,
#'   or `FALSE` to turn the check off.
#'
#' A new release can change the layout of a file as well as its figures.
#' If a reader then stops with a message about the layout, pass the older
#' file with `file`, and report it.
#'
#' @param download `TRUE` (the default) downloads the files that have
#'   changed. `FALSE` only reports.
#'
#' @return A tibble with one row per file you hold: the source `id`, its
#'   `title`, when your copy was `downloaded`, and its `status`
#'   (`"up to date"`, `"updated"`, `"newer file available"` or
#'   `"could not check"`), invisibly when files were downloaded.
#' @seealso [sh_cache_info()] for what is held, [sh_sources()] for the
#'   pages each source comes from.
#' @examplesIf interactive()
#' # Is anything I hold out of date?
#' sh_update(download = FALSE)
#'
#' # Fetch whatever has changed
#' sh_update()
#' @export
sh_update <- function(download = TRUE) {
  check_flag(download, "download")
  dir <- sh_cache_dir()
  src <- sh_registry()
  dests <- file.path(dir, paste0(src$id, ".", tools::file_ext(src$fallback_url)))
  held <- src[!is.na(src$fallback_url) & file.exists(dests), , drop = FALSE]
  if (!nrow(held)) {
    cli::cli_inform("Nothing has been downloaded yet.")
    return(invisible(tibble::tibble(id = character(), title = character(),
                                    downloaded = as.Date(character()), status = character())))
  }
  status <- character(nrow(held)); when <- as.Date(rep(NA, nrow(held)))
  for (i in seq_len(nrow(held))) {
    id <- held$id[i]
    dest <- file.path(dir, paste0(id, ".", tools::file_ext(held$fallback_url[i])))
    meta <- file.path(dir, paste0(id, ".url"))
    when[i] <- as.Date(file.info(dest)$mtime)
    have <- if (file.exists(meta)) readLines(meta, warn = FALSE)[1] else NA_character_
    latest <- govuk_latest(held[i, , drop = FALSE], timeout = 15)
    if (is.null(latest)) { status[i] <- "could not check"; next }
    writeLines(as.character(Sys.time()), file.path(dir, paste0(id, ".checked")))
    if (identical(latest$url, have)) { status[i] <- "up to date"; next }
    if (!download) { status[i] <- "newer file available"; next }
    got <- tryCatch(sh_fetch(id, refresh = TRUE), error = function(e) NULL)
    status[i] <- if (is.null(got)) "could not check" else "updated"
    if (!is.null(got)) when[i] <- Sys.Date()
  }
  out <- tibble::tibble(id = held$id, title = held$title, downloaded = when, status = status)
  n_new <- sum(status %in% c("updated", "newer file available"))
  cli::cli_inform(c("i" = "{nrow(out)} file{?s} checked: {n_new} {if (download) 'updated' else 'with a newer release'}, {sum(status == 'up to date')} up to date, {sum(status == 'could not check')} could not be checked."))
  if (download) invisible(out) else out
}

sh_user_agent <- function() {
  paste0("socialhousingR R package/", utils::packageVersion("socialhousingR"))
}
