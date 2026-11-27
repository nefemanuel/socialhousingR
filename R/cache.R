#' Inspect or clear the download cache
#'
#' Downloaded files are kept in a per-user cache directory given by
#' [tools::R_user_dir()]. Set `options(socialhousingR.cache_dir = "path")`
#' to use a different location.
#'
#' @return `sh_cache_dir()` returns the cache path. `sh_cache_info()`
#'   returns a tibble of cached files. `sh_cache_clear()` deletes them and
#'   returns the number of files removed, invisibly.
#' @examples
#' sh_cache_dir()
#' sh_cache_info()
#' @export
sh_cache_dir <- function() {
  getOption("socialhousingR.cache_dir",
            tools::R_user_dir("socialhousingR", "cache"))
}

#' @rdname sh_cache_dir
#' @export
sh_cache_info <- function() {
  dir <- sh_cache_dir()
  files <- if (dir.exists(dir)) list.files(dir, full.names = TRUE) else character()
  info <- file.info(files)
  tibble::tibble(
    file = basename(files),
    size_mb = round(info$size / 1024^2, 2),
    modified = info$mtime
  )
}

#' @rdname sh_cache_dir
#' @export
sh_cache_clear <- function() {
  dir <- sh_cache_dir()
  files <- if (dir.exists(dir)) list.files(dir, full.names = TRUE) else character()
  n <- sum(file.remove(files))
  cli::cli_inform("Removed {n} cached file{?s}.")
  invisible(n)
}

# Download one source file into the cache and return its path and URL.
sh_fetch <- function(id, refresh = FALSE) {
  src <- sh_extdata("sources.csv")
  row <- src[src$id == id, , drop = FALSE]
  if (nrow(row) != 1L) abort(paste0("Unknown source id: ", id))

  dir <- sh_cache_dir()
  ext <- tools::file_ext(row$fallback_url)
  dest <- file.path(dir, paste0(id, ".", ext))
  meta <- file.path(dir, paste0(id, ".url"))

  if (file.exists(dest) && !refresh) {
    url <- if (file.exists(meta)) readLines(meta, warn = FALSE)[1] else row$fallback_url
    return(list(path = dest, url = url, retrieved = as.Date(file.info(dest)$mtime)))
  }

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  url <- govuk_resolve(row$release_page, row$file_pattern)
  if (is.null(url)) url <- row$fallback_url

  cli::cli_inform("Downloading {.val {row$title}} from GOV.UK.")
  tmp <- tempfile(fileext = paste0(".", ext))
  ok <- tryCatch({
    httr2::req_perform(
      httr2::req_retry(
        httr2::req_user_agent(httr2::request(url), sh_user_agent()),
        max_tries = 3
      ),
      path = tmp
    )
    TRUE
  }, error = function(e) e)

  if (!isTRUE(ok)) {
    cli::cli_abort(c(
      "Could not download {.val {row$title}}.",
      "i" = "Tried {.url {url}}.",
      "i" = "Check your connection, or download the file from {.url {row$release_page}} and pass it with {.arg file}.",
      "x" = conditionMessage(ok)
    ), class = "socialhousingR_network_error")
  }

  file.copy(tmp, dest, overwrite = TRUE)
  writeLines(url, meta)
  list(path = dest, url = url, retrieved = Sys.Date())
}

sh_user_agent <- function() {
  paste0("socialhousingR R package/", utils::packageVersion("socialhousingR"))
}
