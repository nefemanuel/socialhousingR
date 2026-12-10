# Say which version is loaded and when it was released, so results can
# be tied to a release.
.onAttach <- function(libname, pkgname) {
  packageStartupMessage(attach_message(pkgname))
}

attach_message <- function(pkgname = "socialhousingR") {
  d <- utils::packageDescription(pkgname, fields = c("Version", "Date"))
  when <- suppressWarnings(as.Date(d$Date))
  released <- if (length(when) == 1L && !is.na(when)) {
    paste0(", released ", as.integer(format(when, "%d")), " ", month.name[as.integer(format(when, "%m"))], " ", format(when, "%Y"))
  } else ""
  paste0("socialhousingR ", d$Version, released)
}
