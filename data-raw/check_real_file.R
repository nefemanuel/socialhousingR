# Run this on a machine with internet access to check the package against
# the live LAHS file. Expected values are for the file updated 25 June 2026.
library(socialhousingR)
x <- sh_lahs(c("a1a", "cc1a"))
stopifnot(
  nrow(x) == 16075,
  length(unique(x$la_code)) == 376,
  sum(x$cc1a[x$year_start == 2024]) == 1340527,   # households on housing registers
  sum(x$a1a[x$year_start == 2024]) == 1573536     # local authority owned dwellings
)
y <- sh_lahs(c("a1a", "cc1a"), geography = "current")
stopifnot(length(unique(y$la_code)) == 296,
          sum(y$cc1a[y$year_start == 2024]) == 1340527)
cumb <- y[y$la_code == "E06000063" & y$year_start == 2021, ]
stopifnot(cumb$a1a == 20, cumb$cc1a == 11795)
d <- sh_dictionary()
stopifnot(nrow(d) == 605)
message("All checks passed.")
