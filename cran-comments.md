## Submission

This is a new submission.

## Test environments

* GitHub Actions: Windows Server (R release), Ubuntu (R devel and R release), macOS (R release)
* win-builder: R devel and R release
* Local: Ubuntu 24.04, R 4.3.3

## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility: NOTE. New submission.

## Notes for the reviewer

* The package reads statistics published on GOV.UK. Nothing is downloaded
  in the examples, tests or vignettes: they read small samples of each
  file shipped in `inst/extdata/samples`, switched on with
  `options(socialhousingR.use_samples = TRUE)`. Examples that need the
  full published files are wrapped in `@examplesIf interactive()`.
* Downloaded files are kept in `tools::R_user_dir("socialhousingR", "cache")`
  and only when the user asks for a table. `sh_cache_clear()` removes them
  and the folder can be moved with an option.
* When a file cannot be reached the functions stop with a message that
  names the page to check. No example, test or vignette uses the internet,
  so this cannot fail a check.
* `sh_load()` puts tables into an environment under plain names. It does
  so only when the user calls it and names the tables, and the `envir`
  argument says where. Its default is the calling environment, as with
  `data()`.
