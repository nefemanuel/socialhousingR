#' Small real samples that come with the package
#'
#' The package ships a slice of each main data set for the 14 Inner
#' London boroughs, with every figure exactly as published. They let you
#' try a function, and let the examples on each help page run, without
#' downloading anything. Pass the path to a function's `file` argument.
#'
#' Leave `file` out to work with the full data for England: the package
#' downloads it the first time and keeps a copy.
#'
#' @param name Which sample: `"lahs"`, `"supply"`, `"sales"`, `"rsh"`,
#'   `"core"` or `"boundaries"`. Leave empty to list them.
#'
#' @return The path to the sample file, or with no `name` a tibble
#'   listing the samples, what each holds and the function that reads it.
#' @examples
#' sh_example()
#'
#' # Council homes in Inner London, from the sample
#' stock <- sh_lahs("council_stock", file = sh_example("lahs"))
#' stock[stock$year == 2023, c("la_name", "year_label", "council_stock")]
#' @export
sh_example <- function(name = NULL) {
  all <- tibble::tibble(
    name = c("lahs", "supply", "sales", "rsh", "core", "boundaries"),
    file = c("lahs_inner_london.csv", "supply_inner_london.csv", "sales_inner_london.csv",
             "rsh_inner_london.xlsx", "core_tenancies_sample.ods", "boundaries_inner_london.geojson"),
    holds = c("Local Authority Housing Statistics: 35 variables, 1978-79 onwards, Inner London",
              "Affordable housing supply, 2010-11 onwards, Inner London",
              "Social housing sales and demolitions, Inner London",
              "Regulator of Social Housing data, 2017 onwards: England, London and Inner London",
              "CORE new lettings: three England summary tables",
              "Boundaries of the 14 Inner London boroughs"),
    read_with = c("sh_lahs()", "sh_supply()", "sh_sales()", "sh_rsh()", "sh_core()", "sh_map()")
  )
  if (is.null(name)) return(all)
  if (!is.character(name) || length(name) != 1L || !name %in% all$name) {
    cli::cli_abort(c(
      "{.arg name} must be one of {.val {all$name}}.",
      "i" = "{.code sh_example()} lists what each sample holds."
    ), class = "socialhousingR_bad_argument")
  }
  system.file("extdata", "samples", all$file[all$name == name], package = "socialhousingR", mustWork = TRUE)
}
