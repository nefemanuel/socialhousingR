#' socialhousingR: access and harmonise official social housing data
#'
#' Every table returned by the package follows the same frame:
#'
#' * `nation`: the UK nation the row belongs to.
#' * `la_code`, `la_name`: 'ONS' nine-character area code and name.
#' * `period_start`, `period_end`, `frequency`: the reporting period as
#'   dates, plus `"annual"`, `"quarterly"` or `"monthly"`. Sources that
#'   publish sub-annual figures are returned at their finest published
#'   frequency; annual sources are never interpolated.
#' * `year`, `year_start`, `year_end`: the financial year the period falls in
#'   (`"2024-25"`, `2024` and `2025`).
#' * `landlord`: whose housing a figure describes. One of
#'   `"local_authority"`, `"housing_association"` (private registered
#'   providers), `"other_provider"`, `"private_sector"`, `"area"`
#'   (everything in the area, whoever owns it) or `"unclassified"`.
#'
#' @keywords internal
#' @importFrom rlang abort arg_match check_installed .data
#' @importFrom stats ave
"_PACKAGE"
