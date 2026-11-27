# socialhousingR

Access and harmonise official statistics on social housing in England, in R.

> **Still being developed.** This is a development version (0.0.0.9000). It
> has not been released, function names and outputs may change without
> notice, and results should be checked against the published sources
> before they are relied on.

## What it does

The package downloads open data published by the Ministry of Housing,
Communities and Local Government and returns it in one layout: one row per
local authority per period, with ONS area codes, the financial year, the
reporting period and a column saying whose housing a figure describes.

| Source | Function | Coverage |
|---|---|---|
| Local Authority Housing Statistics (LAHS) | `sh_lahs()` | 1978-79 onwards |
| Revenue outturn, housing (RO4) | `sh_revenue()`, `sh_ro4_annual()` | 2008-09 onwards |
| Capital outturn | `sh_capital()`, `sh_cor_annual()` | 2000-01 onwards |
| Joined housing finance series | `sh_housing_finance()` | 2000-01 onwards, by measure |
| Housing live tables 115, 116, 600, 691, 692, 702, 704 | `sh_live_table()` | varies by table |
| Social housing sales and demolitions | `sh_sales()` | 1980-81 onwards |

Shortcuts by topic: `sh_stock()`, `sh_rents()` and `sh_waiting_lists()`.

Nothing needs downloading by hand. The first time a function is called it
finds the current file on GOV.UK, downloads it and keeps a copy on your
computer; later calls read the copy. `refresh = TRUE` fetches it again.

Helpers: `sh_find()` searches every source for a measure, `sh_deflate()`
puts money in real terms with the HM Treasury GDP deflator,
`sh_per_person()` divides by a population you supply, `sh_compare()` lays
out one measure for chosen authorities, `sh_define()` gives the statutory
basis of common terms, and `sh_cite()` gives the citation for a table.

## Installation

```r
# install.packages("remotes")
remotes::install_github("nefemanuel/socialhousingR")
```

The repository is private while the package is being developed, so this
needs access to it.

## Examples

```r
library(socialhousingR)

# What is it called?
sh_find("waiting list")

# Council homes and waiting lists for every authority and year
sh_lahs(c("a1a", "cc1a"))

# Housing Revenue Account repairs spending in 2024-25 prices
repairs <- sh_housing_finance("hra_repairs")
sh_deflate(repairs, base_year = 2024)

# Right to Buy sales by quarter
sh_live_table(691, years = 2012:2015)

# The same figures on today's local authority boundaries
sh_stock(geography = "current")
```

### Plots and maps

`sh_plot()` and `sh_map()` return ordinary `ggplot` objects, so anything
from ggplot2 can be added to them. Both take `la` and `region`.

```r
library(ggplot2)

# Right to Buy sales in two boroughs, 2000-01 to 2010-11
sales <- sh_sales("local_authority", "sale")
rtb <- subset(sales, disposal_scheme == "Right to Buy")
sh_plot(rtb, la = c("Hackney", "Islington"), years = 2000:2010) +
  labs(title = "Right to Buy sales", y = "Homes sold")

# Council homes across the South East
stock <- sh_stock("local_authority", geography = "current")
sh_map(stock, year = 2023, region = "South East")

# Your own shapes instead of the downloaded ones
sh_map(stock, year = 2023, boundaries = "my_boundaries.shp")
```

`sh_areas()` does the same filtering on its own, and `sh_regions()` lists
the regions. Maps need the sf package and plots need ggplot2. Boundaries
come from the Office for National Statistics and are downloaded once.

Every reader takes `file =` so that it can be run on a copy you have
already downloaded.

## What has been checked

The readers have been run against the real published files and reproduce
published totals, including the LAHS open data (June 2026 release), the
revenue outturn multi-year file, the capital outturn time series, every
annual RO4 workbook from 2008-09 to 2016-17, and the COR workbooks from
2000-01 to 2017-18. Council stock in LAHS and live table 116 agree for
every authority and year the two share.

To repeat the checks, put the real files in `tests/testthat/fixtures/`
(they are kept out of the built package and out of git) and run the tests.

## Known limits

- England only.
- Regulator of Social Housing returns and CORE lettings are not yet covered.
- Housing Revenue Account lines start in 2012-13, when they joined RO4.
  Revenue outturn before 2008-09 is not included.
- Finance figures before 2017-18 (revenue) and 2018-19 (capital) come
  from the annual RO4, RS and COR workbooks. The headline measures were
  read from them once and ship with the package; each row names its
  workbook in `source_file`, and `sh_finance_workbooks()` gives the link
  and GOV.UK page for every one. `sh_finance_workbooks(download = TRUE)`
  fetches the workbooks themselves.
- Population estimates are not shipped; `sh_per_person()` needs you to
  supply them.
- With `geography = "current"`, a total for a merged authority is `NA`
  when any of the former authorities has no figure for the period.
- About one sale in ten in the sales data is not assigned to a local
  authority by the publisher.

## Funding

Economic and Social Research Council, grant ES/P000649/1.

## Licence

MIT.
