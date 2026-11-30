# socialhousingR

Access and harmonise official statistics on social housing in England, in R.

> **Still being developed.** This is a development version (0.0.0.9000). It
> has not been released, function names and outputs may change without
> notice, and results should be checked against the published sources
> before they are relied on.

## What it does

The package downloads open data published by the Ministry of Housing,
Communities and Local Government and the Regulator of Social Housing and
returns it in one layout: one row per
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
| Affordable housing supply (completions and starts) | `sh_supply()` | 1991-92 onwards |
| Regulator of Social Housing: housing association stock, rents, sales and empty homes by area | `sh_rsh()` | 31 March 2017 onwards |
| CORE new lettings, England summary tables | `sh_core()` | 1995-96 onwards, by table |

Shortcuts by topic: `sh_stock()`, `sh_rents()` and `sh_waiting_lists()`.

Nothing needs downloading by hand. The first time a function is called it
finds the current file on GOV.UK, downloads it and keeps a copy on your
computer; later calls read the copy. `refresh = TRUE` fetches it again.

Helpers: `sh_find()` searches every source for a measure, `sh_deflate()`
puts money in real terms with the HM Treasury GDP deflator,
`sh_per_person()` divides by a population you supply, `sh_compare()` lays
out one measure for chosen authorities, `sh_define()` gives the statutory
basis of common terms, `sh_aggregates()` lists the totals and rates the
package works out, and `sh_cite()` gives the citation for a table.

## Which source to use

Start with the Local Authority Housing Statistics (LAHS). It is one
file holding what every council reports about its own housing. The
core series (stock, empty homes, sales, waiting lists) run by authority
from between 1978-79 and 1986-87 to the latest year, and no other source
here covers as much for as long. `sh_find()` lists it first.

| You want | Start with | Use something else when |
|---|---|---|
| Council stock, empty homes, waiting lists, lettings, evictions, sales, by authority | `sh_lahs()` | You need an England or regional total: use the live table (`sh_stock()`, `sh_waiting_lists()`). The publisher's totals include estimates for missing returns; adding up authorities does not. |
| Right to Buy sales | `sh_lahs("rtb_sales")`, annual from 1980-81 | You need quarters (`sh_live_table(691)`, to 2020-21) or sales by scheme (`sh_sales()`). |
| Spending, income and capital | `sh_housing_finance()` | You need a single line of the return: `sh_revenue()`, `sh_capital()`. LAHS has rent roll and arrears but little else on money. |
| Average rents | `sh_rents()` | LAHS open data does not hold average weekly rents. |
| Housing association stock, rents, sales and empty homes | `sh_rsh()`, by area from 31 March 2017 | You need stock before 2017: `sh_stock("housing_association")` goes back to 1997. LAHS does not cover housing associations. |
| New affordable homes | `sh_supply()`, by area from 1991-92 | LAHS sections I and J count only homes not reported to Homes England or the GLA. |
| Who new lettings went to, tenancy types, rents on new lets | `sh_core()` | England only. For council lettings by authority use `sh_lahs()`. |

Three things to keep in mind when using LAHS:

- It holds what authorities returned. Nothing is estimated for the ones
  that did not, so sums across authorities fall short of the published
  England totals in years with missing returns.
- Some sections are only for authorities that still own council
  housing. In March 2025 that was 162 authorities, so recent years have
  figures for about 160 on stock and vacancy questions, against 300 or
  more on waiting lists.
- A handful of rows (28 of about 16,000) come from returns the authority
  saved or never submitted. The file still shows some figures for them,
  such as stock and the waiting list. The `status` column marks them and
  the console says so when a result includes any.
- Figures are self-reported. Where the return asks the same thing two
  ways the answers do not always agree.

The package says the same in use: `sh_find()` has a `see_also` column,
each live table says once per session whether LAHS has the measure for
longer, and `sh_live_table()$lahs` gives that for every table.

## Getting started

You do not need to download any data first. These steps start from a
computer that has R and nothing else.

**1. Install the package.** Plots need ggplot2 and maps need sf; install
them now if you want either.

```r
install.packages("remotes")
remotes::install_github("nefemanuel/socialhousingR")
install.packages(c("ggplot2", "sf"))   # optional: plots and maps
```

A walk-through with output is in the package: `vignette("socialhousingR")`.

**2. Load it.**

```r
library(socialhousingR)
```

**3. Find what you want.** `sh_find()` searches every source by plain
words and tells you which function holds each measure. The first place
to look is listed first.

```r
sh_find("waiting list")
sh_find("repairs")
sh_sources()     # every data set, its coverage and its GOV.UK page
```

Everyday words work: "empty" finds vacant homes, "council" finds local
authority, "sold" finds sales. If nothing has all your words it shows
what has most of them.

**4. Ask for it.** The first call for a data set downloads the current
file from GOV.UK and says so. This needs an internet connection and takes
from a few seconds to about a minute, depending on the file.

```r
stock <- sh_lahs(c("council_stock", "waiting_list"))
#> Downloading "Local Authority Housing Statistics open data" from GOV.UK.
```

Names do not have to be typed exactly. `"council stock"` and
`"Council-Stock"` are read as `council_stock`, and a name the package
does not know gets the closest ones back:

```r
sh_lahs("waitng_list")
#> Error: "waitng_list" is not in the Local Authority Housing Statistics.
#> i Did you mean "waiting_list", "waiting_list_1bed", ...?
#> i Search by words: sh_find("waitng list").
```

**5. Use it.** Every table has the same first columns: area code, area
name, financial year and reporting period. Places can be typed loosely
too: `"hackney"`, `"St Helens"` and `"Hull"` all find the right
authority, and a name that fits two (`"Newcastle"`) asks which.

```r
sh_areas(stock, la = c("Hackney", "Islington"))
sh_plot(stock, la = c("Hackney", "Islington"), measure = "council_stock")
#> i Source: LAHS (a1a)
```

**6. Call it again whenever you like.** The file is kept on your computer,
so later calls do not download anything and work offline.

```r
sh_cache_dir()       # where the files are kept
sh_cache_info()      # what has been downloaded, and when
sh_lahs("council_stock", refresh = TRUE)   # fetch the latest release
sh_cache_clear()     # delete the downloaded files
```

Each data set is downloaded only when you first ask for it:

| Function | Downloads | Size |
|---|---|---|
| `sh_lahs()` | LAHS open data | 39 MB |
| `sh_revenue()`, `sh_housing_finance()` | Revenue outturn multi-year file | 16 MB |
| `sh_capital()`, `sh_housing_finance()` | Capital outturn time series | 24 MB |
| `sh_live_table()`, `sh_stock()`, `sh_rents()`, `sh_waiting_lists()` | One live table each | under 1 MB |
| `sh_sales()` | Sales and demolitions open data | 4 MB |
| `sh_supply()` | Affordable housing supply open data | 12 MB |
| `sh_rsh()` | Regulator's local authority trend workbook | 1 MB |
| `sh_core()` | CORE summary tables | about 1 MB each |
| `sh_map()` | Local authority boundaries, from the ONS | under 1 MB |
| `sh_finance_workbooks(download = TRUE)` | 51 annual finance workbooks (optional) | 110 MB |

**If the download fails** (no connection, or a network that blocks it),
download the file in a browser from the page listed by `sh_sources()` and
hand it to the same function:

```r
sh_lahs("council_stock", file = "C:/Downloads/LAHS_open_data_1978-79_to_2024-25.csv")
```

**No internet?** The package ships small real samples for London.
`sh_example()` lists them, and any function reads one through its `file`
argument: `sh_lahs("council_stock", file = sh_example("lahs"))`. You do
not need them otherwise.

## Worked examples: reproducing published figures

`?sh_worked_examples` takes eleven published figures, from official
releases, charities and academic work, and shows the code that
reproduces each one. The help page of each function carries its own:
`?sh_sales` has the Right to Buy figures, `?sh_lahs` and
`?sh_waiting_lists` the waiting lists, `?sh_rsh` the rent cuts. The script is in the package:

```r
file.edit(system.file("examples", "worked_examples.R", package = "socialhousingR"))
```

| Claim | Published | Package |
|---|---|---|
| Households on waiting lists, 31 March 2025 (MHCLG) | 1.34 million | 1,340,527 |
| Households waiting per social rent home delivered, 2024-25 (Shelter) | 110 | 109 |
| Years to clear waiting lists at the current pace (Shelter) | 119 | 119 |
| Net loss of social homes, 2012-13 to 2021-22 (Shelter) | 165,022 | 164,962 |
| Social housing sales, 2024-25 (MHCLG) | 19,941 | 19,981 |
| Peak year of Right to Buy sales (Tunstall 2020) | 167,000 in 1982/83 | 167,123 in 1982-83 |
| Council homes bought, 1980/81 to 2017/18 (Tunstall 2020) | 1.9 million | 1,882,682 (Right to Buy alone: 1,843,801) |
| Right to Buy purchases, 1980/81 to 2013/14 (Cole and others 2015) | 1.8 million | 1,793,166 |
| Council stock in 2014 (Cole and others 2015) | 1.7 million | 1,668,772 |
| Waiting lists in London, 2012 and 2014 (The Guardian) | 380,301 and 255,729 | 380,301 and 255,729 |
| Waiting lists at 31 March 2019 (MHCLG allocations research) | 1.16 million | 1,160,261 |
| New social lettings, 2018/19 (MHCLG allocations research) | 314,000 | 313,964 |
| Spending on temporary accommodation, 2023-24 (National Audit Office) | £2.13 billion | £2,127,183 thousand |

For example, Shelter's ten-year net loss:

```r
years <- 2012:2021
delivered <- sum(sh_supply(tenure = "social rent", by = "none", years = years)$value)
sales <- sh_sales(type = "sale", years = years)
sold <- sum(sales$value[sales$disposal_group != "LCHO sales"])
demolished <- sum(sh_sales(type = "demolition", years = years)$value)
delivered - sold - demolished
#> -164962
```

The small gaps are revisions to the open data since each release. The
sales figure only matches Shelter's when low cost home ownership sales
are left out; with them the total is 239,735.

## Boundaries: choose them by year

Councils have been merged several times (2009, 2019, 2020, 2021 and
2023), so the same place can appear under different authorities in
different years. `geography` says which boundaries you want.

```r
sh_lahs("council_stock")                        # as published: the authority that reported
sh_lahs("council_stock", geography = 2015)      # every year on the boundaries of 2015-16
sh_lahs("council_stock", geography = "latest")  # the newest boundaries held
sh_lahs("council_stock", geography = 2030)      # not held yet: uses the latest and says so
#> i Boundaries for 2030-31 are not held yet. Using the latest: those of 2023-24 to 2024-25.
```

The console always says which set was used. Authorities that had merged
by the chosen year are added together, and rates such as `vacancy_rate`
are worked out after the adding. An authority created after the chosen
year cannot be split back, so its rows stay as published and are named
in a message. `"latest"` is the choice that gives matching areas in
every year. Rents are averages and are never added together.

## Names, codes and notes

The publishers identify their measures by codes: `a1a` is the number of
council homes in LAHS, `cc1a` the waiting list. You do not need to know
them. Every LAHS variable and every housing line of the revenue and
capital outturn data has a plain name, and the functions take either.

```r
sh_lahs("waiting_list")     # the same as sh_lahs("cc1a")
sh_find("waiting list")     # look for a measure; shows its name and code
```

Tables use the plain names. `sh_notes()` says what each one means, in
the publisher's own words, with the publisher's code in brackets:

```r
stock <- sh_lahs(c("council_stock", "waiting_list"))
sh_notes(stock)
#>   name          code  note
#>   council_stock a1a   Local authority owned dwellings located within local
#>                       authority area (using the Census definition, including
#>                       those owned by other Local Authorities) (a1a)
#>   waiting_list  cc1a  Households on housing register (or waiting list) (cc1a)
```

Every table says where it came from when it is printed, and so do
`sh_compare()`, `sh_plot()` and `sh_map()` when they run:

```r
stock
#> # A tibble: 16,075 x 11
#> # Source:   LAHS (a1a, cc1a)

sh_plot(sh_waiting_lists(), la = "Hackney")
#> i Source: Live Table 600
```

Plots carry the same line in their caption, with the meaning and code of
each measure. To have the publisher's codes as column names instead, use
`names = "code"`.

Names are short: none is longer than 40 characters, and the full wording
is always in `sh_notes()`. Related measures share a pattern, so one name
tells you how to find its neighbours.

| Name | Code | What the publisher calls it |
|---|---|---|
| `rtb_1bed_sales` | `b2aaa` | Right to Buy 1 bedroom dwellings sold |
| `waiting_list_reasonable_preference` | `cc5a` | Households on housing register (or waiting list) with reasonable preference |
| `vacant_2bed_available` | `e3ba` | Vacant dwellings owned by local authority, 2 bedrooms, available for letting |
| `vacant_under_6wk_temp_unavailable` | `e2ad` | Vacant dwellings owned by local authority, vacant for 0-6 weeks, temporarily unavailable for letting |
| `homes_made_decent` | `f13a` | Dwellings made decent during year |
| `newbuild_other_social_rent_dev` | `i5ab` | New build Affordable Housing, owned by non-registered providers - Social Rent - With developer contributions |
| `social_rent_starts_council_no_dev` | `j1aa` | Social Rent starts, owned by the local authority, not reported to Homes England or the Greater London Authority, funded without Developer Contributions |
| `hra_gain_new_build_total` | `k1af` | Gains to rental local authority Housing Revenue Account stock - New Build - Total |

The short words used throughout:

| In a name | Means |
|---|---|
| `council`, `ha`, `other` | owned by the local authority, by private registered providers (housing associations), by non-registered providers |
| `dev`, `no_dev`, `dev_rtb` | funded with developer contributions, without them, with them and Right to Buy receipts |
| `newbuild`, `non_new` | new build affordable housing, and affordable housing provided in other ways |
| `hra_gain`, `hra_loss` | gains and losses to rented council stock in the Housing Revenue Account |
| `owned_gain`, `owned_loss` | gains and losses to other stock the authority owns |
| `rtb` | Right to Buy |
| `ta`, `bnb` | temporary accommodation, bed and breakfast |
| `hb` | housing benefit |
| `staff`, `running`, `spend`, `fees`, `income`, `net` | the columns of the revenue return: employees, running expenses, total expenditure, sales fees and charges, total income, net current expenditure |
| `1bed`, `2bed`, `6wk`, `6mo` | bedrooms, weeks, months |

A name can be found from any of its words:

```r
sh_find("vacant")
sh_find("social rent starts")
```

## Housing associations, new supply and lettings

**Housing associations by area.** `sh_rsh()` reads the Regulator of
Social Housing's return from every housing association. For each local
authority area at 31 March from 2017 it gives homes owned by type, homes
failing the Decent Homes Standard, average weekly rents, sales and empty
homes.

```r
sh_rsh()                                           # nothing asked for: the 33 measures

# Who owns the housing association homes in one place?
owners <- sh_rsh(c("social stock", "rent net"), level = "landlord")
hackney <- sh_areas(owners, la = "Hackney")
head(hackney[order(-hackney$ha_social_stock), c("landlord_name", "ha_social_stock", "ha_rent_net")])

# One landlord over time
history <- sh_rsh("social stock", level = "landlord", years = 2019:2025)
peabody <- history[history$landlord_name == "Peabody Trust", ]
aggregate(ha_social_stock ~ year_label, peabody, sum)
ha <- sh_rsh(c("social stock", "rent net", "vacancy rate"))
sh_plot(ha, la = c("Hackney", "Islington"), measure = "ha_rent_net")
sh_rsh("ha_social_stock", level = "england")       # or "region"
```

Stock counts cover every provider. Rents, sales and empty homes come
from providers with 1,000 homes or more; `sh_notes()` says which applies
to each measure.

**New affordable homes.** `sh_supply()` is the full count of affordable
homes completed and started, by area from 1991-92, with tenure,
provider, new build or acquisition, and funding.

```r
sh_supply()                                    # completions by tenure
sh_supply(tenure = "social rent", by = "provider")
sh_supply(activity = "starts", by = "none")    # one total per area and year
```

**New lettings.** `sh_core()` reads the published CORE summary tables:
new lettings by type, tenancy, rent, property and tenant. They are for
England as a whole.

```r
sh_core()                      # nothing asked for: the 35 tenancy tables
sh_core(release = "tenants")   # the 45 tenant tables
sh_core("1a")                # new lettings by type since 1995-96
```

## Places

Each kind of place has its own argument. `la` is for local authorities
only; `region`, `county` and `combined_authority` keep every authority
inside the place named.

```r
stock <- sh_lahs("council_stock")
sh_areas(stock, la = c("Hackney", "Islington"))
sh_areas(stock, region = "London")           # the 33 London authorities
sh_areas(stock, county = "London")           # the same: Inner and Outer London together
sh_plot(stock, county = "Kent")              # one line per district
sh_map(stock, year = 2023, combined_authority = "Greater Manchester")
sh_areas()                                   # the regions, counties and combined authorities
```

A county or region typed into `la` stops with a note saying which
argument takes it. A unitary authority such as Cornwall is not in a
county and is named with `la`. Tables keep one row per local authority;
the package does not add them up into a county figure.

## Adding places up

`sh_totals()` adds the authorities in a table together, for England or
by region, county or combined authority. Counts and money are summed;
rents, prices and rates are left out, and the console says which.

```r
lists <- sh_lahs("waiting list", years = 2009:2016)
sh_totals(lists)                          # England
sh_totals(lists, by = "region")           # nine rows a year
sh_plot(sh_totals(lists, by = "region"))  # a line per region
```

The result says how many authorities went into each total. Sums of
authorities are not always the national figure. The publisher's totals
include estimates for missing returns. And before 1991 the national
series for council stock, `sh_live_table(104)`, counts other public
sector homes with those of local authorities: the sum of authorities is
6.3 per cent lower in 1980 and 1.2 per cent lower in 1990, and matches
from 1991.

## Figures that cannot be right

Published returns contain some. The package never changes a published
figure; it tells you when a result holds doubtful ones, and
`sh_checks()` lists them.

```r
empty <- sh_lahs(c("council stock", "vacant council", "vacancy rate"))
#> ! 5 rates in this result are above 100 per cent, which cannot be right.
doubt <- sh_checks(empty)
table(doubt$problem)
```

It checks for rates outside 0 to 100, unusually high rates (a very
small base), the two counts of vacant homes in the same return
disagreeing, and council stock that jumps or falls sharply in a year.
Only the first is a matter of fact. The other three are judgements, and
you set the thresholds: `sh_checks(x, high_rate = 20, stock_jump = 1.25)`. The last matters for anything that uses an early year as its
base: Milton Keynes, Basildon, Redditch and Tower Hamlets all took in
homes from another public landlord in the 1980s and 1990s.

## Keeping up to date

The package keeps the file it downloaded, so that your figures do not
change from one day to the next, and tells you when a newer one exists.

```r
sh_update(download = FALSE)   # what has a newer release?
sh_update()                   # fetch it
```

Nothing needs a new version of the package when a publisher releases a
new year:

- The link to each file is read from its GOV.UK page at the moment of
  download. For the sources that move to a new page every year (the
  Regulator of Social Housing and CORE), the package looks through the
  collection that lists each year's page and takes the newest.
- The list of pages is also kept in this repository and read from here
  about once a week, so a page that moves can be corrected for everyone
  without reinstalling. `options(socialhousingR.registry = FALSE)` turns
  that off.
- A scheduled check in this repository runs once a month: it looks for
  new releases, reads each one with the package, and opens an issue if a
  link has moved or a file's layout has changed.

## Totals and rates worked out for you

Some useful figures are not in the published files as they stand: a
series the return broke when it split a question in two, a count added
across kinds of owner, or a rate. The package calculates 31 of these.
Ask for them by name like any other measure.

```r
empty <- sh_lahs(c("vacant_council_total", "vacant_unavailable_all", "vacancy_rate"))
#> i "vacant_unavailable_all" and "vacancy_rate" are calculated by this package
#>   from published figures.
empty
#> # Source:   LAHS (e2dc; calculated from e2db, e2dd, e2de, e1a, a1a)
```

Nothing is hidden about how. `sh_notes()` gives the formula and the
reason for it, and `sh_aggregates()` lists them all:

```r
sh_notes(empty)$note[2]
#> Vacant council homes unavailable for letting. Calculated by
#> socialhousingR: 1985-86 to 2021-22: e2db; 2022-23 onwards: e2dd + e2de.
#> In 2022-23 the return split 'unavailable for letting' into temporarily
#> and permanently unavailable; from then the two are added so the series
#> carries on.

sh_aggregates()            # every one, with its formula and method
sh_aggregates("vacant")    # look for one
```

| Topic | Aggregates |
|---|---|
| Empty homes | `vacant_unavailable_all` and the same by time empty (`vacant_under_6wk_unavailable_all`, `vacant_6wk_6mo_unavailable_all`, `vacant_over_6mo_unavailable_all`), `vacancy_rate` (from 1979-80), `vacancy_rate_owned` (from 2011-12), `vacant_over_6mo_rate` (from 1989-90) |
| Waiting lists | `waiting_list_1_2bed_all`, `waiting_list_3bed_plus`, `waiting_list_preference_share` |
| Stock | `new_builds_and_acquisitions`, `conversions_net`, `hra_gains_all`, `hra_losses_all`, `hra_net_change` |
| Sales | `non_rtb_sales`, `rtb_sales_houses`, `rtb_average_price`, `rtb_average_discount`, `rtb_discount_share` |
| Lettings and rents | `nominations_all`, `arrears_total`, `void_loss_share` |
| Affordable supply not reported to Homes England or the GLA | `newbuild_council_all`, `newbuild_ha_all`, `newbuild_other_all`, `newbuild_all`, `newbuild_social_rent_all`, `non_new_all`, `starts_council_all`, `starts_all` |

The rules are the same for all of them:

- Each is a sum, difference or ratio of published figures. Nothing is
  estimated or filled in.
- If any figure it needs is missing for an authority and year, the
  result is missing. A partial sum is never returned.
- A rate is missing when the figure it is divided by is zero.
- Where the return changed, the formula changes with it, and the notes
  give each period.
- With `geography = "latest"` the parts are added into current
  districts first and the rate is worked out afterwards.
- Totals the publisher already gives, such as `vacant_council_total` and
  `total_sales`, are not recalculated. Use the published figure.

## Examples

```r
library(socialhousingR)

# What is it called?
sh_find("waiting list")

# Council homes and waiting lists for every authority and year
sh_lahs(c("council_stock", "waiting_list"))

# Empty council homes by how long they have been empty
sh_lahs(c("vacant_under_6wk", "vacant_6wk_6mo", "vacant_over_6mo"))

# Empty homes as a share of council stock, two boroughs
rate <- sh_lahs("vacancy_rate")
sh_plot(rate, la = c("Hackney", "Islington"))

# Everything in one section of the return, with plain names
sh_lahs(section = "e")

# Housing Revenue Account repairs spending in 2024-25 prices
repairs <- sh_housing_finance("hra_repairs")
sh_deflate(repairs, base_year = 2024)

# Right to Buy sales by quarter
sh_live_table(691, years = 2012:2015)

# The same figures on today's local authority boundaries
sh_stock(geography = "latest")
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
stock <- sh_stock("local_authority", geography = "latest")
sh_map(stock, year = 2023, region = "South East")

# Your own shapes instead of the downloaded ones
sh_map(stock, year = 2023, boundaries = "my_boundaries.shp")
```

`sh_areas()` does the same filtering on its own, and with nothing in the
brackets lists the regions, counties and combined authorities. Maps need the sf package and plots need ggplot2. Boundaries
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
- Housing association data by area starts at 31 March 2017, the first
  year in the Regulator's trend workbook. By landlord
  (`sh_rsh(level = "landlord")`) there is stock for each year from
  2019-20 and general needs rents for the latest year. Rents by landlord
  for earlier years, by bedroom size, and for supported housing and
  Affordable Rent are in the Regulator's full data release and not read.
- CORE lettings are the England summary tables only. The release page
  was checked on 30 November 2026: it carries three workbooks
  (tenancies, tenants and data quality), all for England as a whole.
  Lettings by local authority are in the publisher's dashboard and the
  letting-level records are held by the UK Data Service under licence.
  For lettings by council see `sh_find("lettings")`.
- A new release can change the layout of a file as well as its
  figures. If a reader then stops with a message about the layout, pass
  the previous file with `file` and report it.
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
- With `geography = "latest"`, a total for a merged authority is `NA`
  when any of the former authorities has no figure for the period.
- About one sale in ten in the sales data is not assigned to a local
  authority by the publisher.

## Funding

Economic and Social Research Council, grant ES/P000649/1.

## Licence

The code is MIT licensed. The data are published by the Ministry of
Housing, Communities and Local Government and the Office for National
Statistics under the Open Government Licence v3.0, and work that uses
them should say so. `sh_cite()` gives the wording for each table.
