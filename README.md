# socialhousingR

<!-- badges: start -->
[![R-CMD-check](https://github.com/nefemanuel/socialhousingR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/nefemanuel/socialhousingR/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

Official statistics on social housing in England, in R, without
downloading or cleaning a single spreadsheet.

```r
library(socialhousingR)

lists <- sh_lahs("waiting list")                 # every council, every year
sh_plot(lists, la = c("Hackney", "Islington"))   # a chart of two of them
```

The package finds the current file on GOV.UK, downloads it once, and
returns a tidy table: one row per local authority per year, with ONS
area codes and plain names in place of the publishers' codes.

> **Experimental.** This is a development version (0.0.0.9000). Function
> names and outputs may still change, and figures should be checked
> against the published source before you rely on them. Please
> [report anything that looks wrong](https://github.com/nefemanuel/socialhousingR/issues).

## Install

```r
install.packages("remotes")
remotes::install_github("nefemanuel/socialhousingR")
```

Charts need ggplot2 and maps need sf. Install them if you want either:
`install.packages(c("ggplot2", "sf"))`.

To have the two guides available inside R as well, install with
`remotes::install_github("nefemanuel/socialhousingR", build_vignettes = TRUE)`.

## Five minutes to a first result

**1. Find what you want.** Search in plain words. The answer tells you
which function holds each measure.

```r
sh_find("waiting list")
sh_find("empty homes")
```

**2. Ask for it.** The first call downloads the file and says so. Later
calls read the copy kept on your computer and work offline.

```r
stock <- sh_lahs(c("council stock", "waiting list"))
#> Downloading "Local Authority Housing Statistics open data" from GOV.UK.
```

**3. Choose places.** Names can be typed loosely. `la` takes local
authorities; regions, counties and combined authorities have their own
arguments.

```r
sh_areas(stock, la = c("Hackney", "Islington"))
sh_areas(stock, region = "London")
sh_areas(stock, county = "Kent")
sh_areas(stock, la = -c("Hackney", "Islington"))   # a minus sign leaves places out
```

**4. Add up, chart or map.**

```r
sh_totals(stock, by = "region")                       # totals by region, county, combined authority or "la"
sh_plot(stock, la = "Hackney", measure = "council_stock")
sh_map(stock, year = 2023, region = "South East")
```

**5. See what a figure means and where it came from.**

```r
sh_notes(stock)    # the publisher's wording and code for each column
sh_cite(stock)     # how to cite it
```

Typing a function with nothing in the brackets lists what it offers:
`sh_rsh()`, `sh_core()`, `sh_live_table()`, `sh_areas()`.

## Examples

**Right to Buy sales in England since 1980.** Every council's sales, added up and charted.

```r
rtb <- sh_lahs("rtb_sales")
england <- sh_totals(rtb)
sh_plot(england)
```

<img src="man/figures/rtb-sales-england.svg" alt="Right to Buy sales in England by year, 1980-81 to 2024-25" width="680">

`england` has a row for every year. The table below shows six of them, picked with the lines under here. Every table also has `year_start` and `year_end` as numbers, for sorting and filtering.

```r
library(dplyr)

england %>%
  filter(year %in% c("1982-83", "1990-91", "2000-01", "2010-11", "2020-21", "2024-25")) %>%
  select(year, rtb_sales, authorities)
```

| year | rtb_sales | authorities |
|---|---:|---:|
| 1982-83 | 167,123 | 354 |
| 1990-91 | 76,332 | 354 |
| 2000-01 | 52,380 | 354 |
| 2010-11 | 2,752 | 326 |
| 2020-21 | 6,918 | 312 |
| 2024-25 | 7,617 | 296 |

**Waiting lists by region.** Each region gets its own line.

```r
lists <- sh_lahs("waiting list")
regions <- sh_totals(lists, by = "region")
sh_plot(regions)
```

<img src="man/figures/waiting-lists-regions.svg" alt="Households on council waiting lists by region, 1986-87 to 2024-25" width="680">

**A map of housing association social rents, in your own colours.** `sh_rsh()` covers housing associations only. `ha_rent_net` is the net rent on general needs homes let at social rent; Affordable Rent is `ha_affordable_rent`.

```r
ha_rent <- sh_rsh("ha_rent_net")     # council rents are in sh_rents()
sh_map(ha_rent, colours = c("blue", "white", "red"))
```

**Two charts side by side, one with two series on it.** Everything the package returns is an ordinary table, so it goes straight into `dplyr` and `ggplot2`. This puts Right to Buy sales next to the number of homes councils and housing associations own, using the `patchwork` package to join the two charts.

```r
library(dplyr)
library(ggplot2)
library(patchwork)

# Left: council homes sold under Right to Buy each year
sold <- sh_lahs("rtb_sales") %>%
  sh_totals() %>%
  filter(year_start >= 1980) %>%
  ggplot(aes(year_start, rtb_sales / 1000)) +
  geom_col(fill = "#0072B2") +
  labs(title = "Sold under Right to Buy", x = NULL, y = "Thousand homes a year") +
  theme_minimal()

# Right: council and housing association homes, drawn on one chart
homes <- sh_live_table(104) %>%
  filter(measure %in% c("local_authority", "housing_association"), year_start >= 1980) %>%
  mutate(landlord = recode(measure, local_authority = "Councils", housing_association = "Housing associations")) %>%
  ggplot(aes(period_end, value / 1e6, colour = landlord)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("Councils" = "#D55E00", "Housing associations" = "#0072B2")) +
  labs(title = "Homes owned", x = NULL, y = "Million homes", colour = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")

# Side by side, with a shared title
both <- sold + homes +
  plot_annotation(title = "Council housing in England since 1980",
                  caption = "Source: MHCLG, Local Authority Housing Statistics and live table 104.")
both
```

<img src="man/figures/rtb-and-stock.svg" alt="Two charts. Left, council homes sold under Right to Buy each year since 1980. Right, homes owned by councils and by housing associations since 1980." width="820">

**One place, or everywhere but a few.**

```r
sh_plot(lists, la = c("Hackney", "Islington"))                       # two councils
sh_areas(lists, region = "London", la = -c("Hackney", "Islington"))  # London without them
```

More examples, with the map, are on the [package page](https://nefemanuel.github.io/r-package/).

## What is in it

| You want | Use | Covers |
|---|---|---|
| Council stock, empty homes, waiting lists, lettings, evictions, sales | `sh_lahs()` | By council, 1978-79 onwards |
| Housing association stock, rents, sales and empty homes | `sh_rsh()` | By area from 2017; by landlord from 2019-20 |
| New affordable homes, completed and started | `sh_supply()` | By area, 1991-92 onwards |
| Sales and demolitions by scheme | `sh_sales()` | By area, 1980-81 onwards |
| Housing spending, income and capital | `sh_housing_finance()` | By council, 2000-01 onwards |
| New lettings: who they went to, tenancy types, rents | `sh_core()` | England, 1995-96 onwards |
| National series and official totals | `sh_live_table()` | Varies by table |
| Shortcuts by topic | `sh_stock()`, `sh_rents()`, `sh_waiting_lists()` | |

Start with `sh_lahs()`. It holds what every council reports about its
own housing and covers more, for longer, than any other source here.

Also in the package:

- **Boundaries by year.** Councils have merged several times.
  `geography = "latest"` puts every year on today's boundaries.
- **Totals and rates worked out for you**, such as the vacancy rate,
  each with its formula in `sh_notes()`. `sh_aggregates()` lists them.
- **Money in real terms** with `sh_deflate()`.
- **Checks on doubtful figures.** Published returns contain some. The
  package never changes them; `sh_checks()` lists them.
- **Definitions.** `sh_define("waiting list")` gives the statutory basis
  of common terms.

## Learn more

| | |
|---|---|
| A walk-through | [Getting started](vignettes/socialhousingR.Rmd) |
| The full guide: sources, names, boundaries, aggregates, limits | [The full guide](vignettes/guide.Rmd) |
| Published figures reproduced, with the code | `?sh_worked_examples` |
| Help on any function, with examples | `?sh_lahs`, `?sh_rsh`, ... |

The package reproduces figures published by MHCLG, Shelter, the National
Audit Office and academic work. Households on council waiting lists at
31 March 2025, for example: published as 1.34 million, and 1,340,527 from
`sh_waiting_lists()`. `?sh_worked_examples` has all eleven.

## Good to know

- **Nothing to download by hand.** Each data set is fetched the first
  time you ask for it (from under 1 MB to 39 MB) and kept on your
  computer. `sh_cache_info()` shows what you hold.
- **Staying up to date.** The package tells you when a newer release
  exists. `sh_update()` fetches it.
- **If a download fails**, get the file in a browser from the page given
  by `sh_sources()` and pass it in: `sh_lahs("council stock", file = "path/to/file.csv")`.
- **No internet?** Small real samples for London ship with the package.
  `sh_example()` lists them.
- **Adding councils up is not always the national figure.** Official
  totals include estimates for councils that did not report. The package
  says so when it matters.

## Limits

- England only.
- Lettings from CORE are for England as a whole, not by council.
- Housing association data by area starts in 2017. By landlord there is
  stock from 2019-20 and rents for the latest year.
- A new release can change a file's layout. If a function stops with a
  message about the layout, please report it.

The full list is in the guide.

## Citing

```r
citation("socialhousingR")
```

Please also cite the data. `sh_cite()` gives the wording for each table.

## Licence

The code is MIT licensed. The data are published by the Ministry of
Housing, Communities and Local Government and the Office for National
Statistics under the Open Government Licence v3.0, and work that uses
them should say so. `sh_cite()` gives the wording for each table.
