# socialhousingR

<!-- badges: start -->
[![R-CMD-check](https://github.com/nefemanuel/socialhousingR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/nefemanuel/socialhousingR/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

Official statistics on social housing in England, in R, without
downloading or cleaning a single spreadsheet.

```r
library(socialhousingR)

waiting_lists <- sh_lahs("waiting list")                 # every council, every year
sh_plot(waiting_lists, la = c("Hackney", "Islington"))   # a chart of two of them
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

## The tables it reads

The package reads the official published tables. Each has its own function, and MHCLG's numbered live tables are asked for by number.

| Published source | Covers | How to ask for it |
|---|---|---|
| Local Authority Housing Statistics (LAHS) | Every council's annual return, 1978-79 on, including council homes and waiting lists by district | `sh_lahs("")` |
| Live table 104 | Homes by tenure, England, 1801 on | `sh_hbt()` |
| Live table 115 | Housing association homes by district, 1997 on | `sh_ha_homes()` |
| Live tables 702 and 704 | Average weekly rents by district, council and housing association, to 2022-23 | `sh_rents()` joins the two |
| Live tables 691 and 692 | Quarterly Right to Buy sales and receipts, to 2020-21 | `sh_rtb_quarterly()` joins the two |
| Social housing sales and demolitions | Sales by scheme, 1980-81 on | `sh_sales()` |
| Affordable housing supply | New affordable homes, 1991-92 on | `sh_supply()` |
| Regulator of Social Housing returns | Housing association stock and rents, 2017 on | `sh_rsh("")` |
| CORE lettings | New social lettings, England, 1995-96 on | `sh_core("")` |
| Revenue and capital outturn | Council housing finance, 2000-01 on | `sh_housing_finance()` |

An empty pair of quotes lists what a source holds: `sh_lahs("")` gives every LAHS measure, `sh_rsh("")` the Regulator's, and `sh_core("")` the CORE tables. `sh_live_table()` with nothing in the brackets lists the numbered tables, and `sh_sources()` lists every file with a link to its page on GOV.UK. Each result says where it came from when it is used, for example `Source: LAHS (cc1a)` or `Source: Live Table 115`, and `sh_cite()` gives the wording to cite.

The examples further down use LAHS for Right to Buy sales and waiting lists, the affordable housing supply data for homes completed by councils, and the Regulator's returns for housing association rents.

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
sh_map(stock, measure = "council_stock", year = 2023, region = "South East")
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
waiting_lists <- sh_lahs("waiting list")
regions <- sh_totals(waiting_lists, by = "region")
sh_plot(regions)
```

<img src="man/figures/waiting-lists-regions.svg" alt="Households on council waiting lists by region, 1986-87 to 2024-25" width="680">

**A map of housing association social rents.** Maps run from blue for the lowest value through white to red for the highest unless you give your own, for example `colours = c("navy", "gold")`, or `colours = "viridis"` for a colour-blind-safe scale. `sh_rsh()` covers housing associations only. `ha_social_rent_net` is the net rent on general needs homes let at social rent; Affordable Rent is `ha_affordable_rent_gross`.

```r
ha_rent <- sh_rsh("ha_social_rent_net")     # council rents are in sh_rents()
sh_map(ha_rent)
```

**Two sources on one chart.** Everything the package returns is an ordinary table, so it goes straight into `dplyr` and `ggplot2`. This sets council homes sold under Right to Buy against the affordable homes councils completed, from 1991-92, the first year of the supply figures. Completed homes include acquisitions as well as new build.

```r
library(dplyr)
library(ggplot2)

# Council homes sold under Right to Buy, England, by year
sold <- sh_lahs("rtb_sales") %>%
  sh_totals() %>%
  transmute(year_start, homes = rtb_sales, series = "Sold under Right to Buy")

# Affordable homes completed by councils, England, by year
built <- sh_supply(provider = "local_authority", by = "none") %>%
  sh_totals() %>%
  transmute(year_start, homes = value, series = "Completed by councils")

# Both series on one chart
chart <- bind_rows(sold, built) %>%
  filter(year_start >= 1991) %>%
  ggplot(aes(year_start, homes / 1000, colour = series)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c("Sold under Right to Buy" = "#D55E00", "Completed by councils" = "#0072B2")) +
  labs(title = "Council homes sold and council homes built, England",
       x = "Financial year starting", y = "Thousand homes a year", colour = NULL,
       caption = "Source: MHCLG, Local Authority Housing Statistics and affordable housing supply.") +
  theme_minimal() +
  theme(legend.position = "bottom")
chart
```

<img src="man/figures/rtb-sold-and-built.svg" alt="Line chart of council homes sold under Right to Buy and affordable homes completed by councils in England, 1991-92 to 2024-25" width="680">

**One place, or everywhere but a few.**

```r
sh_plot(waiting_lists, la = c("Hackney", "Islington"))                       # two councils
sh_areas(waiting_lists, region = "London", la = -c("Hackney", "Islington"))  # London without them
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
| Shortcuts by topic | `sh_stock()`, `sh_ha_homes()`, `sh_hbt()`, `sh_rents()`, `sh_waiting_lists()`, `sh_rtb_quarterly()` | |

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
Audit Office and academic work. Five of them, each a different kind of
calculation, with the code:

**1. A count at a date. 1.34 million households on council waiting lists at 31 March 2025 (MHCLG).**

```r
library(dplyr)
library(tidyr)

sh_lahs("waiting_list", years = 2024) %>%
  sh_totals() %>%
  select(year, waiting_list)
#> 2024-25   1,340,527
```

**2. The peak of a series. Right to Buy sales "peaked at 167,000 in 1982/83" (Tunstall 2020).**

```r
rtb <- sh_sales(landlord = "local_authority", type = "sale") %>%
  filter(disposal_scheme == "Right to Buy")

rtb %>%
  group_by(year) %>%
  summarise(sold = sum(value)) %>%
  slice_max(sold, n = 1)
#> 1982-83   167,123
```

**3. A total over a period, and a national series. 1.8 million homes bought under Right to Buy between 1980/81 and 2013/14, and council stock down from 5.1 million in 1980 to 1.7 million in 2014 (Cole and others 2015).**

```r
rtb %>%
  filter(year_start %in% 1980:2013) %>%
  summarise(bought = sum(value))
#> 1,793,166

sh_hbt() %>%                                  # homes by tenure, England
  filter(measure == "local_authority",
         format(period_end, "%Y") %in% c("1980", "2014")) %>%
  select(period_end, value)
#> 1980-12-31   5,119,000
#> 2014-03-31   1,668,772
```

**4. A measure for every council, on one set of boundaries. The share of each council's 1980 stock sold under Right to Buy by 1991-92, the kind of exposure measure used by Disney, Gathergood, Machin and Sandi (2023).** There is no published figure to match here; the paper used CIPFA data and this builds the same idea from the open returns.

```r
stock <- sh_lahs(c("council_stock", "rtb_sales"), geography = "latest")

# Leave out councils whose stock later jumped: their 1980 base is too small
jumped <- sh_checks(stock) %>%
  filter(grepl("jumped", problem)) %>%
  pull(la_name)

exposure <- stock %>%
  filter(year_start %in% 1980:1991, !la_name %in% jumped) %>%
  group_by(la_code, la_name) %>%
  summarise(stock_1980 = council_stock[year_start == 1980],
            sold = sum(rtb_sales), .groups = "drop") %>%
  filter(stock_1980 > 1000) %>%
  mutate(percent_sold = round(100 * sold / stock_1980, 1))

median(exposure$percent_sold)
#> 25.5 per cent across 288 councils, from 2.8 to 49.4 (Crawley)
```

**5. Before and after a change in the law, by region. The Localism Act 2011 let councils decide who qualifies for their list (Bevan 2014). England's lists fell from 1.85 million in 2012 to 1.18 million in 2016 (MHCLG).**

```r
sh_lahs("waiting_list", years = c(2011, 2015)) %>%
  sh_totals(by = "region") %>%
  select(region = la_name, year, waiting_list) %>%
  pivot_wider(names_from = year, values_from = waiting_list) %>%
  mutate(change = round(100 * (`2015-16` / `2011-12` - 1))) %>%
  arrange(change)
#> West Midlands   188,364    93,792   -50
#> London          380,301   227,549   -40
#> ...
#> North West      238,822   189,501   -21
#> England: 1,851,884 and 1,184,750
```

Sources: Tunstall, B. (2020) *The Fall and Rise of Social Housing*, Policy Press. Cole, I., Green, S., McCarthy, L. and Pattison, B. (2015) *The Impact of the Existing Right to Buy*, CRESR, Sheffield Hallam University. Disney, R., Gathergood, J., Machin, S. and Sandi, M. (2023) "Does Homeownership Reduce Crime?", *The Economic Journal* 133(655). Bevan, C. (2014) "The Localism Act 2011: The Hollow Housing Law Revolution", *Modern Law Review* 77(6).

`?sh_worked_examples` has all eleven, each with its source and code.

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
