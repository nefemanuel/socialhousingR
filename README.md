# socialhousingR

<!-- badges: start -->
[![R-CMD-check](https://github.com/nefemanuel/socialhousingR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/nefemanuel/socialhousingR/actions/workflows/R-CMD-check.yaml)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

Official statistics on social housing in England, in R, without
downloading or cleaning a single spreadsheet.

```r
library(socialhousingR)

sh_load("lahs")                                                          # every council, every year
sh_plot(lahs, variable = "waiting_list", la = c("Hackney", "Islington"))  # a chart of two of them
```

The package finds the current file on GOV.UK, downloads it once, and
returns a tidy table: one row per local authority per year, with ONS
area codes and plain names in place of the publishers' codes.

> **Experimental.** This is the first release (0.1.0). Function
> names and outputs may still change, and figures should be checked
> against the published source before you rely on them. Please
> [report anything that looks wrong](https://github.com/nefemanuel/socialhousingR/issues).

## What's new

**28 December 2026.** `sh_map()` can draw a hexagon of the same size for each council with `shape = "hex"`, and can leave grey the places whose figure rests on very few homes with `min_base`. `sh_plot()` can put every council in a row from lowest to highest with `rank = TRUE`. There is an example of each under [Examples](#examples), and every change is listed in [NEWS.md](NEWS.md).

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
| Local Authority Housing Statistics (LAHS) | Every council's annual return, 1978-79 onwards, including council homes and waiting lists by district | `sh_lahs("")` |
| Live table 104 | Homes by tenure, England, 1801 onwards | `sh_hbt()` |
| Live table 115 | Housing association homes by district, 1997 onwards | `sh_ha_homes()` |
| Live tables 702 and 704 | Average weekly rents by district, council and housing association, to 2022-23 | `sh_rents()` joins the two |
| Live tables 691 and 692 | Right to Buy sales and receipts by quarter, 2006-07 to 2020-21. LAHS already has the sales by year from 1980-81, so these only add the quarters and the receipts | `sh_rtb()` gives a row for each council and year, with the yearly LAHS figures and the quarters side by side; `sh_rtb("quarterly")` gives a row for each quarter |
| Social housing sales and demolitions | Sales by scheme, 1980-81 onwards | `sh_sales()` |
| Affordable housing supply | New affordable homes, 1991-92 onwards | `sh_supply()` |
| Regulator of Social Housing returns | Housing association stock and rents, 2017 onwards | `sh_rsh("")` |
| CORE lettings | New social lettings, England, 1995-96 onwards | `sh_core("")` |
| Revenue and capital outturn | Council housing finance: capital from 2000-01, spending from 2007-08, Housing Revenue Account from 2012-13 | `sh_housing_finance()` |

An empty pair of quotes lists what a source holds: `sh_lahs("")` gives every LAHS variable, `sh_rsh("")` the Regulator's, and `sh_core("")` the CORE tables. `sh_live_table()` with nothing in the brackets lists the numbered tables, and `sh_sources()` lists every file with a link to its page on GOV.UK. Each result says where it came from when it is used, for example `Source: LAHS (cc1a)` or `Source: Live Table 115`, and `sh_cite()` gives the wording to cite.

The examples further down use LAHS for Right to Buy sales and waiting lists, the affordable housing supply data for homes completed by councils, and the Regulator's returns for housing association rents.

## Five minutes to a first result

**1. Load the tables.** `sh_load()` puts whole tables in your workspace under plain names. In RStudio they show in the Environment pane and open with a click. Loading all of them is a download of approximately 99 MB. The files are kept in the package's cache folder, on Windows `C:\Users\<your name>\AppData\Local\R\cache\R\socialhousingR`, and `sh_cache_dir()` gives the folder on your computer. Every loaded table has the same shape, a row for each place and year and a column for each variable. Tables by local authority give each one's region in a `region` column after its name. `finance` also says what kind of authority each row is in a `class` column, such as London Borough, Shire District or Shire County, and names county councils as such ("Somerset County Council"). Years are financial years, April to March. `year` is the label, such as `"2012-13"`. `year_start` is the same year as a number, the year it begins in, so 2012 means 2012-13. The same goes wherever a function takes years as numbers: `years = 2010:2024` is 2010-11 to 2024-25. In `supply` the columns are named by activity, landlord and tenure, for example `completions_la_social_rent`, and in `sales` by landlord and scheme, for example `la_rtb_sales`. The first call downloads each file and says so. Later calls read the copy kept on your computer and work offline.

```r
library(socialhousingR)

sh_load()                                   # lists the tables it can load
sh_load(c("lahs", "supply", "sales"))       # loads these three as `lahs`, `supply` and `sales`
sh_load("all")                              # or every table
```

**2. Look through them.** They are ordinary tables. `lahs` has a row for each council and year and a column for each variable. `sh_find()` searches in plain words and says which column or function holds a measure.

```r
names(lahs)
sh_find("waiting list")
sh_find("empty homes")
```

**3. Choose places.** Names can be typed loosely. `la` takes local
authorities; regions, counties and combined authorities have their own
arguments.

```r
sh_areas(lahs, la = c("Hackney", "Islington"))
sh_areas(lahs, region = "London")
sh_areas(lahs, county = "Kent")
sh_areas(lahs, la = -c("Hackney", "Islington"))   # a minus sign leaves places out
```

**4. Add up, chart or map.** Name the variable you want from the table.

```r
sh_totals(lahs, variable = "council_stock", by = "region")   # by region, county, combined authority or "la"
sh_plot(lahs, variable = "council_stock", la = "Hackney")
sh_map(lahs, variable = "council_stock", year = 2023, region = "South East")
```

Every chart and map says where its figures came from, underneath. To write your own caption, turn that off and add yours.

```r
sh_plot(lahs, variable = "council_stock", la = "Hackney", cite = FALSE) +
  ggplot2::labs(caption = "My own caption")
```

**5. See what a figure means and where it came from.**

```r
sh_notes(lahs)    # the publisher's wording and code for each column
sh_cite(lahs)     # how to cite it
```

**6. Ask for only what you need.** Once you know which variables you want, each table has a function that fetches just those. It is quicker than loading everything, and a script that names what it asks for is easier to check and to share.

```r
stock <- sh_lahs(c("council stock", "waiting list"), geography = "latest")
social_rent <- sh_supply(tenure = "social rent", landlord = "local_authority")
```

Typing a function with nothing in the brackets lists what it offers:
`sh_load()`, `sh_rsh()`, `sh_core()`, `sh_live_table()`, `sh_areas()`.

## How to load

The examples below start from loaded tables. Run this once, then open any table to see what there is to chart: `View(lahs)`, `names(rents)`, `names(finance)`.

```r
library(socialhousingR)
library(dplyr)
library(ggplot2)

sh_load(c("lahs", "supply", "rsh", "ha_homes", "hbt", "rents", "finance"))   # seven tables appear in your workspace
```

## Examples

**Right to Buy sales in England since 1980.** Every council's sales, added up and charted.

```r
england <- sh_totals(lahs, variable = "rtb_sales")
sh_plot(england)

# or by hand from the loaded table
lahs %>%
  filter(year >= "1980-81") %>%
  group_by(year) %>%
  summarise(rtb_sales = sum(rtb_sales, na.rm = TRUE)) %>%
  ggplot(aes(year, rtb_sales, group = 1)) +
  geom_line(colour = "#0072B2", linewidth = 0.8) +
  geom_point(colour = "#0072B2", size = 1.6) +
  scale_x_discrete(breaks = c("1980-81", "1985-86", "1990-91", "1995-96", "2000-01",
                              "2005-06", "2010-11", "2015-16", "2020-21")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "RTB sales", x = "Financial year", y = "Homes",
       caption = "Right to Buy dwellings sold.\nSource: MHCLG, Local Authority Housing Statistics (b2aa).") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 14),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.background = element_rect(fill = "white", colour = NA),
        plot.caption = element_text(hjust = 0, colour = "#4D4D4D", size = 8.5))
```

<img src="man/figures/rtb-sales-england.svg" alt="Right to Buy sales in England by year, 1980-81 to 2024-25" width="680">

`england` has a row for every year. The table below shows six of them, picked with the lines under here. Years written like `"1982-83"` sort in order, so they can be filtered with `>=` and `<=` as well.

```r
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
regions <- sh_totals(lahs, variable = "waiting_list", by = "region")
sh_plot(regions)

# or by hand from the loaded table, using its region column
lahs %>%
  filter(year >= "1986-87") %>%
  group_by(region, year) %>%
  summarise(waiting_list = sum(waiting_list, na.rm = TRUE)) %>%
  ggplot(aes(year, waiting_list, colour = region, group = region)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.6) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00",
                                 "#56B4E9", "#000000", "#F0E442", "#882255")) +
  scale_x_discrete(breaks = c("1986-87", "1991-92", "1996-97", "2001-02",
                              "2006-07", "2011-12", "2016-17", "2021-22")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Waiting list", x = "Financial year", y = "Households", colour = NULL,
       caption = "Households on housing register (or waiting list).\nSource: MHCLG, Local Authority Housing Statistics (cc1a).") +
  guides(colour = guide_legend(ncol = 3)) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 14),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.background = element_rect(fill = "white", colour = NA),
        plot.caption = element_text(hjust = 0, colour = "#4D4D4D", size = 8.5))
```

<img src="man/figures/waiting-lists-regions.svg" alt="Households on council waiting lists by region, 1986-87 to 2024-25" width="680">

**A map of housing association social rents.** Maps run from blue for the lowest value through white to red for the highest unless you give your own, for example `colours = c("navy", "gold")`, or `colours = "viridis"` for a colour-blind-safe scale. The `rsh` table covers housing associations only. `ha_social_rent_net` is the net rent on general needs homes let at social rent; Affordable Rent is `ha_affordable_rent_gross`.

```r
sh_map(rsh, variable = "ha_social_rent_net")     # council rents are in sh_rents()

# or by hand from the loaded table, joined to the council boundaries
sh_boundaries() %>%
  left_join(filter(rsh, year == "2025-26"), by = "la_code") %>%
  ggplot() +
  geom_sf(aes(fill = ha_social_rent_net), colour = "grey55", linewidth = 0.15) +
  scale_fill_gradientn(colours = c("#2166AC", "#F7F7F7", "#B2182B"),
                       labels = scales::label_currency(prefix = "£")) +
  labs(title = "Housing association social rent, net", subtitle = "England, 2025-26",
       fill = "£ per week",
       caption = paste("General needs social rent: average weekly net rent, at 31 March.",
                       "Source: Regulator of Social Housing, Statistical Data Return.",
                       "Boundaries: Office for National Statistics. Contains OS data © Crown copyright and database right.",
                       sep = "\n")) +
  theme_void(base_size = 12) +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        plot.title = element_text(face = "bold", size = 14),
        plot.subtitle = element_text(colour = "#4D4D4D"),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.caption = element_text(hjust = 0, colour = "#4D4D4D", size = 8.5),
        plot.margin = margin(10, 10, 10, 10))
```

<img src="man/figures/ha-rent-map.png" alt="Map of average weekly housing association net social rent by local authority, England, 2025-26" width="680">

**A total, an average or a change over several years.** Give `years` a run of years and `summarise` says what to do with them. `"total"` adds them up, `"average"` gives the yearly average (mean) and `"change"` gives the percentage change from the first year to the last. On a map each place is shaded by that one figure. On a chart each place gets a bar. Councils that have since merged are counted together, so the figures sit on today's boundaries. For a rate, such as the vacancy rate, the change is in percentage points.

```r
sh_map(lahs, variable = "rtb_sales", region = "North East", years = 2010:2024, summarise = "total")
sh_map(lahs, variable = "waiting_list", region = "North East", years = 2010:2024, summarise = "average")
sh_map(lahs, variable = "waiting_list", region = "North East", years = 2010:2024, summarise = "change")
sh_plot(lahs, variable = "rtb_sales", region = "North East", years = 2010:2024, summarise = "total")   # a bar for each council
```

<img src="man/figures/waiting-list-average-north-east.svg" alt="Map of the North East shaded by the average number of households on council waiting lists, 2010-11 to 2024-25" width="560">

`ha_homes` counts housing association homes in each district on 1 April, so this maps the change in each London borough between 2010 and 2025. On a map of change white is no change, blue a fall and red a rise. London as a whole went from 370,300 to 431,040 homes.

```r
sh_map(ha_homes, region = "London", years = 2009:2024, summarise = "change") +
  labs(title = "Change in housing association homes, London",
       subtitle = "1 April 2010 to 1 April 2025")

# or work out the change by hand from the loaded table
change <- ha_homes %>%
  sh_areas(region = "London") %>%
  group_by(la_code) %>%
  mutate(change = 100 * (ha_homes / ha_homes[year == "2009-10"] - 1)) %>%
  ungroup() %>%
  filter(year == "2024-25")

sh_map(change, value = "change", region = "London") +
  labs(title = "Change in housing association homes, London",
       subtitle = "1 April 2010 to 1 April 2025", fill = "% change")
```

<img src="man/figures/ha-homes-change-london.svg" alt="Map of London boroughs shaded by the percentage change in housing association homes between 1 April 2010 and 1 April 2025" width="620">

**A hexagon for each council.** A map drawn by land area hands most of the page to Northumberland and Cornwall, while five of the ten longest waiting lists are in London boroughs you can barely see. `shape = "hex"` gives every council a hexagon of the same size, close to where it sits on the map. The layout comes with the package and was made with [hexmap](https://github.com/mitchelloharawild/hexmap), by Mitchell O'Hara-Wild and Emi Tanaka.

```r
sh_map(lahs, variable = "waiting_list", shape = "hex")
```

<img src="man/figures/waiting-list-hex.svg" alt="Map of households on council waiting lists in England in 2024-25, with a hexagon of the same size for each council" width="560">

**Greying out a rate that rests on very little.** Pendle council owns one home and it is empty, so its vacancy rate is 100%. `min_base` takes the name of a column and the least it may be, and leaves every place under it grey. Here that is the 136 councils with fewer than 1,000 homes.

```r
empty <- sh_lahs(c("vacancy rate", "council stock"))
sh_map(empty, variable = "vacancy_rate", min_base = c(council_stock = 1000))
```

<img src="man/figures/empty-homes-map.svg" alt="Map of the vacancy rate of council homes in England in 2024-25, with councils that own fewer than 1,000 homes in grey" width="620">

**Every council in a row.** `rank = TRUE` draws one year as a dot for each council, from the lowest figure to the highest, and names the three highest. It shows how far the ends are from the middle.

```r
sh_plot(empty, variable = "vacancy_rate", years = 2024, rank = TRUE, min_base = c(council_stock = 1000))
```

With 30 places or fewer every place is named.

```r
sh_plot(lahs, variable = "evictions", region = "London", years = 2024, rank = TRUE)
```

**Two tables on one chart.** The loaded tables are ordinary tables, so they go straight into `dplyr` and `ggplot2`. This sets council homes sold under Right to Buy against the affordable homes councils completed, from 1991-92, the first year of the supply figures. Completed homes include acquisitions as well as new build.

```r
# Council homes sold under Right to Buy, and affordable homes councils completed, by year
sold  <- lahs   %>% group_by(year) %>% summarise(sold = sum(rtb_sales, na.rm = TRUE))
built <- supply %>% group_by(year) %>% summarise(built = sum(across(starts_with("completions_la_"))))

# Both series on one chart
inner_join(sold, built, by = "year") %>%
  tidyr::pivot_longer(-year, names_to = "series", values_to = "homes") %>%
  ggplot(aes(year, homes / 1000, colour = series, group = series)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.6) +
  scale_colour_manual(values = c(built = "#0072B2", sold = "#D55E00"),
                      labels = c(built = "Completed by councils", sold = "Sold under Right to Buy")) +
  scale_x_discrete(breaks = c("1991-92", "1996-97", "2001-02", "2006-07",
                              "2011-12", "2016-17", "2021-22")) +
  labs(title = "Council homes sold and council homes built, England",
       x = "Financial year", y = "Thousand homes a year", colour = NULL,
       caption = "Source: MHCLG, Local Authority Housing Statistics and affordable housing supply.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 14),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.background = element_rect(fill = "white", colour = NA),
        plot.caption = element_text(hjust = 0, colour = "#4D4D4D", size = 8.5))
```

<img src="man/figures/rtb-sold-and-built.svg" alt="Line chart of council homes sold under Right to Buy and affordable homes completed by councils in England, 1991-92 to 2024-25" width="680">

**Homes by tenure since 1969.** `hbt` is the national series of homes by tenure, with a row for each year and a column for each tenure. Give `sh_plot()` several variables for one place and it draws a line for each. `smooth = TRUE` draws each line as a smooth curve through its figures and leaves the points off.

```r
tenures <- c("owner_occupied", "private_rented", "local_authority", "housing_association", "other_public_sector")

sh_plot(hbt, variable = tenures, years = 1969:2024, smooth = TRUE) +
  labs(title = "Homes by tenure, England")

# or by hand from the loaded table, with the tenures stacked into one column
hbt %>%
  filter(year >= "1969-70") %>%
  select(year, "Owner occupied" = owner_occupied, "Private rented" = private_rented,
         "Local authority" = local_authority, "Housing association" = housing_association,
         "Other public sector" = other_public_sector) %>%
  tidyr::pivot_longer(-year, names_to = "tenure", values_to = "homes", values_drop_na = TRUE) %>%
  ggplot(aes(year, homes, colour = tenure, group = tenure)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00")) +
  scale_x_discrete(breaks = c("1970-71", "1980-81", "1990-91", "2000-01", "2010-11", "2020-21")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Homes by tenure, England", x = "Financial year", y = "Homes", colour = NULL,
       caption = "Source: MHCLG, Live Table 104.") +
  guides(colour = guide_legend(ncol = 3)) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 14),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.background = element_rect(fill = "white", colour = NA),
        plot.caption = element_text(hjust = 0, colour = "#4D4D4D", size = 8.5))
```

<img src="man/figures/tenure-england.svg" alt="Line chart of homes in England by tenure, 1969-70 to 2024-25: owner occupied, private rented, local authority, housing association and other public sector" width="680">

**Council and housing association rents.** `rents` has the average weekly rent in each district to 2022-23, in the pounds of each year, with a column for council homes and a column for housing association homes.

```r
rents %>%
  filter(la_name %in% c("Hackney", "Islington"), year == "2022-23") %>%
  select(la_name, council_rent, ha_rent)
#> la_name     council_rent   ha_rent
#> Hackney           107.67    128.57
#> Islington         127.91    136.13
```

**Spending on temporary accommodation, in real terms.** `finance` has council housing spending, income and capital in thousands of pounds, with a column for each variable. `sh_notes(finance)` says what each one is. Money in the package is in cash terms, the pounds of the year it was spent. `sh_deflate()` adds a `value_real` column in the prices of the latest year, here 2025-26, using HM Treasury's [GDP deflator](https://www.gov.uk/government/collections/gdp-deflators-at-market-prices-and-money-gdp). Each cash figure is multiplied by the deflator index for 2025-26 and divided by the index for its own year. `sh_deflators()` shows the series and the release it came from. In cash terms this spending rose 3.7 times between 2008-09 and 2024-25. In real terms it rose 2.5 times.

```r
ta <- sh_totals(finance, variable = "ta_gross") %>%
  filter(year <= "2024-25") %>%
  sh_deflate(value = "ta_gross")

sh_plot(ta, value = "value_real")

# or by hand from the loaded table
finance %>%
  filter(!is.na(ta_gross), year <= "2024-25") %>%
  group_by(year) %>%
  summarise(ta_gross = sum(ta_gross)) %>%
  sh_deflate(value = "ta_gross") %>%
  ggplot(aes(year, value_real, group = 1)) +
  geom_line(colour = "#0072B2", linewidth = 0.8) +
  geom_point(colour = "#0072B2", size = 1.6) +
  scale_x_discrete(breaks = c("2008-09", "2010-11", "2012-13", "2014-15", "2016-17",
                              "2018-19", "2020-21", "2022-23", "2024-25")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "TA gross (real terms, 2025-26 prices)", x = "Financial year", y = "£ thousand",
       caption = "Temporary accommodation: total (gross) expenditure.\nSource: MHCLG, Revenue outturn (RO4, RS) and capital outturn (COR).") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 14),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.background = element_rect(fill = "white", colour = NA),
        plot.caption = element_text(hjust = 0, colour = "#4D4D4D", size = 8.5))
```

<img src="man/figures/ta-spend-england.svg" alt="Line chart of gross spending on temporary accommodation by councils in England, 2008-09 to 2024-25, in thousands of pounds at 2025-26 prices" width="680">

**One place, or everywhere but a few.** `variable` is the name of the column to plot, and a table with many columns needs it.

```r
sh_plot(lahs, variable = "waiting_list", la = c("Hackney", "Islington"))   # two councils
sh_plot(lahs, variable = "waiting_list", region = "London",
        la = -c("Hackney", "Islington"))                                  # London without them
```

More examples are on the [package page](https://nefemanuel.github.io/r-package/).

## What is in it

| You want | Use | Covers |
|---|---|---|
| Whole tables to look through | `sh_load()` | Every table below |
| Council stock, empty homes, waiting lists, lettings, evictions, sales | `sh_lahs()` | By council, 1978-79 onwards |
| Housing association stock, rents, sales and empty homes | `sh_rsh()` | By area from 2017; by landlord from 2019-20 |
| New affordable homes, completed and started | `sh_supply()` | By area, 1991-92 onwards |
| Sales and demolitions by scheme | `sh_sales()` | By area, 1980-81 onwards |
| Housing spending, income and capital | `sh_housing_finance()` | By council: capital from 2000-01, spending from 2007-08, Housing Revenue Account from 2012-13 |
| New lettings: who they went to, tenancy types, rents | `sh_core()` | England, 1995-96 onwards |
| National series and official totals | `sh_live_table()` | Varies by table |
| Shortcuts by topic | `sh_stock()`, `sh_ha_homes()`, `sh_hbt()`, `sh_rents()`, `sh_waiting_lists()`, `sh_rtb()` | |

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
calculation and each matched to its published figure, with the code:

```r
sh_load(c("lahs", "sales", "rtb", "hbt", "finance"))
```

`sh_totals()` adds up every council for each year, and `variable` is the column to add up.

**1. "There were 1.34 million households on local authority housing registers" at 31 March 2025 (MHCLG, 2025).**

```r
sh_totals(lahs, variable = "waiting_list") %>% filter(year == "2024-25")
#> 1,340,527
```

**2. Right to Buy sales "peaked at 167,000 in 1982/83" (Tunstall, 2020).**

```r
sh_totals(sales, variable = "la_rtb_sales") %>% arrange(desc(la_rtb_sales))   # highest year first
#> 1982-83   167,123
```

**3. "Between 1980/81 and 2017/18, 1.9 million council homes and 0.1 million housing association homes were bought in England" (Tunstall, 2020).** The council figure matches every kind of council sale. Right to Buy alone gives 1.84 million. The housing association figure matches sales to sitting tenants. All housing association sales come to 0.24 million.

```r
# every kind of sale, added up over the years
sold <- sales %>%
  filter(year >= "1980-81", year <= "2017-18") %>%
  summarise(across(ends_with("_sales"), ~ sum(.x, na.rm = TRUE)))

sold %>% select(starts_with("la_")) %>% sum()   # all council sales
#> 1,882,682
sold$la_rtb_sales                               # Right to Buy alone
#> 1,843,801
sold %>% select(starts_with("ha_")) %>% sum()   # all housing association sales
#> 240,548
sold$ha_sitting_tenant_sales                    # to sitting tenants
#> 124,585
```

**4. "1.8 million properties in England were purchased under RTB between 1980/81 and 2013/14. The number of dwellings owned by local authorities in England declined from 5.1 million in 1980 to 1.7 million in 2014." (Cole et al., 2015).**

```r
sh_totals(rtb, variable = "rtb_sales") %>%
  filter(year >= "1980-81", year <= "2013-14") %>%
  summarise(sum(rtb_sales))
#> 1,793,166

hbt %>% filter(year %in% c("1980-81", "2013-14")) %>% select(year, local_authority)
#> 1980-81   5,118,000
#> 2013-14   1,668,772
```

**5. "£2.13 billion spent on temporary accommodation by local authorities in 2023-24" (National Audit Office, 2025).**

```r
sh_totals(finance, variable = "ta_gross") %>% filter(year == "2023-24")   # in thousands of pounds
#> 2,127,183
```

Sources, in alphabetical order:

- Cole, I., Green, S., McCarthy, L. and Pattison, B. (2015) *The Impact of the Existing Right to Buy and the Implications for the Proposed Extension of Right to Buy to Housing Associations*. CRESR, Sheffield Hallam University.
- MHCLG (2025) *Social housing lettings in England, tenants: April 2024 to March 2025*.
- National Audit Office (2025) *Local government financial sustainability*.
- Tunstall, B. (2020) *The Fall and Rise of Social Housing: 100 Years on 20 Estates*. Bristol: Policy Press, chapter 14.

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
