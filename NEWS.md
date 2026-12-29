# socialhousingR 0.1.0

* First release. The entries below are the development versions that led to it.
* The case study worksheet and `sh_worksheet()` are left out of this release.
* `sh_map()` takes `shape = "hex"`, which draws a hexagon of the same size for each local authority, close to where it sits on the map, so that a London borough shows as clearly as a large rural district. The layout comes with the package and needs no download. It was made with the hexmap package by Mitchell O'Hara-Wild and Emi Tanaka.
* `sh_map()` takes `min_base`, one named number such as `c(council_stock = 1000)`. Places where that column is under the number are left grey and the caption says how many. It stops a rate on a handful of homes, such as a council whose one home is empty, from standing out.
* `sh_plot()` takes `rank = TRUE`, which draws one year as a dot for each place from the lowest figure to the highest, with the three highest named. With 30 places or fewer every place is named. `min_base` leaves places out of it in the same way.
* README: a "What's new" section near the top.

# socialhousingR 0.0.0.9038

* README: worked example 2 sorts the years to find the peak.

# socialhousingR 0.0.0.9037

* README: the worked examples add up with `sh_totals(variable = )`, the package's own way, in place of `dplyr::count(wt = )`.

# socialhousingR 0.0.0.9036

* `sh_map()` and `sh_plot()` take `summarise = "change"`, beside `"total"` and `"average"`. It gives the percentage change from the first of the `years` to the last, and the caption says so. A figure that is itself a percentage, such as a vacancy rate, changes in percentage points. A place needs a figure for both years.
* README: the total, average and change examples are one section, and the map of change in London's housing association homes is drawn with `summarise = "change"`. The worked examples are shorter.

# socialhousingR 0.0.0.9035

* The loaded `finance` table has a `class` column after `region` saying what kind of authority each row is: London Borough, Metropolitan District, Shire District, Unitary Authority, Shire County, Combined Authority or Greater London Authority. It is read from the code, since the outturn files spell the classes more than one way.
* County councils in the loaded `finance` table are named as such, for example "Somerset County Council", so that they are not taken for the unitary council of the same name.

# socialhousingR 0.0.0.9034

* README: worked examples 1 and 5 quote the line of the source they are matched to.

# socialhousingR 0.0.0.9033

* Every row of a loaded table by local authority now has a region. County councils that have been abolished, combined authorities, and the districts abolished in the 1990s that the supply file carries were without one.
* The loaded `rents` table has one row a year for the Isles of Scilly. Live table 704 gives a rent of nought under their present code for the years before 2009, beside the real figure under the old code; a nought is a blank and is left out.
* The loaded `rents` table no longer lists Bedford twice in 1996-97 and 1997-98. Live table 702 gives it under its old code and its new one with the same rent, and the code it had in those years is kept.
* The loaded `rtb` table begins in 1980-81. The two earlier years had no figure in any column.
* The loaded `finance` table puts the one North Yorkshire return for 2015-16 that is published under the code E10000022 with the county's own code, E10000023.
* The loaded `core` table no longer has the `notes` column, which the published table leaves empty.

# socialhousingR 0.0.0.9032

* README says how much `sh_load("all")` downloads (approximately 99 MB) and where the files are kept.
* README says why Right to Buy is in two places: LAHS has the sales by year, and live tables 691 and 692 add the quarters and the receipts.

# socialhousingR 0.0.0.9031

* README, worksheet and `?sh_load` say what a year given as a number means: the year the financial year begins in, so 2012 is 2012-13.
* README examples filter on `year`, such as `year >= "1980-81"`, in place of `year_start`.

# socialhousingR 0.0.0.9030

* `sh_plot()` draws one place with several variables in the same unit as one chart with a line for each variable. It used to draw a panel for each.
* `sh_plot(smooth = TRUE)` draws each line as a smooth curve through its figures, without the points. The curve passes through every figure and does not overshoot between them.
* A long legend is set in three columns so that it is not cut off.
* The loaded `hbt` table has one row a year. For 1970-71, 1980-81 and 1990-91 the source has a December figure and a census figure the next April, and the later one is kept.
* A chart or map that leaves places out names them in its caption, for example "Leaving out Hackney and Islington." The title and subtitle no longer say how many were left out.
* README: the tenure example starts from `sh_plot()` and uses `year`.

# socialhousingR 0.0.0.9029

* `sh_map()` and `sh_plot()` have a `summarise` argument for several years at once: `"total"` adds them up and `"average"` gives the yearly average. `sh_map()` takes `years` for the period and shades each place by the one figure. `sh_plot()` draws a bar for each place. Councils that have since merged are counted together. A total needs a figure for every year, an average uses the years there are, and a rent or a rate can be averaged but not added.

# socialhousingR 0.0.0.9028

* The argument that names what to plot, map, total or compare is now `variable`, in `sh_plot()`, `sh_map()`, `sh_totals()` and `sh_compare()`. It was `measure`. The old name still works and says once that it has changed.
* Examples in the README, vignettes, worksheet and help pages use `variable`.

# socialhousingR 0.0.0.9027

* `sh_plot()` and `sh_map()` on a table of many columns, with no `measure`, now say plainly to name the column to plot, give examples from the table and point to `sh_find()`.
* README: the by-hand examples carry the same caption as the shortcut, and the example of choosing places plots London without two boroughs.

# socialhousingR 0.0.0.9026

* Every table from `sh_load()` now has one name for each area code and one row for each place and period. Two spellings of a council had split rows in `supply` (Bristol, Kingston upon Hull) and `rents` (Bournemouth, Christchurch and Poole), and `rsh` spelled one council two ways.
* The loaded `finance` table keeps only the bodies that spend on housing. Police, fire, national park and waste bodies file the same returns with nothing under housing and are left out, as are the county councils and combined authorities that have never reported a housing figure. Totals are unchanged.
* Loaded tables leave out a place and period with no figure at all, such as a council after it was abolished in `ha_homes`.
* County councils and the Greater London Authority have a `region`.
* The quarterly columns of `sh_rtb()` are described in `sh_notes()`.
* A test runs the same checks on every loaded table, on published and latest boundaries.

# socialhousingR 0.0.0.9025

* Tables from `sh_load()` by local authority have a `region` column after `la_name`.
* `sh_housing_finance()` gives each area code one name. Capital outturn for 2015-16 to 2017-18 had the code, or a nought, where the name should be, and other years spelled some names differently. In the loaded `finance` table this had split 2,623 council-years across two rows; each now has one.

# socialhousingR 0.0.0.9024

* README: the chart of homes sold and built is drawn like the others, with points on the lines, and its figure uses the same typeface. The by-hand examples name the years to label on the axis.

# socialhousingR 0.0.0.9023

* README: the by-hand examples are shorter. They plot against the `year` column and write the styling out in full, with no helper objects. The chart of homes sold and built is drawn the same way.

# socialhousingR 0.0.0.9022

* `sh_load()` now gives every table the same shape: a row for each place and period and a column for each variable. `finance`, `supply`, `sales`, `ha_homes`, `hbt` and `rents` used to have one figure to a row. `finance` has a column for each measure, `supply` for each activity, landlord and tenure (`completions_la_social_rent`), `sales` for each landlord and scheme (`la_rtb_sales`), `rents` has `council_rent` and `ha_rent`, `ha_homes` has `ha_homes` and `hbt` a column for each tenure. The readers (`sh_supply()` and the rest) are unchanged.
* The loaded `supply` table has a row for every council and year, with 0 where nothing was built.
* A loaded table still names its source on a chart or map after `dplyr` has dropped what it carries.
* `sh_plot(value = "value_real")` on a table from `sh_totals()` is titled after the measure.
* README and worksheet examples use the new columns.

# socialhousingR 0.0.0.9021

* README: the by-hand version of each example now draws the same chart or map as the shortcut, with the same colours, labels and source line.

# socialhousingR 0.0.0.9020

* README: the real-terms example links to HM Treasury's GDP deflators and says how a figure is deflated.

# socialhousingR 0.0.0.9019

* README: the first `sh_load()` block starts with `library(socialhousingR)`.
* README, DESCRIPTION and the introduction say where each part of the finance series starts: capital in 2000-01, spending in 2007-08, the Housing Revenue Account in 2012-13.

# socialhousingR 0.0.0.9018

* README: under each shortcut example, the same result worked out by hand from the loaded table with `dplyr` and `ggplot2`.

# socialhousingR 0.0.0.9017

* Worksheet: Scenario 1 prints the first 25 column names of `lahs`, since the table has more than 600.

# socialhousingR 0.0.0.9016

* Worksheet: Scenario 4 is called Plots, and Scenario 1 prints every column name of `lahs`.

# socialhousingR 0.0.0.9015

* `sh_plot()` and `sh_map()` have a `cite` argument. Every chart and map cites its source underneath by default. `cite = FALSE` leaves the caption off so you can write your own.

# socialhousingR 0.0.0.9014

* Quarterly Right to Buy on latest boundaries, 2006-07 and 2007-08: where LAHS has no sales figure and records a council stock of zero, or of fewer than 100 homes, an empty cell is counted as none. These are assumptions, so every figure that rests on one is flagged `[assumed zero]`, `sh_rtb_quarterly()` has a `flag` column, and the console gives the count. England's total on latest boundaries now equals the published one in every year.
* The worksheet calls its parts scenarios.

# socialhousingR 0.0.0.9013

* Quarterly Right to Buy on latest boundaries (`sh_rtb_quarterly()`, `sh_rtb()`, live tables 691 and 692): an empty cell is counted as none where LAHS records no Right to Buy sales by that council in that year, as it does for councils that had transferred their homes. Any other empty cell stays `NA`. From 2008-09 England's total on latest boundaries now equals the published one (10,575 in 2019-20). For 2006-07 and 2007-08 LAHS has no figure for about 120 councils, so those two years still fall short.

# socialhousingR 0.0.0.9012

* Worksheet: the Hausman test is no longer read as showing council levels are unrelated to building. The within-between model is the check, and it finds they are related (difference 0.68, standard error 0.33). The two-way slope is given with its confidence interval and described as no detectable link. `latest` is created before its first use, the lagged model uses `plm::lag()`, and the random slope coefficients are printed.

# socialhousingR 0.0.0.9011

* The worksheet is now a case study told in scenes. It works from loaded tables, shows the reader function for each as a shortcut, states what each model assumes, adds the F tests for council and year effects and the Hausman test, and lists the tests and packages used with references.

# socialhousingR 0.0.0.9010

* New worksheet, from loading a table to fixed effects and multilevel models, with a task at the end of each part. `sh_worksheet()` gives its path or copies it to a folder.

# socialhousingR 0.0.0.9009

* A chart in real terms says which year's prices it is in, for example "TA gross (real terms, 2025-26 prices)".
* The README chart of temporary accommodation spending is in real terms, with `sh_deflate()` in the code.

# socialhousingR 0.0.0.9008

* Charts and maps keep their source line after 'dplyr' has been used on a table. `group_by()` with `mutate()` drops what a table carries, so the source is then worked out from what the table holds. Tables joined from two files, such as `sh_rents()`, now name both.

# socialhousingR 0.0.0.9007

* A map of change puts the middle colour at zero: with the default colours, blue is a fall, white no change and red a rise. Maps of values that are all above zero are unchanged.
* The README has a "How to load" section and a map of the change in housing association homes in London, 2010 to 2025.

# socialhousingR 0.0.0.9006

* The README examples and the five worked examples all start from loaded tables, and now include homes by tenure (`hbt`), rents (`rents`) and housing finance (`finance`).
* `sh_load("finance")` loads every authority, so its totals match the published national figures.
* Charts of money in thousands of pounds (the finance series, and LAHS sale prices and discounts) now say "£ thousand" on the axis. They said "£" before.

# socialhousingR 0.0.0.9005

* The README starts from loaded tables: `sh_load(c("lahs", "supply", "sales"))`, then ordinary `dplyr` on `lahs`, `supply` and `sales`.
* New `sh_rtb()` puts Right to Buy in one table, one row for each council and year: the annual LAHS figures with the quarterly sales and receipts (live tables 691 and 692) in columns beside them. `sh_rtb("quarterly")` gives the quarterly tables alone. `sh_load("rtb")` loads it, in place of `rtb_quarterly`.
* `sh_totals()` has a `measure` argument, so the full LAHS table can be totalled: `sh_totals(lahs, measure = "rtb_sales")`.
* `sh_load("supply")` now carries the landlord and both starts and completions.

# socialhousingR 0.0.0.9004

* New `sh_load()` puts some or all of the tables in your workspace to look through: `sh_load()` lists them, `sh_load(c("lahs", "sales"))` loads two and `sh_load("all")` loads every one. A table that cannot be read is skipped and named.

# socialhousingR 0.0.0.9003

* The maintainer's address in `DESCRIPTION` is neftalem.emanuel@nuffield.ox.ac.uk.
* The help for `sh_rtb_quarterly()` says what an empty cell means. A council that gave no figure is `NA`, not zero, so a merged area holding it is `NA` on latest boundaries. For England's total use `geography = "as_published"`.

# socialhousingR 0.0.0.9002

## Fixes from the practicality review of 11 December 2026

* One code per place. With `geography = "latest"`, `sh_supply()`, `sh_sales()` and the maps now give Barnsley and Sheffield their current codes (E08000038, E08000039) and add the 2023 mergers up, as `sh_lahs()` and `sh_housing_finance()` already did. A join between sources no longer loses either council. `sh_rsh()` has a `geography` argument for the same purpose.
* `sh_rtb_quarterly()` and the other live tables on latest boundaries no longer return `NA` for an area because the table has an empty row for a council that did not exist yet.
* `sh_supply(complete = TRUE)` adds a row of zero for every authority, year and category with no homes. The published file has a row only where something was built.
* 'readxl' is installed with the package, so the Excel sources work after a plain install.
* `sh_find()` leads with the measure most people mean. "social rent homes built" starts with `sh_supply(tenure = "social rent")` and "council rent" with `sh_rents("local_authority")`. Counts of homes not reported to Homes England come last. The catalogue points to `sh_hbt()`, `sh_ha_homes()`, `sh_rents()` and `sh_rtb_quarterly()`.
* One word for each thing. `sh_compare()` takes `la`, like the readers, and `sh_supply()` says `landlord` for the argument, the `by` value and the column. `authorities` and `provider` still work.
* The guide and the help for `sh_notes()` say that after a join the source line and the notes describe the first table only.

# socialhousingR 0.0.0.9001

* The version is now 0.0.0.9001, dated 11 December 2026, so `library(socialhousingR)` tells the code before and after the red team apart.
* A cell of text in a LAHS column of numbers is reported in the console in both layouts, and whether a column is numbers is decided on the whole column, not on the years asked for.
* The catalogue gives the right first year for the finance measures: 2012-13 for the Housing Revenue Account lines, 2008-09 for homelessness, temporary accommodation and bed and breakfast.
* Two shortcuts with plain names: `sh_hbt()` for homes by tenure in England (live table 104) and `sh_ha_homes()` for housing association homes by area (live table 115). `sh_live_table(104)` and `sh_live_table(115)` still work.
* The README shows five published figures reproduced with code, three of them from academic work, with sources listed in alphabetical order.

## Fixes from the red team of 11 December 2026

Wrong numbers or lost files:

* **Boundaries of a year follow two-step mergers.** With `geography` set to 2019, 2020, 2021 or 2022, Taunton Deane and West Somerset were left apart instead of going into Somerset West and Taunton. `la_lookup.csv` has a new `next_code` column and the package follows it a merger at a time.
* **Averages and rates are never added up.** Every measure in the catalogue now says whether it can be added (`additive` in `measures.csv`), and this is looked up by code as well as by name. `sh_totals()` no longer sums `g1a` (relet days) or `h14a` (rent collection rate), and `geography = "latest"` or a year leaves such measures `NA` for merged authorities, flagged `[not additive]`, and names them in the console on every call. Total sale prices, which are sums, can now be totalled.
* **`sh_cache_clear()` deletes only the package's own files.** Other files in the folder named by `options(socialhousingR.cache_dir = )` are left alone, the folder of annual finance workbooks is cleared, and the function asks first when R is used interactively. `sh_cache_info()` lists the same files.

Misleading output:

* Worked example 2 (Shelter's 119 years) runs as written.
* The examples that rank councils by vacancy rate keep those with 500 homes or more.
* `sh_housing_finance()` on merged boundaries returns `NA`, flagged `[incomplete]` in a new `flag` column, when a former authority has no figure, and warns. It handles a year in `geography` the same way.
* `sh_totals()` on a wide table with several measures counts the authorities behind each one (`authorities_council_stock`, `authorities_waiting_list`). A table with one measure keeps `authorities`.
* `sh_compare()` reads place names as `sh_areas()` does: "Hull" is Kingston upon Hull, and punctuation is ignored.
* A download that is not a data file (a Wi-Fi sign-in page, an error page) is not kept. Layout errors now say to check the file or use `refresh = TRUE` before suggesting the publisher changed something.

Smaller things:

* `sh_stock()` and `sh_waiting_lists()` date LAHS counts at 1 April up to 2017-18 and at 31 March from 2018-19.
* A measure asked for twice comes back once. `years = "2015-17"` is refused, and years that are not in the file are named.
* A calculated measure asked for before it starts says when it starts. `sh_deflate()` and `sh_per_person()` warn about years and populations they cannot read.
* One stray cell of text no longer turns a column of numbers into text; the cell is flagged `[text]`.
* The monthly source check commits new links only when every file could be found and read.

# socialhousingR 0.0.0.9000

* `sh_rtb_quarterly()` puts quarterly Right to Buy sales (live table 691) and receipts (live table 692) side by side, with the receipt per sale.

* Maps are drawn from blue (lowest) through white to red (highest) by default. `colours = "viridis"` gives the earlier colour-blind-safe scale.

* `library(socialhousingR)` now says which version is loaded and the date it was released.

* **Live tables 116 and 600 are no longer read.** LAHS holds the same council stock and waiting list counts for every authority and year, so `sh_stock("local_authority")` and `sh_waiting_lists()` now read LAHS and return it in the same long layout as before. `sh_live_table(116)` and `sh_live_table(600)` stop with a message naming the replacement. The newest year now arrives when the LAHS open data is updated.

* An empty pair of quotes lists what a source holds: `sh_lahs("")`, `sh_rsh("")`, `sh_core("")`, `sh_live_table("")`, `sh_housing_finance("")` and `sh_define("")`.

* **Housing association rent measures say which rent they are.** `ha_rent_net` is now `ha_social_rent_net`, and likewise `ha_social_rent_gross`, `ha_social_rent_formula`, `ha_social_rent_units` and `ha_social_service_charge`. Supported housing follows the same pattern (`ha_supported_social_rent_net`). Affordable Rent is `ha_affordable_rent_gross`, because the Regulator publishes it gross only. The old names still work when asking for a measure.

* **Year columns have changed.** `year` is now the financial year in full, such as `"1982-83"`. Two new columns give it as numbers: `year_start` (1982) and `year_end` (1983). `year_label` has gone, and what was the number in `year` is now in `year_start`. Code that used `x$year == 2023` needs `x$year_start == 2023` or `x$year == "2023-24"`. The `years` and `year` arguments take either form.

* `sh_map()` takes `colours`, for example `colours = c("blue", "red")`.

* A minus sign leaves places out: `sh_areas(x, la = -c("Hackney", "Islington"))`. It works for `region`, `county` and `combined_authority` too, and in `sh_plot()` and `sh_map()`.
* `sh_totals(by = "la")` works on every table that has local authorities, and keeps averages and rates when there is nothing to add up.

* `sh_totals(by = "la")` keeps one row for each local authority and period.
* `sh_plot()` gives up to twelve lines their own colour and a legend, so the nine regions can be told apart.

* The repository is public. The README is now a short start page; the detail moved to `vignette("guide")`.
* `citation("socialhousingR")` gives a citation for the package.

* First skeleton: `sh_lahs()`, `sh_la_lookup()`, `sh_dictionary()`,
  `sh_define()`, `sh_sources()`, `sh_cite()` and cache helpers.
* England only. Revenue and capital outturn, regulator returns and CORE
  are listed in `sh_sources()` as planned.
* `sh_revenue()` reads the Revenue Outturn multi-year data set (2017-18
  onwards), including Housing Revenue Account lines on form RO4.
* `sh_dictionary()` reads the LAHS and revenue outturn dictionaries.
* `sh_lahs()` gains `drop` to leave out empty rows in long format.
* `sh_la_lookup()` now ships with the package.
* `sh_capital()` reads the capital outturn time series (2018-19 onwards).
* Long format now leaves out "not applicable" rows by default; use
  `drop = "none"` to keep them.
* `sh_ro4_annual()` reads annual RO4 workbooks from before 2017-18.
* `sh_cor_annual()` reads annual capital outturn workbooks from before 2018-19.
* `sh_housing_finance()` joins annual workbooks to the modern revenue and
  capital data for twelve headline measures; `sh_finance_concepts()` lists them.
* `sh_compare()` lays out one measure for chosen authorities, year by year.
* `sh_housing_finance()` gains homelessness, temporary accommodation and bed
  and breakfast spending, built from component lines back to 2008-09.
* `sh_live_table()` and `sh_live_tables()`: housing live tables by local
  authority. Housing association stock from 1997 (Table 115), council
  stock from 1979 (116), waiting lists from 1987 (600), council and
  housing association rents from the 1990s (702, 704) and Right to Buy
  sales and receipts by quarter (691, 692), the first sources finer than
  annual.
* `sh_sales()`: social housing sales and demolitions open data from
  1980-81, with council and housing association disposals kept apart.
* `sh_housing_finance()` now reads the 2000-01 to 2006-07 capital outturn
  workbooks, taking the housing capital series back to 2000-01.
* `sh_housing_finance()` and `sh_finance_concepts()` gain a `scope`
  column saying whether a measure is social housing.
* `data-raw/download_history.R` fetches the files for the above.
* Fixed: temporary accommodation totals from 2020-21 left out hostels.
* `sh_deflate()` and `sh_deflators()`: put money in real terms with HM
  Treasury's GDP deflator (1955-56 to 2025-26, October 2026 release).
* Names. Long tables now use `measure` (what you asked for) and `code`
  (the publisher's code) in place of `variable` and `concept`; the
  argument is `measures` throughout. About 40 common variables have
  plain names, so `sh_lahs("waiting_list")` works. Finance measures have
  short names (`ta_gross`, `gf_housing_net`); the old names still work.
  `sh_finance_concepts()` is now `sh_finance_measures()`.
* `sh_find()` searches every source for a measure by words.
* `sh_stock()`, `sh_rents()` and `sh_waiting_lists()` return topics
  without needing live table numbers.
* Speed. `sh_housing_finance()` takes earlier years from a series shipped
  with the package, so the old workbooks are no longer needed and all
  measures load in seconds. Large CSV files are read with `data.table`
  when it is installed, both outturn files stay in memory, and only the
  requested columns are processed.
* `sh_housing_finance()` gains `authorities = "all"` to count county
  councils as well as housing authorities.
* `sh_per_person()` divides by a population table you supply.
* Tests now compare the shipped series with published national totals.
* Arguments are now checked before any file is read: `years` accepts
  starting years or labels such as `"2015-16"` and refuses anything else,
  measure names must be text, and `file` must be one existing, non-empty file.
* Asking for years outside the data now stops with the same error in every
  reader, where some used to return an empty table.
* `sh_live_table()` stops when `file` is a different live table from the
  one asked for, and warns when totals for current authorities are incomplete.
* `sh_cor_annual()` stops when given a revenue outturn workbook.
* `sh_sales()` gives sales with no local authority an `NA` code and the
  name "Unknown local authority".
* `sh_deflate()` accepts `base_year` as a label and warns when the data
  has already been deflated. `sh_per_person()` refuses a population of zero.
* Files that cannot be read now give one clear error of class
  `socialhousingR_unreadable_file`.
* `sh_plot()` draws a measure over time for chosen authorities and
  `sh_map()` maps it for one year. Both return `ggplot` objects.
* `sh_areas()` filters any table by local authority or region, and
  `sh_regions()` lists the regions. `sh_la_lookup()` gains `region_code`
  and `region_name`.
* `sh_boundaries()` downloads local authority and region boundaries from
  the Office for National Statistics.
* `sh_housing_finance()` gains a `source_file` column naming the published
  file each figure was read from, and `annual_files = "download"`.
* `sh_finance_workbooks()` lists the 51 annual workbooks behind the
  earlier years with their links and GOV.UK pages, and can download them.
* Every LAHS variable and every housing line of the revenue and capital
  outturn data now has a plain name, built from the publisher's
  description. Asking for everything returns plain names; `names = "code"`
  returns the publisher's codes.
* `sh_notes()` gives the meaning of each measure in a table with the
  publisher's code in brackets.
* Tables print a `Source` line, such as `LAHS (a1a, cc1a)` or
  `Live Table 600`. `sh_compare()`, `sh_plot()` and `sh_map()` say the
  same in the console, and plots carry it in their caption.
* Plain names are shorter. None is longer than 40 characters (the longest
  was 91) and related measures share a pattern, such as
  `vacant_under_6wk_temp_unavailable` and `social_rent_starts_council_no_dev`.
  The full wording is unchanged in `sh_notes()`, and codes work as before.
* New: 31 totals and rates worked out from published LAHS figures, asked
  for by name in `sh_lahs()` (for example `vacant_unavailable_all`,
  `vacancy_rate`, `rtb_average_discount`, `newbuild_all`,
  `hra_net_change`). `sh_aggregates()` lists them with the formula and
  method for each, `sh_notes()` gives the same for a table, and the
  source line names the codes they were calculated from. A result is
  missing whenever a figure it needs is missing.
* `vacancy_rate` now goes back to 1979-80. It divides vacant council homes
  in the area by council homes in the area, the two counts the return has
  always had. The rate on homes owned (2011-12 onwards) is kept as
  `vacancy_rate_owned`.
* The Local Authority Housing Statistics are now the first port of call.
  `sh_find()` lists them ahead of the live tables (the finance series
  still leads for money) and has a `see_also` column saying when another
  source is the better choice. Each live table says whether LAHS has the
  measure for longer (`sh_live_tables()$lahs`, and once per session when
  a table is read). The README has a "Which source to use" section.
* `sh_find()` matches whole-word starts, so "rent" no longer finds
  "current".
* Easier to use without knowing the data. Measure names can be typed
  loosely (`"council stock"`), unknown names come back with the closest
  matches and a search to run, `sh_find()` understands everyday words
  ("empty", "council", "sold") and shows the closest matches when nothing
  has every word, place names ignore punctuation and prefer whole-word
  matches (`"St Helens"`, `"Hull"`), and `sh_plot()` draws every measure
  in a small table without being told which.
* `sh_lahs()` says when a result includes returns the authority saved or
  did not submit, which the file still carries some figures for.
* New: `sh_supply()` reads the affordable housing supply open data
  (completions and starts by area from 1991-92, by tenure, provider,
  new build or acquisition, and funding).
* New: `sh_rsh()` reads the Regulator of Social Housing's local
  authority trend workbook: housing association stock by type, Decent
  Homes failures, rents, sales and empty homes for each area at 31 March
  from 2017. `sh_rsh_measures()` lists the 33 measures.
* New: `sh_core()` and `sh_core_tables()` read the CORE summary tables
  on new social housing lettings (England).
* New: `county` and `combined_authority` in `sh_areas()`, `sh_plot()`
  and `sh_map()`, with `sh_counties()` and `sh_combined_authorities()`.
* Every download has been run on a Windows machine (R 4.4.2).
* `geography` now takes a year. `geography = 2015` puts every figure on
  the local authority boundaries in place in 2015-16; `"latest"` uses
  the newest held; a year newer than those falls back to the latest and
  says so. `"current"` still works and means `"latest"`.
* Every help page now has examples that run on real figures. The package
  ships samples for London (`sh_example()`), and
  the examples that need the full data run when you call `example()`.
* Maps and plots have a plain title, the place and year, the unit, and a
  short caption giving what the figure is and its source.
* One function per source. `sh_live_table()`, `sh_rsh()` and `sh_core()`
  with nothing asked for now list what they can read, and
  `sh_live_tables()`, `sh_rsh_measures()` and `sh_core_tables()` are
  gone. `sh_rsh("all")` returns every measure.
* The examples on each help page now follow published figures: Right to
  Buy sales against Tunstall (2020) and Cole and others (2015) in
  `sh_sales()`, waiting lists after the Localism Act 2011 in `sh_lahs()`,
  `sh_waiting_lists()`, `sh_regions()` and `sh_counties()`, the four
  years of rent cuts in `sh_rsh()` and `sh_rents()`, lettings in
  `sh_core()`, and National Audit Office spending on temporary
  accommodation in `sh_housing_finance()`.
* `?sh_worked_examples` gains five scenarios from academic work, eleven
  in all, including a Right to Buy exposure measure by authority.
* The LAHS sample now covers all 33 London authorities, so London figures
  can be reproduced without a download.

* `la` takes local authorities only; a county or region named there is
  explained. `county = "London"` means Inner and Outer London together.
  `sh_areas()` with nothing asked for lists the regions, counties and
  combined authorities, and `sh_counties()` and
  `sh_combined_authorities()` are gone.
* Examples on the help pages are plain calls on the full data. The
  bundled samples (`sh_example()`) are for working offline.
* New: `sh_checks()` lists figures that fail a plausibility check (rates
  outside 0 to 100, very small bases, two counts that disagree, council
  stock that doubles or halves in a year). Reading a worked-out rate
  says when a result holds some. Published figures are never changed.
* New: `sh_totals()` adds authorities up for England or by region,
  county or combined authority, and refuses to add averages.
* New: `sh_update()` finds newer releases of the files you hold and
  fetches them. Links are found through each source's GOV.UK collection,
  so a new year's page is picked up without a new version of the
  package; the list of pages is also read from GitHub; and a cached file
  more than a month old triggers a check for a newer one.
* New: `sh_rsh(level = "landlord")` gives housing association stock for
  each landlord in each area, from the Regulator's geographic look-up
  tool.
* `sh_housing_finance()` with nothing asked for lists the measures, and
  `sh_finance_measures()`, `sh_finance_concepts()` and `sh_regions()`
  are gone (`sh_areas()` lists the regions).
* A getting-started article, `vignette("socialhousingR")`, which builds
  without a download.
* The warning about a finance measure matching more than one column now
  names the measure and year. It only ever arose from a test fixture;
  the real files give no duplicates.
* The gap between summed council stock in 1980 and national estimates is
  explained: the returns are complete, but hold only each district's own
  homes.
* `sh_rsh(level = "landlord")` now gives stock for each year from
  2019-20 (`years = 2019:2025`) and general needs rents for the latest
  year. Weighted by homes, the landlord rents give the Regulator's
  England average exactly.
* `sh_live_table(104)` reads the national dwelling stock series by
  tenure. It settles the gap in early council stock: the sum of
  authorities is below the national series before 1991 (6.3% in 1980)
  and matches it from 1991, the year the national table first shows
  other public sector homes separately.
* `sh_checks()` takes its thresholds as arguments (`high_rate`,
  `count_gap`, `stock_jump`, `min_stock`).
* The check for new releases on GitHub runs monthly.
