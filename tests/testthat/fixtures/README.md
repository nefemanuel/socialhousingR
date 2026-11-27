`sample_lahs.csv` copies the column layout of the LAHS open data file
(identifying columns, `Year` as "2021-22", bracketed missing-value
markers). The numbers are invented for testing and are not real returns.

`sample_revenue.csv` and `sample_revenue_metadata.ods` copy the layout of the
Revenue Outturn multi-year data set and its metadata file. The numbers are
invented.

Files here whose names start with `LAHS_` or `Revenue_Outturn` are real
published files used for local checks. They are left out of the built
package and out of git. R ignores case when it applies that rule, which is
why the invented samples are named `sample_*`.

`sample_capital.csv` and `sample_capital_metadata.ods` copy the layout of the
capital outturn time series and its metadata file, with invented numbers.
Real files starting `Capital_time_series` or `Metadata_COR`, and any `.xls`
or `.xlsx` files, are also left out of the built package and out of git.

`sample_ro4_*.xlsx` copy the three layouts found in the annual RO4 workbooks
(2008-09, 2012-13 and 2016-17), with invented numbers.

`sample_cor*.xlsx` copy three layouts found in the annual capital outturn
workbooks (COR1 and COR4 for 2007-08, COR A1 for 2017-18), with invented
numbers.

`sample_revenue_homelessness.csv` has a few homelessness lines from either
side of the 2020-21 change of layout, with invented numbers.
