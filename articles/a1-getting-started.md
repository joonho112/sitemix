# Getting started with site-level proportions

Abstract

Estimate the proportion of students eligible for free or reduced-price
meals at each of 50 simulated pre-kindergarten sites. We plot each
percentage beside its standard error and check how many students
contributed to it.

At site S001 in our simulated pre-kindergarten data, one of nine
students was eligible for free or reduced-price meals (FRPM) in 2024.
What standard error should we report with that percentage, 11.1%?

The records in `prek_sim` do not describe actual children or programs.
See
[`?prek_sim`](https://joonho112.github.io/sitemix/reference/prek_sim.md)
for details of the simulation.

## Load the packages and the example data

We use dplyr to select rows and columns. The plots need ggplot2, so
install that package as well.

``` r

library(sitemix)
library(dplyr)

students <- prek_sim |>
  filter(year == 2024)
```

Each row gives one student’s FRPM eligibility (`frpm`) and enrollment in
three programs (`snap`, `wic`, `tanf`). A student can be in more than
one of these groups. The full data cover 2021–2025.

## Estimate the FRPM proportion

The indicator `frpm` is 1 for a student who is eligible and 0 otherwise.
The binomial model assumes that students’ eligibility indicators are
independent within a site and that each student there has the same
probability of eligibility. The probability can differ across sites.

``` r

est <- sm_estimate(students, family = "binomial", indicator = "frpm")

est |>
  select(site_id, n, theta_raw, se_raw) |>
  head(5)
#> # A tibble: 5 × 4
#>   site_id     n theta_raw se_raw
#>   <chr>   <int>     <dbl>  <dbl>
#> 1 S001        9     0.111  0.105
#> 2 S002       10     0.8    0.126
#> 3 S003        8     0.5    0.177
#> 4 S004       14     0.429  0.132
#> 5 S005        8     0.875  0.117
```

[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
finds the sites and years in columns named `site_id` and `year`. If
yours have other names, give both, the site first, as in
`id_cols = c("school", "cohort")`. The result calls them `site_id` and
`year` all the same. The year must be a whole number. If your data cover
one year and have no such column, add one.

The result has one row for each site. In the first row, `theta_raw` is
the observed proportion at S001, 1/9, and `n` is the number of students
with a recorded FRPM value. To report a percentage, multiply both
`theta_raw` and `se_raw` by 100. The estimated proportion is **11.1%
with a standard error (SE) of 10.5 percentage points**. With only nine
students, the SE is nearly as large as the estimate.

## Compare sites with a plot

[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md)
puts the percentage on the left and its SE on the right. We choose three
sites.

``` r

sm_plot_estimates(est, site_id = c("S001", "S031", "S037"))
```

![Dot plot with one row for each of three sites. S001 with 9 students
has an estimate of 11.1% and a standard error of 10.5 percentage points.
S031 with 12 students and S037 with 36 students both have an estimate of
58.3%. Their standard errors are 14.2 and 8.2 percentage
points.](a1-getting-started_files/figure-html/three-sites-1.png)

At S031 and at S037 the same percentage of students was eligible, 58.3%.
S037 has 36 students and S031 has 12, and so the SE at S037 is smaller
by a factor of \sqrt{3}: 8.2 instead of 14.2 percentage points.

Without `site_id`, the plot shows every site. Here we sort the 50 sites
by their estimates and add a bar that extends one SE to each side.

``` r

sm_plot_estimates(est, sort_by = "estimate", se_bars = TRUE)
```

![Dot plot of 50 sites sorted by the percentage of eligible students,
from 87.5% at the top to 11.1% at the bottom. Horizontal bars show one
standard error on each side. The right panel shows standard errors from
3.7 to 17.7 percentage points, with no clear relation to the order of
the sites.](a1-getting-started_files/figure-html/all-sites-1.png)

The estimates range from 11.1% to 87.5%. How much of this spread
reflects differences between the sites, and how much comes from
observing a few students at each? The highest estimate, at S005, comes
from eight students, and the lowest, at S001, from nine. We should not
read this figure as a ranking.

## What does the standard error describe?

The SE describes how much the percentage would vary across samples of
nine students from the population that S001 serves. Suppose we were
interested only in the nine students on this roster and knew each
student’s eligibility. We would still report 11.1%, but the sampling SE
for this complete roster would be zero. [Sampling uncertainty in
site-level
proportions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md)
explains how the population of interest enters the calculation.

The result also holds a second pair of columns, `theta_hat` and `se`,
for analyses on a transformed scale. By default this is the arcsine
square root of the proportion, and the column `estimate_scale` says so.
On this scale the approximate SE is 1/(2\sqrt{n}). It does not depend on
the proportion, which is convenient if the estimates go into a model for
many sites.

``` r

est |>
  filter(site_id == "S001") |>
  select(site_id, n, theta_raw, se_raw, theta_hat, se, estimate_scale)
#> # A tibble: 1 × 7
#>   site_id     n theta_raw se_raw theta_hat    se estimate_scale
#>   <chr>   <int>     <dbl>  <dbl>     <dbl> <dbl> <chr>         
#> 1 S001        9     0.111  0.105     0.340 0.167 arcsine
```

Pair `theta_raw` with `se_raw`, as in a report, and `theta_hat` with
`se`. The Value section of
[`?sm_estimate`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
describes all the columns.

## Check how many students each estimate uses

Did every record enter the calculation? How many of the 50 sites have
few students?
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
counts both.

``` r

check <- sm_diagnose(est, verbose = FALSE)

check |>
  select(n_original_input, n_original_complete,
         n_flag_small_n, n_flag_below_accountability) |>
  glimpse()
#> Rows: 1
#> Columns: 4
#> $ n_original_input            <int> 1544
#> $ n_original_complete         <int> 1544
#> $ n_flag_small_n              <int> 4
#> $ n_flag_below_accountability <int> 33
```

All 1,544 students have a recorded FRPM value. Four sites have fewer
than 10 students (`flag_small_n`) and 33 have fewer than 30
(`flag_below_accountability`). The four sites are among the 33.

``` r

est |>
  filter(flag_small_n) |>
  select(site_id, n, theta_raw, se_raw)
#> # A tibble: 4 × 4
#>   site_id     n theta_raw se_raw
#>   <chr>   <int>     <dbl>  <dbl>
#> 1 S001        9     0.111  0.105
#> 2 S003        8     0.5    0.177
#> 3 S005        8     0.875  0.117
#> 4 S007        9     0.222  0.139
```

The flags leave the estimates in place. Which of them to publish depends
on the reporting rules for the study.

Missing values can reduce a denominator. By default,
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
warns and leaves out a student whose value for the indicator is missing.
A site with no complete records for a year has no estimate. With
`na_action = "error"`, the call stops instead. [Checking estimates and
handling suppressed
data](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
shows how to find such sites and what else
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
reports.

## Continue with your own data

- For counts or a publisher’s CSV, [choose an input
  format](https://joonho112.github.io/sitemix/articles/a2-input-formats.md).
- For a proportion of 0 or 1, see the [binary indicator
  example](https://joonho112.github.io/sitemix/articles/a3-scenario-binomial.md).
  The [derivation of the standard
  errors](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
  explains the transformation.
- For several indicators, [distinguish overlapping indicators from
  mutually exclusive
  categories](https://joonho112.github.io/sitemix/articles/a4-multivariate-multinomial.md).
- For a subsequent analysis, [pair the estimates with their
  uncertainty](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md).
- For a complete analysis with sample text for a report, read the [case
  study](https://joonho112.github.io/sitemix/articles/a9-case-study-end-to-end.md).
