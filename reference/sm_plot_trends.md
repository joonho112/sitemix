# Plot estimates and standard errors by year

`sm_plot_trends()` draws the estimates for a few sites over time, with
the standard errors (SE) in a second row of panels. You can then judge
whether a change from one year to the next is large relative to the SEs.

## Usage

``` r
sm_plot_trends(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  show = c("both", "estimate", "se"),
  scale = c("percent", "estimate_scale"),
  se_bars = FALSE,
  max_sites = 6L
)
```

## Arguments

- x:

  A `sitemix_estimates` tibble from
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  or one of its wrappers. Plot it before you convert it to a data frame.

- site_id, year:

  Values to show. Each must match the column exactly. The panels follow
  the order of `site_id`. With `NULL` (default), all values are used. If
  a value you name has no row that matches the other choices, the call
  stops and names it.

- indicator:

  Up to three indicators. Each has its own color, symbol and line type.
  With `NULL` (default), all are shown in sorted order.

- show:

  `"both"` (default) for the estimates above and the standard errors
  below, or `"estimate"` or `"se"` for one row of panels.

- scale:

  `"percent"` (default) for percentages and percentage points, or
  `"estimate_scale"` for the scale named in the `estimate_scale` column
  of `x`, such as the arcsine scale.

- se_bars:

  If `TRUE`, draw one SE on each side of the estimate.

- max_sites:

  Largest number of sites to draw, one per panel. The default is `6L`.
  If you raise it, make the figure wider.

## Value

A `ggplot` object, as for
[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md).

## Details

**Reading a change.** The students at a site differ from year to year,
and so may the number of students. In the example, the proportion at
S001 rises from 11.1% in 2024 to 42.9% in 2025, but these come from 9
and 7 students and the SEs are 10.5 and 18.7 percentage points. The
figure describes the observed proportions. It does not test whether the
underlying rate changed.

**Error bars.** `se_bars = TRUE` adds a bar that runs one SE to each
side of the estimate. It is not a confidence interval, and it can extend
below 0% or above 100%.

**Lines and gaps.** A line joins two points that are one step apart,
where a step is the shortest interval between the years shown. With data
collected every other year, a line therefore joins 2021 and 2023. If a
site has no estimate for one of the years shown, its line has a gap.

**Withheld counts.** A site keeps its panel even if the publisher
withheld all its counts. A note gives the number of missing estimates.
If none of the selected sites has an estimate, the call stops.

## See also

[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md)
to compare sites in one year, or to list the years of one site with
their numbers of students.
[`vignette("a9-case-study-end-to-end", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a9-case-study-end-to-end.md)
uses the figure in a full analysis.

## Examples

``` r
library(sitemix)
est <- sm_estimate(prek_sim, family = "binomial", indicator = "frpm")
sites <- c("S001", "S031", "S037")
sm_plot_trends(est, site_id = sites)

sm_plot_trends(est, site_id = sites, show = "estimate", se_bars = TRUE)


# The same site, with the number of students in each year
sm_plot_estimates(est, site_id = "S001")
```
