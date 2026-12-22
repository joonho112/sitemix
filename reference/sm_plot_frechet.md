# Plot the range of covariances that published counts allow

`sm_plot_frechet()` draws the pairwise results of
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md).
Each row is a site, and the line runs from the smallest to the largest
covariance.

## Usage

``` r
sm_plot_frechet(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  show_names = NULL
)
```

## Arguments

- x:

  The result of
  [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md).

- site_id, year:

  Values to show. Each must match the column exactly. With `NULL`
  (default), all values are used.

- indicator:

  Indicators to show. Both members of a pair must be named. With `NULL`
  (default), every pair has its own panel.

- show_names:

  `TRUE` or `FALSE` to write the names of the sites. With `NULL`
  (default), names appear for up to 30 rows. More than three pairs need
  a second row of panels, and each row of panels lists the sites again.

## Value

A `ggplot` object, as for
[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md).

## Details

**What do two published counts tell us?** Suppose a school reports that
one of its nine students is eligible for free or reduced-price meals and
two are enrolled in SNAP. Zero or one student can be in both groups. At
S001 in the example, the covariance of the two proportions therefore
lies between -0.0027 and 0.0096. With more students, the range is
generally narrower. A line that crosses the dashed line at zero says
that the counts do not even determine the sign.

**Bounds and sensitivity ranges.** With `population_regime = "d1a"`,
both counts describe the same students, and the two ends are bounds for
those counts. They are drawn as solid blue lines. With
`population_regime = "d1b"`, the counts may describe different students.
Each end is then the product of the two standard errors and the smallest
or largest correlation that the two proportions allow. That correlation
reaches 1 only if the proportions are equal, and -1 only if they add
to 1. This is a sensitivity analysis and not a bound, and the lines are
dashed and orange. Neither is a confidence interval.

**Single points.** If one of the proportions is 0% or 100%, a range
shrinks to a point at zero. For the same students, the covariance of the
observed proportions then is zero. For different students, the
correlation is undefined and the package uses zero in its place. A range
of the second kind also shrinks to zero if one of the standard errors is
0. Notes under the figure say which applies.

**Matrices for sensitivity analysis.** For three or more indicators, the
envelope also holds full matrices adjusted to be positive semidefinite.
The figure does not show them. It uses only `raw_pairwise_intervals`.

## See also

[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
for the calculation and its conditions.
[`sm_plot_covariance()`](https://joonho112.github.io/sitemix/reference/sm_plot_covariance.md)
shows a covariance estimated from the records.
[`vignette("a7-variance-smoothing-and-frechet", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
gives a worked example.

## Examples

``` r
library(sitemix)
counts <- readRDS(
  system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
)
published <- subset(
  counts,
  year == 2024,
  select = c(site_id, year, n_jt, c_jt_frpm, c_jt_snap)
)
# Students, those eligible for meals, and those enrolled in SNAP
head(published, 3)
#> # A tibble: 3 × 5
#>   site_id  year  n_jt c_jt_frpm c_jt_snap
#>   <chr>   <int> <int>     <int>     <int>
#> 1 S001     2024     9         1         2
#> 2 S002     2024    10         8         7
#> 3 S003     2024     8         4         1

# The counts leave out how many students are in both groups. The call warns
# that it sets the covariances to zero.
est <- sm_estimate_from_aggregates(
  published,
  family = "multivariate",
  sampling_relation = "same_units",
  vjt = TRUE
)
envelope <- sm_frechet_envelope(est, population_regime = "d1a")
sm_plot_frechet(envelope, site_id = c("S001", "S031", "S037"))


# All 50 sites
sm_plot_frechet(envelope)
```
