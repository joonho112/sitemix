# Plot smoothed against original standard errors

`sm_plot_smoothing()` compares the standard errors (SE) before and after
[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md).
Points above the dashed line are SEs that the variance model raised.
Points below it are SEs that the model lowered.

## Usage

``` r
sm_plot_smoothing(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  label_sites = NULL
)
```

## Arguments

- x:

  The result of
  [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md).
  The fit must have been completed. If it was skipped, the call stops
  and tells you where to find the reason.

- site_id, year, indicator:

  Values to show. Each must match the column exactly. With `NULL`
  (default), all values are used. If a value you name has no row that
  matches the other choices, the call stops and names it. At least one
  of the selected rows must have entered the variance model.

- label_sites:

  Sites to name in the figure. “S004 (+1)” marks a point that S004
  shares with one other estimate.

## Value

A `ggplot` object, as for
[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md).
The axes are in percentage points if the smoothed SEs describe
proportions, and on the transformed scale otherwise.

## Details

**Which SEs change most?** The model predicts the SE from the number of
students. In the example, S003 and S005 each have eight students, and so
both receive a smoothed SE of 16.0 percentage points. The original SEs
were 17.7 at S003, where half of the students are eligible, and 11.7 at
S005, where seven of eight are. The model has removed the part of the SE
that depends on the proportion. The figure shows the size of each
change. It cannot show whether the smoothed SEs are more accurate.

**Arcsine scale.** By default,
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
puts the estimates on the arcsine scale (`vst = "arcsine"`). Without a
finite population correction, the approximate SE there already depends
on `n` alone, and the points lie on the dashed line. The example uses
`vst = "none"`, which keeps the proportions. Sites of the same size then
have different SEs.

**Estimates outside the model.** With `scope = "tier2"`, only sites with
11 to 29 students enter the model. An SE of 0 never does. The SEs left
out do not change, and their symbols are open. This says nothing about
the quality of the data at those sites.

**More than one fit.** The figure describes the latest fit. If the SEs
had already been replaced by an earlier one, the horizontal axis reads
“Standard error before the latest fit”.

## See also

[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
for the models and the rows they use.
[`vignette("a7-variance-smoothing-and-frechet", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
gives a worked example.

## Examples

``` r
library(sitemix)
est <- sm_estimate(
  subset(prek_sim, year == 2024),
  family = "binomial",
  indicator = "frpm",
  vst = "none"
)
smoothed <- sm_smooth_variance(est)
sm_plot_smoothing(smoothed, label_sites = c("S003", "S005"))
```
