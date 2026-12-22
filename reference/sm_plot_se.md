# Plot standard errors against the number of students

`sm_plot_se()` draws the standard error (SE) of each estimate against
the number of students it is based on. Color and shape show which
estimates fall below the sample-size thresholds chosen when `x` was
estimated.

## Usage

``` r
sm_plot_se(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  scale = c("percent", "estimate_scale"),
  label_sites = NULL
)
```

## Arguments

- x:

  A `sitemix_estimates` tibble from
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  or one of its wrappers. Plot it before you convert it to a data frame.

- site_id, year, indicator:

  Values to show, in the order you want them. Each must match the column
  exactly. With `NULL` (default), all values are shown in sorted order.
  If a value you name has no row that matches the other choices, the
  call stops and names it.

- scale:

  `"percent"` (default) for percentages and percentage points, or
  `"estimate_scale"` for the scale named in the `estimate_scale` column
  of `x`, such as the arcsine scale.

- label_sites:

  Sites to name in the figure. Their symbols get a dark ring. With
  several years, a site is named once for each year. Choose one `year`
  and a few sites if the names crowd each other.

## Value

A `ggplot` object, as for
[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md).

## Details

**Do small sites always have larger standard errors?** On the proportion
scale, the binomial SE is \\\sqrt{p(1-p)/n}\\. It falls as `n` grows,
but it also depends on the proportion. In the example, S001 has 9
students and an SE of 10.5 percentage points. S031 has 12 students and a
larger SE, 14.2, because its proportion (58.3%) is closer to one half
than that of S001 (11.1%). On the arcsine scale, the approximate SE is
\\1/(2\sqrt{n})\\ and depends on `n` alone. It is measured in radians,
so 0.05 there does not mean 5 percentage points.

**Symbols.** An estimate is below the small-sample threshold if
`flag_small_n` is `TRUE` (`min_n`, 10 students by default) and below the
reporting threshold if `flag_below_accountability` is `TRUE`
(`accountability_n`, 30 by default). `x` keeps the flags but not the two
numbers, so the legend cannot print them. If you change a flag in `x`,
the symbol changes with it.

An open symbol means that the estimate is 0% or 100%. Estimates with the
same `n` and SE share one symbol, and its area grows with their number.
A dot inside means that only some of them are 0% or 100%. The label
“S004 (+1)” marks a symbol that S004 shares with one other estimate.

**Rows left out.** An estimate without an SE cannot be drawn. The same
holds if only an upper bound on `n` is known. A note gives the number
left out.

## See also

[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md)
to read an estimate and its SE for each site, and
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
for the number of flagged estimates.
[`vignette("a3-scenario-binomial", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a3-scenario-binomial.md)
explains the two scales.

## Examples

``` r
library(sitemix)
students <- subset(prek_sim, year == 2024)
est <- sm_estimate(students, family = "binomial", indicator = "frpm")
sm_plot_se(est, label_sites = c("S001", "S031", "S037"))


# On the arcsine scale, the points follow a single curve
sm_plot_se(est, scale = "estimate_scale")
```
