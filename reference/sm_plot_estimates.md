# Plot estimates beside their standard errors

`sm_plot_estimates()` gives each estimate one row, with the proportion
on the left and its standard error (SE) on the right. Sites with similar
proportions can have quite different SEs, and the two panels show both.

## Usage

``` r
sm_plot_estimates(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  show = c("both", "estimate", "se"),
  scale = c("percent", "estimate_scale"),
  sort_by = c("site", "estimate", "se"),
  se_bars = FALSE,
  show_names = NULL,
  show_values = NULL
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

- show:

  `"both"` (default) for two panels, or `"estimate"` or `"se"` for one.

- scale:

  `"percent"` (default) for percentages and percentage points, or
  `"estimate_scale"` for the scale named in the `estimate_scale` column
  of `x`, such as the arcsine scale.

- sort_by:

  Order of the rows: `"site"` (default), or the largest `"estimate"` or
  `"se"` first. Tied values follow the site ID and year. Sorting by a
  value needs a single indicator.

- se_bars:

  If `TRUE`, draw one SE on each side of the estimate.

- show_names, show_values:

  `TRUE` or `FALSE` to write the names of the sites and the numbers
  beside the points. With `NULL` (default), names appear for up to 30
  rows and numbers for up to 12.

## Value

A `ggplot` object. You can add layers, labels or a theme to it and save
it with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).
It holds only the values drawn, not the student counts or other sites in
`x`.

## Details

**Why do two sites with the same proportion have different standard
errors?** In the example below, 58.3% of the students at S031 and at
S037 are eligible for free or reduced-price meals. S031 has 12 students
and an SE of 14.2 percentage points. S037 has 36 students and an SE of
8.2 percentage points. Three times as many students divide the SE by
\\\sqrt{3}\\.

**Which columns are drawn?** With `scale = "percent"`, the figure shows
`theta_raw` and `se_raw`, each multiplied by 100. With
`scale = "estimate_scale"`, it shows `theta_hat` and `se` as they are,
and the headings name the scale. The two choices read different columns.
[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
leaves both alone unless you set `overwrite = TRUE`. One pair may then
hold a smoothed SE while the other still holds the original. A note
under the figure says which one you see. If only some of the SEs were
smoothed, open symbols mark SEs equal to the original values. To see all
the smoothed SEs after overwriting `se`, choose
`scale = "estimate_scale"`.

**Error bars.** `se_bars = TRUE` adds a bar that runs one SE to each
side of the estimate. It is not a confidence interval. The bars are not
cut off, so they can extend below 0% or above 100%.

**Unusual values.** The SE can be zero if every student in the
population was observed, or if `boundary_method = "none"` was used at a
site with 0% or 100%. A note tells you which applies. If the figure has
zeros of both kinds, the note names the sites, or gives their number if
there are more than three. If the publisher withheld a count, the row
stays in the figure and is marked “withheld”. An SE of 0.04 percentage
points is printed as “\<0.1”. A printed zero is always exactly zero.

**Many sites.** Up to 30 rows are labeled with the site and the number
of students. With more rows, the figure keeps every estimate, leaves out
the names, and states the order of the rows. To learn which sites have,
say, the five largest SEs, filter the estimates with
`dplyr::slice_max(x, se_raw, n = 5)` and plot the result. If `x` has
several indicators, pass the sites to `site_id` instead. You can also
set `show_names = TRUE` and make the figure taller, allowing about 0.18
inches for each row.
[`sm_plot_se()`](https://joonho112.github.io/sitemix/reference/sm_plot_se.md)
can label a few sites among many.

## See also

[`sm_plot_se()`](https://joonho112.github.io/sitemix/reference/sm_plot_se.md)
for standard errors and numbers of students,
[`sm_plot_trends()`](https://joonho112.github.io/sitemix/reference/sm_plot_trends.md)
for several years, and
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
for counts of flagged estimates.
[`vignette("a1-getting-started", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a1-getting-started.md)
reads this figure step by step.

## Examples

``` r
library(sitemix)
students <- subset(prek_sim, year == 2024)
est <- sm_estimate(students, family = "binomial", indicator = "frpm")

# The same proportion, estimated from 12 and from 36 students
sm_plot_estimates(est, site_id = c("S031", "S037"))


# All 50 sites from the highest to the lowest proportion
sm_plot_estimates(est, sort_by = "estimate", se_bars = TRUE)


# Change the labels as in any other ggplot
sm_plot_estimates(est, site_id = c("S001", "S031", "S037")) +
  ggplot2::labs(subtitle = "Eligible for free or reduced-price meals")
```
