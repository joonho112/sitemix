# sitemix

What proportion of students at each school are eligible for free or
reduced-price meals? If we compare that rate with enrollment in another
program, how precisely can we estimate the difference?

`sitemix` estimates proportions and standard errors (SEs) for sites and
groups over time. You can start with individual records, a table of
counts, or a published report. Its plots show each proportion beside its
SE. To estimate the covariance between two rates at a school, it matters
whether we know how many students met both conditions.

## Installation

sitemix requires R 4.1.0 or later. Install it from GitHub:

``` r

# install.packages("pak")
pak::pak("joonho112/sitemix")
```

To draw the plots, install ggplot2 as well. The example below also uses
dplyr. The estimation functions work without either package.

``` r

install.packages(c("ggplot2", "dplyr"))
```

Only the optional generalized additive model for smoothing variances
requires `mgcv`.

To reproduce the SoftwareX article, use the separate [0.3.1
archive](https://github.com/joonho112/sitemix/tree/0c8c22ce92850de9bc889b4f3e5295e4ed163dd7/paper).

## Estimate a proportion at each site

The simulated `prek_sim` data describe 50 pre-kindergarten sites over
five years. We select 2024 and estimate the proportion of students at
each site who were eligible for free or reduced-price meals (FRPM). The
records tell us who qualified. They do not tell us who received meals.

``` r

library(sitemix)
library(dplyr)

est <- prek_sim |>
  filter(year == 2024) |>
  sm_estimate(family = "binomial", indicator = "frpm")

sites <- c("S001", "S031", "S037")
```

``` r

sm_plot_estimates(est, site_id = sites)
```

![Dot plot with one row for each of three sites. S001 with 9 students
has an estimate of 11.1% and a standard error of 10.5 percentage points.
S031 with 12 students and S037 with 36 students both have an estimate of
58.3%. Their standard errors are 14.2 and 8.2 percentage
points.](reference/figures/README-plot-1.png)

The same percentage of students was eligible at S031 and at S037. With
36 students instead of 12, the SE at S037 is smaller: 8.2 percentage
points instead of 14.2. The numbers in the plot come from two columns of
`est`, `theta_raw` and `se_raw`, multiplied by 100.

``` r

est |>
  filter(site_id %in% sites) |>
  select(site_id, n, theta_raw, se_raw)
#> # A tibble: 3 × 4
#>   site_id     n theta_raw se_raw
#>   <chr>   <int>     <dbl>  <dbl>
#> 1 S001        9     0.111 0.105 
#> 2 S031       12     0.583 0.142 
#> 3 S037       36     0.583 0.0822
```

At S001, one of nine students was eligible, or **11.1%**, with an SE of
**10.5 percentage points**. Here we are interested in the probability of
eligibility among students the site serves. The SE treats the nine
outcomes as independent with a common probability. If these nine
students make up the entire roster of interest, we already know the
proportion for that roster. Adding `fpc = 9L` in a call for S001 alone
gives a sampling SE of zero.

The result also has a second pair of columns, `theta_hat` and `se`. By
default they are on the arcsine square-root scale and not in percentage
points. The [first
analysis](https://joonho112.github.io/sitemix/articles/a1-getting-started.html)
explains both pairs and plots all 50 sites. To see how the SEs depend on
the number of students, use `sm_plot_se(est)`. `sm_diagnose(est)` counts
the estimates that come from fewer than 10 or fewer than 30 students.

## Choose the input and indicator structure

| What do you have? | Where to start |
|:---|:---|
| One row per student | [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md) uses the records to count students and identify overlap. |
| All the counts needed for the analysis | [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md) uses counts by site and year. For overlapping indicators, supply each marginal and each pair count. For categories, supply every category count. |
| Published numerators and denominators | [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md) accepts one binary rate (D0) or several marginal rates (D1). If the source gives percentages, [compute the counts first](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.html#what-if-the-table-gives-percentages). |

The [input
examples](https://joonho112.github.io/sitemix/articles/a2-input-formats.html)
show how to arrange each table. The two wrappers set the input type. If
you call
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
directly, you can also use `from_counts` or `from_aggregates`.

For one binary indicator, use `family = "binomial"`. For several, ask
whether one student can count toward more than one numerator.

- **Overlapping indicators.** A student can qualify for meals and be
  enrolled in SNAP. Use `family = "multivariate"` and supply
  `indicators = c("frpm", "snap")`. Set `vjt = TRUE` to obtain a
  covariance matrix for each site and year. With sufficient counts you
  can request these matrices for up to three indicators. With student
  records you can use more.
- **Mutually exclusive categories.** If each student belongs to exactly
  one category, use `family = "multinomial"` with records or category
  counts. The published aggregate wrapper does not accept this family.

For a joint analysis, match the scale of the estimates to `vcov_scale`
in the matrix. The [worked
comparison](https://joonho112.github.io/sitemix/articles/a4-multivariate-multinomial.html)
illustrates why the two scales can differ. If you request
`anscombe = TRUE`, use `vst = "arcsine"`. For other options see the
[function
reference](https://joonho112.github.io/sitemix/reference/index.html).

## Where to read next

- With [published
  counts](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.html),
  check the original rows for suppression before reshaping subgroups.
  The [diagnostic
  examples](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.html)
  distinguish a published denominator from an upper limit.
- With only marginal counts, we generally cannot recover the covariance.
  For D1, a zero off the diagonal of `V` records the assumption of
  working independence. In the [sensitivity
  example](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.html),
  [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
  varies the unknown overlap. It gives formal bounds for each pair on
  the proportion scale if all counts describe the same independently
  sampled students, with one denominator and without `fpc`,
  `bias_correction` or `anscombe` (D1a). Adjusted matrices describe
  scenarios. Neither calculation accepts suppressed rows.
- To see how a trend across sites would change the SEs,
  [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
  adds alternative SEs by default. The method is experimental. The
  [simulation
  study](https://joonho112.github.io/sitemix/articles/m6-variance-smoothing-theory.html)
  describes when the comparison can be misleading.
- To [estimate a
  difference](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.html),
  use the two proportions and their covariance. The [case
  study](https://joonho112.github.io/sitemix/articles/a9-case-study-end-to-end.html)
  shows how to report an analysis.

The [article
index](https://joonho112.github.io/sitemix/articles/index.html) lists
the remaining examples and derivations.

## Changes since version 0.3.1

Some calls in version 0.3.1 could return an incorrect estimate without
an error. If you used that version, see which analyses to revisit in the
[release notes](https://joonho112.github.io/sitemix/news/index.html).
Recompute the affected estimates from the original records or counts.
The same page explains how to move from each earlier version.

## Software and paper citations

Run `citation("sitemix")` to cite the version you used and the article
describing the methods. For BibTeX use `toBibtex(citation("sitemix"))`.

Lee, J. (2026). *sitemix: Proportions and Sampling Uncertainty for Sites
and Groups*. R package version 1.0.0.
<https://joonho112.github.io/sitemix/>

Lee, J., & Hooper, A. (2026). sitemix: An R package for site- and
group-level proportions and uncertainty from individual records and
aggregate counts. *SoftwareX*, *36*, 103131.
[doi:10.1016/j.softx.2026.103131](https://doi.org/10.1016/j.softx.2026.103131).

The [archived 0.3.1
analysis](https://github.com/joonho112/sitemix/tree/0c8c22ce92850de9bc889b4f3e5295e4ed163dd7/paper)
includes the code and data for the article. Follow its README in a
separate copy. Its script installs the archived version and writes
results. The [paper directory on the public
branch](https://github.com/joonho112/sitemix/tree/main/paper) can change
over time.

## License

The package code is distributed under the MIT license © 2026 JoonHo Lee.
See the [license
text](https://joonho112.github.io/sitemix/LICENSE-text.html). The APA
Style 7th edition file by Brenton M. Wiernik and Andrew Dunning, from
the [Citation Style Language project](https://citationstyles.org/), is
distributed under [CC BY-SA
3.0](https://creativecommons.org/licenses/by-sa/3.0/).

## Maintainer

JoonHo Lee — [`jlee296@ua.edu`](mailto:jlee296@ua.edu) · ORCID
[0009-0006-4019-8703](https://orcid.org/0009-0006-4019-8703) · GitHub
[@joonho112](https://github.com/joonho112)
