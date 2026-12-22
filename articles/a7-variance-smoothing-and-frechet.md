# Variance smoothing and Fréchet sensitivity analysis

Abstract

Two sites with eight students can have different standard errors. What
happens if we give them the same fitted value? In a separate example we
ask how much the standard error of a difference depends on an
unpublished count.

Two features of a site report may give us pause. A standard error (SE)
looks large relative to those of other sites of the same size. Or the
report gives two percentages and we have no way to tell how many
students contribute to both numerators. In the first case we can see how
much the SE would change if we used a common trend across sites. In the
second we can vary the overlap and calculate its implications for a
difference in proportions.

We use 50 simulated pre-kindergarten sites in 2024. The first analysis
starts from [student
records](https://joonho112.github.io/sitemix/articles/a1-getting-started.md)
and the second from [published
counts](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md).

## What do we learn by fitting a trend to the SEs?

We estimate the proportion eligible for free or reduced-price meals
(FRPM) at each site on the proportion scale. S003 and S005 both have
eight students.

``` r

library(sitemix)
library(dplyr)

students <- prek_sim |>
  filter(year == 2024)

est <- sm_estimate(
  students,
  family = "binomial",
  indicator = "frpm",
  vst = "none"
)

est |>
  filter(site_id %in% c("S003", "S005")) |>
  select(site_id, n, theta_raw, se_raw)
#> # A tibble: 2 × 4
#>   site_id     n theta_raw se_raw
#>   <chr>   <int>     <dbl>  <dbl>
#> 1 S003        8     0.5    0.177
#> 2 S005        8     0.875  0.117
```

Half of the students at S003 are eligible, and the SE is 17.7 percentage
points. At S005 seven of eight are eligible, and the SE is 11.7. An SE
depends on the proportion as well as on the number of students. We treat
the students at a site as independent draws with a common probability.
We estimate that probability and the SE from the same eight students,
and so the SE is itself uncertain.

[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
regresses the log of the squared SE on the log of the number of
students. Each site then receives the SE that the fitted line gives for
its size, after a correction for working with logarithms. This
experimental model is a generalized variance function. The estimated
proportions do not change.

``` r

smoothed <- sm_smooth_variance(est)

sm_plot_smoothing(smoothed, label_sites = c("S003", "S005"))
```

![Scatterplot of smoothed against original standard errors for 50 sites,
with a dashed line where they are equal. S003 moves from 17.7 to 16.0
percentage points and S005 from 11.7 to 16.0. Most sites are close to
the line. Fifteen are above it and 35 are below
it.](a7-variance-smoothing-and-frechet_files/figure-html/smoothing-1.png)

Both sites receive an SE of 16.0 percentage points. The line itself
gives 15.7 for eight students. It describes the average of the
logarithms, and the function [adds half the residual
variance](https://joonho112.github.io/sitemix/articles/m6-variance-smoothing-theory.html#returning-from-log-variance-to-se)
before it goes back to an SE. The model predicts from the number of
students alone, so it ignores the difference between their observed
rates. It raised the SE at 15 sites, those above the dashed line, and
lowered it at 35. Nothing in this figure tells us which SE is more
accurate. The [model and simulation
study](https://joonho112.github.io/sitemix/articles/m6-variance-smoothing-theory.md)
describe why a fitted trend alone tells us little about precision or
interval coverage.

`se_smoothed` holds the alternative SE and `var_method_smoothed`
identifies the method. The original `se` and `var_method` are still
there. With `method = "gam"`, a smooth curve from the mgcv package
replaces the line. For these data it gives S003 and S005 an SE of 14.5.
Check the residuals and any fitting warnings before using either
alternative.

On the default arcsine scale there is nothing to smooth unless you set
`fpc`. The approximate variance is 1/(4n), so its logarithm is
-\log(4) - \log(n). The 50 observations lie on the very line we set out
to fit.

### How many sites contribute to the fit?

With the default `scope = "all"`, each observed row with a finite,
positive denominator and a finite, positive SE in the selected column
contributes to the fit. All 50 qualify here. A census row with zero
sampling SE would keep that zero and contribute nothing to the fit. The
function rejects an object containing suppression sensitivity results.

Suppose we restrict the fit to sites with 11 through 29 students. This
is the fixed range used by `scope = "tier2"`. It applies whatever
`accountability_n` we used when counting tiers in
[`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md).
We can narrow the range further with `min_n`.

``` r

est |>
  filter(between(n, 11, 29)) |>
  nrow()
#> [1] 27
```

Only 27 qualify. With `min_rows = 50L`, the default, the function would
warn and skip the fit. The alternative columns would then repeat the
original values. `attr(smoothed, "smoothing")` records whether a fit
took place, along with the formula, the column and the rows it used.
[`sm_plot_smoothing()`](https://joonho112.github.io/sitemix/reference/sm_plot_smoothing.md)
stops if the fit was skipped.

With several years of data, the default pools eligible rows. Adding
`by = "year"` to the call adds year fixed effects to the default
formula. For separate fits, call the function on each year’s data. Use
`return_diagnostics = TRUE` to inspect the model and residuals after a
successful fit.

### Which column did we fit?

The choice of column matters even when `se` and `se_raw` contain the
same values. In the default formulas only `scale = "se_raw"` adds
`offset(p_offset)` to account for the dependence of the variance on the
proportion. A custom formula needs its own offset if you want this
adjustment, and the first such call in a session warns you about it.

| Column selected by `scale` | Alternative | Effect of `overwrite = TRUE` after a successful fit |
|:---|:---|:---|
| `"se"` (default) | `se_smoothed` | Updates `se` and `var_method` on eligible rows. Leaves `se_raw` alone. |
| `"se_raw"` | `se_raw_smoothed` | Updates `se_raw` on eligible rows. Also updates `se` and `var_method` where `estimate_scale = "none"`. |

Save the original estimates. The function keeps the values just before
the latest overwrite of each SE column. When it replaces both SEs, it
saves both `se_pre_smoothing` and `se_raw_pre_smoothing`. Keep the
alternative and `var_method_smoothed` together, even after a skipped
fit. Use [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
before renaming columns for a report.

Smoothing leaves every covariance matrix `V` unchanged. If an eligible
row has a matrix on the selected scale, the function refuses to replace
its SE. For example, with `vst = "none"` a raw matrix prevents either
overwrite. You can still add the alternative in a separate column. If
the matrix uses a different scale, an overwrite can succeed. That matrix
still describes the original quantities on its own scale. Check
`attr(smoothed, "smoothing")$v` for `relation` and `matrix_effect`
before using a matrix with a particular set of estimates.

## How much does an unpublished joint count matter?

At each site we want to compare the proportion eligible for meals with
the proportion enrolled in the Supplemental Nutrition Assistance Program
(SNAP). We keep three published counts, including enrollment in the
Special Supplemental Nutrition Program for Women, Infants, and Children
(WIC). We set aside all joint counts. This is the D1 case in [Estimating
proportions from published
aggregates](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md).

``` r

published <- system.file(
  "extdata", "prek_sim_counts.rds", package = "sitemix"
) |>
  readRDS() |>
  filter(year == 2024) |>
  select(site_id, year, n_jt, c_jt_frpm, c_jt_snap, c_jt_wic)

est_published <- sm_estimate_from_aggregates(
  published,
  family = "multivariate",
  sampling_relation = "same_units",
  vst = "none",
  vjt = TRUE
)
#> Warning: Working-independence default selected for D1 aggregate input.
#> ✖ Expected `identified within-site covariance off-diagonals`.
#> ℹ Actual: `off-diagonals structurally unidentified from marginal aggregates`.
#> ℹ Fix: Use `sm_frechet_envelope()` for dependence sensitivity under an eligible design.
```

The call warns that it assumes independence.
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
asks instead which covariances the counts allow. We know from the
construction of the file that the same students contributed to all three
counts, which we state with `population_regime = "d1a"`.

``` r

envelope <- sm_frechet_envelope(
  est_published,
  indicator = c("frpm", "snap"),
  population_regime = "d1a"
)

sm_plot_frechet(envelope, site_id = c("S001", "S031", "S037"))
```

![Horizontal lines show the possible covariances of FRPM and SNAP. S001
runs from -0.0027 to 0.0096, S031 from -0.0041 to 0.0029 and S037 from
-0.0051 to 0.0064. All three lines cross
zero.](a7-variance-smoothing-and-frechet_files/figure-html/frechet-1.png)

At S001 one of nine students qualified for meals and two enrolled in
SNAP. Either the one eligible student enrolled in SNAP or that student
did not. The joint proportion is therefore 1/9 or zero. Subtract the
product of the two proportions, (1/9)(2/9), and divide by nine. The
covariance is 7/729 or -2/729, the two ends of the line. These limits
are conditional on the two counts and have no confidence level.

The calculation needs one positive denominator for each site and year.
It also assumes that students are independent and identically
distributed and uses the ordinary plug-in variance. Leave `fpc` unset,
use `anscombe = FALSE` so that `n_eff = n`, and omit the `"binomial_bc"`
correction. Requesting that correction rules out D1a even when it has no
effect at a boundary.

### How much could the SE of a difference change?

To get the variance of a difference, add the two variances and subtract
twice the covariance. The largest covariance therefore gives the
smallest SE. The table `raw_pairwise_intervals` holds the two
proportions, the number of students and the smallest and largest
covariance.

``` r

envelope$raw_pairwise_intervals |>
  filter(site_id %in% c("S001", "S031", "S037")) |>
  mutate(
    variances = (p_1 * (1 - p_1) + p_2 * (1 - p_2)) / n_common,
    difference = 100 * (p_1 - p_2),
    se_smallest = 100 * sqrt(variances - 2 * pairwise_covariance_upper),
    se_independent = 100 * sqrt(variances),
    se_largest = 100 * sqrt(variances - 2 * pairwise_covariance_lower)
  ) |>
  select(site_id, n_common, difference, se_smallest, se_independent, se_largest)
#> # A tibble: 3 × 6
#>   site_id n_common difference se_smallest se_independent se_largest
#>   <chr>      <dbl>      <dbl>       <dbl>          <dbl>      <dbl>
#> 1 S001           9     -11.1        10.5            17.4       18.9
#> 2 S031          12      50          14.4            16.3       18.6
#> 3 S037          36       2.78        2.74           11.7       15.5
```

The estimated difference at S001 stays at -11.1 percentage points. Its
SE is **18.9 percentage points** with no overlap and **10.5 percentage
points** with one student in both counts. Independence gives 17.4. This
intermediate answer corresponds to neither possible overlap in these
nine records. At S037 the unpublished count matters more. Between 5 and
20 of the 36 students are in both groups, and the SE of a difference of
2.8 percentage points ranges from 15.5 to 2.7 as that number grows.

### What changes with three indicators?

With two indicators, each end of a range gives a valid covariance
matrix. With three or more, the ends taken together may fail to give
one. The function then adjusts the matrix and holds the variances fixed.

``` r

all_pairs <- sm_frechet_envelope(est_published, population_regime = "d1a")

summary(all_pairs) |>
  count(scenario, projection_status)
#> # A tibble: 3 × 3
#>   scenario                   projection_status     n
#>   <chr>                      <chr>             <int>
#> 1 negative_dependence_stress already_psd          30
#> 2 negative_dependence_stress projected            20
#> 3 positive_dependence_stress already_psd          50
```

If we take the smallest covariance for every pair, 20 of the 50 matrices
need an adjustment (`projected`). The table from
[`summary()`](https://rdrr.io/r/base/summary.html) also reports the size
of each adjustment, changes of sign and departures from the original
ranges. Even an adjusted matrix may be impossible for binary indicators.
Use these matrices to see how a result changes across scenarios. They
give no general upper or lower bound on that result.
[`sm_plot_frechet()`](https://joonho112.github.io/sitemix/reference/sm_plot_frechet.md)
shows the ranges for single pairs, before any adjustment.

### What if each group has nine students of its own?

If nine students in one classroom contribute the first rate and nine
others contribute the second, the equal denominators tell us nothing
about paired outcomes. Record `sampling_relation = "different_units"`,
or `"unknown"` if the source is unclear. With
`population_regime = "d1b"` the calculation is a heuristic sensitivity
analysis, and the function warns you that it is. You cannot relabel a
same-unit analysis as D1b here. Both regimes exclude suppressed rows,
including those retained for sensitivity analysis. See the [derivation
and
assumptions](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md).

If you also smooth SEs, save the estimates from before smoothing. D1a
uses the raw proportions and the common denominator for both the
intervals and the independence diagonal. D1b uses the current `se_raw`
to scale its covariance ranges and squares it for the diagonal.
Replacing only `se` leaves both calculations unchanged, even with
`vst = "none"`. Replacing `se_raw` can change the D1b diagonal,
covariance ranges and scenario matrices.

## Where to go next

See [Checking estimates and handling suppressed
data](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
for checks on scales and available counts. [Using estimates and
covariance matrices in further
analyses](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md)
uses the joint counts to calculate the SE of a difference.
