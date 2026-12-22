# Explore dependence between published marginal proportions

A school reports how many students were eligible for free or
reduced-price meals and how many were enrolled in SNAP. How much could
these groups overlap? If both counts describe the same students, the
function finds the range of possible overlaps and, under the sampling
assumptions below, the corresponding range of covariances between the
proportions. For counts from different groups it offers a sensitivity
analysis.

## Usage

``` r
sm_frechet_envelope(
  x,
  indicator = NULL,
  population_regime = NULL,
  subgroup_conditional_action = c("warn", "allow", "error"),
  return_correlations = FALSE,
  psd_method = c("higham", "shrink"),
  psd_tol = 1e-08,
  psd_max_iter = 100L,
  shrink_alpha = NULL,
  ...
)
```

## Arguments

- x:

  A `sitemix_estimates` object from
  [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  with `family = "multivariate"` (D1). Supply the complete estimates
  with or without `V`. Both `vjt = TRUE` and `vjt = FALSE` are
  supported.

- indicator:

  A character vector selecting at least two distinct indicators in the
  order you want them to appear. Each must occur exactly once in every
  site and year, with finite `theta_raw` and finite, nonnegative
  `se_raw`. The default `NULL` keeps all indicators in order of first
  appearance.

- population_regime:

  Use `"d1a"` for proportions based on the same sampled units under the
  conditions below. Use `"d1b"` for a sensitivity analysis when the
  units differ or their relationship is unknown. Specify one explicitly.
  The default `NULL` raises an error.

- subgroup_conditional_action:

  For `"d1b"`, `"warn"` (default) proceeds with a warning, `"allow"`
  proceeds without that warning and `"error"` stops. A valid choice has
  no effect for `"d1a"`.

- return_correlations:

  A single logical value. Set to `TRUE` to arrange the pairwise
  correlation endpoints in matrices. The pairwise table includes these
  endpoints even at the default, `FALSE`.

- psd_method:

  How to adjust a matrix that fails the positive semidefinite (PSD)
  check. The default `"higham"` uses
  [`Matrix::nearPD()`](https://rdrr.io/pkg/Matrix/man/nearPD.html) with
  a fixed diagonal. The alternative, `"shrink"`, moves the covariances
  toward zero while retaining the variances.

- psd_tol:

  A positive number, at most `sqrt(.Machine$double.eps)`. The default is
  `1e-8`. For the smallest eigenvalue check, the numerical allowance
  equals this tolerance times the largest absolute eigenvalue plus a
  small term for machine precision. The tolerance also governs
  convergence.

- psd_max_iter:

  A positive integer giving the iteration limit for each adjustment. The
  default is `100L`.

- shrink_alpha:

  Weight on the original matrix when mixing it with the diagonal matrix
  of variances. With `psd_method = "shrink"`, the default `NULL`
  searches for the largest weight that passes the PSD check, to within
  `psd_tol`. Supply a number in \\(0,1\]\\ to fix the weight. With more
  than two indicators, a fixed weight applies even if the original
  matrix passes the check. With two indicators the matrix stays
  unchanged. A fixed weight requires `"shrink"` in either case.

- ...:

  Optional named arguments to
  [`Matrix::nearPD()`](https://rdrr.io/pkg/Matrix/man/nearPD.html) for
  `"higham"` only. The logical options are `base.matrix` (default
  `FALSE`), `doSym` (`FALSE`) and `doDykstra` (`TRUE`). The default
  `posd.tol` is `psd_tol`, with the same allowed range. For
  `conv.norm.type` choose `"I"` (default), `"F"` or `"M"`. Supply each
  at most once. Other options, including changes to the diagonal,
  symmetry checks, iteration limit or output type, are rejected.

## Value

A list of class `sm_frechet_envelope`. Each list of matrices has one
entry per site and year. Use `site_keys` to match entries to sites and
years.

- `raw_pairwise_intervals`:

  One row per site, year and indicator pair. The columns `indicator_1`
  and `indicator_2` identify the pair. The table gives the two
  proportions, the endpoints for joint probability, correlation and
  covariance, and the interpretation in `interval_scope`. In D1a,
  `n_common` gives the shared denominator. In D1b it is `NA`, even when
  the denominators happen to agree.

- `V_independence`:

  Diagonal matrices with entries \\p(1-p)/n\\ for D1a and `se_raw^2` for
  D1b.

- `unprojected_negative_dependence_corner`,
  `unprojected_positive_dependence_corner`:

  Matrices assembled from the lower and upper covariance endpoints,
  respectively, before any adjustment.

- `projected_negative_dependence_stress`,
  `projected_positive_dependence_stress`:

  The corresponding matrices after the PSD check and any adjustment.
  These ordinary matrices are for sensitivity analyses. They provide no
  multivariate bounds and carry none of the design information of
  [`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
  objects.

- `pairwise_correlation_lower`, `pairwise_correlation_upper`:

  Matrices of the original pairwise correlation endpoints when
  `return_correlations = TRUE`. Both fields are `NULL` otherwise.

- `projection_diagnostics`:

  One row per site, year and scenario. Check `projection_attempted`,
  `sign_changes`, `raw_interval_violations` and
  `projected_order_reversals`. The table also reports scales, method,
  status, convergence, iterations, relative and absolute tolerances,
  eigenvalue scales and minima before and after adjustment, requested
  and applied weights, matrix norms, distances and checks on the
  diagonal, symmetry and positive semidefiniteness.

- `site_keys`, `call`:

  The site and year for each matrix name and the original call as
  returned by [`match.call()`](https://rdrr.io/r/base/match.call.html).

- `population_regime`, `frechet_scope`:

  The regime requested and whether the pairwise calculation gives formal
  intervals or a heuristic range.

- `covariance_scale`, `projected_scenario_role`:

  The raw scale and the role of the projected matrices in a sensitivity
  analysis.

- `psd_method`, `psd_tol`, `psd_max_iter`, `shrink_alpha`,
  `projection_config`:

  The requested method, tolerance, iteration limit, weight and settings.
  The diagnostics show whether an adjustment was needed.

- `V_lower_raw`, `V_upper_raw`, `V_lower_psd`, `V_upper_psd`, `R_lower`,
  `R_upper`:

  Deprecated names for the original covariance matrices, projected
  scenarios and correlation matrices, in that order.

- `psd_diagnostics`:

  Deprecated table with one row per site and year. Use
  `projection_diagnostics` for the two scenarios.

## Details

**The same students (D1a).** Suppose that, of 20 students, five were
eligible for meals and ten were enrolled in SNAP. Anywhere from zero to
five could belong to both groups. With the marginal proportions fixed at
0.25 and 0.50, the joint proportion \\q\\ therefore ranges from 0 to
0.25. If the 20 pairs of outcomes are independent and identically
distributed across students, the plug-in covariance of the sample
proportions is \\(q - 0.25 \times 0.50)/20\\. Its endpoints are
\\-0.00625\\ and \\0.00625\\. This range describes the uncertainty about
overlap at the observed margins. It gives no confidence level for a
population covariance.

Use `population_regime = "d1a"` only if the D1 estimates record
`sampling_relation = "same_units"` and all the indicators in each site
and year have a common positive denominator `n`. The denominator may
differ across sites or years. Equal denominators alone do not tell us
whether the same students contributed to both counts.

The calculation requires the uncorrected, independent sampling model
above. The original call must have used `fpc = NULL`,
`bias_correction = NULL` and `anscombe = FALSE`, with `n_eff = n`. The
function checks the original choices, including a request for
`"binomial_bc"` even if every proportion was zero or one. Removing
columns cannot change the sampling design. Refit older estimates that
lack this information from the original counts.

**Different or unknown groups (D1b).** Suppose instead that the two
totals refer to different groups of 20 students. The two rates no longer
have a common set of students over which to calculate the overlap.
Record `sampling_relation = "different_units"` when estimating the
rates. If you cannot tell, leave it at `"unknown"`. In either case
`population_regime = "d1b"` treats the correlations as hypothetical and
multiplies each endpoint by the two raw standard errors. This
calculation gives a heuristic range for a sensitivity analysis. It
cannot establish bounds on the actual covariance. A D1 estimate recorded
as `"same_units"` cannot be relabeled here.

**Selecting indicators.** Suppose the table also reports WIC enrollment.
To study just the first two rates, pass the full result and use
`indicator = c("frpm", "snap")`. Subsetting the rows by hand can leave
an incomplete covariance matrix. The function checks the original
estimates, including their denominators and any matrices, before
selecting indicators.

Neither calculation accepts a suppressed count or a value supplied for
suppression sensitivity, even for an indicator you intend to omit. The
option `suppression = "drop"` keeps the row. Exclude the affected
site-years or indicators from the source table and re-estimate with at
least two fully observed indicators in every remaining site and year.

**Which standard errors enter the calculation?** All covariances here
are on the proportion scale, even if the original `V` is on a
transformed scale. The function ignores off-diagonal entries of `V` and
warns if they exceed the numerical tolerance in magnitude.

D1a computes each variance as \\p(1-p)/n\\ from the observed proportion
\\p\\ and common denominator \\n\\. If either proportion is zero or one,
the covariance range collapses to zero and the correlation is undefined.
A positive standard error used to report a boundary proportion leaves
this range unchanged.

D1b uses the current `se_raw` values. If a correlation is undefined,
both covariance endpoints are set to zero by convention. After
[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md),
replacing `se` alone leaves both calculations unchanged. Replacing
`se_raw` can change the D1b diagonal and covariance range. Use the
original estimates to recover the original D1b results.

**From pairs to matrices.** For each site and year the function forms
one matrix using all the lower covariance endpoints and another using
all the upper endpoints. With two indicators there is just one pair.
Both matrices are returned unchanged, with zero iterations, regardless
of the adjustment requested.

With three or more indicators the pairwise endpoints may be
incompatible. For example, if three indicators each have proportion one
half, each pair could have no overlap. All three pairs cannot have no
overlap at once. Their counts would add to more than the number of
students.

A covariance matrix must be positive semidefinite. By default the
function leaves a matrix that passes this check unchanged. Otherwise it
adjusts the matrix while preserving the variances. A fixed
`shrink_alpha` is the exception described above. Either method stops if
it fails to converge or the result fails the PSD check.

The resulting matrices describe two dependence scenarios. Passing the
PSD check does not guarantee that any set of binary outcomes could
produce the matrix. An adjustment can change the sign of a covariance,
move it outside its original interval or reverse the order of the two
scenarios for that pair. Use `raw_pairwise_intervals` for a pair and
`projection_diagnostics` to see what changed.

## Errors

Omitting `population_regime` raises
`sitemix_error_population_regime_required`.

`sitemix_error_invalid_population_regime` indicates an invalid choice or
a conflict with the sampling information.

`sitemix_error_invalid_return_correlations` indicates that
`return_correlations` was invalid.

## References

Fréchet, M. (1951). Sur les tableaux de corrélation dont les marges sont
données. *Annales de l'Université de Lyon, 3e série, Section A: Sciences
Mathématiques et Astronomie*, **14**, 53–77.

Hoeffding, W. (1994). Scale-Invariant Correlation Theory. In N. I.
Fisher and P. K. Sen (Eds.), *The Collected Works of Wassily Hoeffding*
(pp. 57–107). Springer. English translation of the 1940 original.
[doi:10.1007/978-1-4612-0865-5_4](https://doi.org/10.1007/978-1-4612-0865-5_4)
.

Nelsen, R. B. (2006). *An Introduction to Copulas* (2nd ed.). Springer.
See Theorem 2.2.3 and Section 2.5 for the pairwise bounds.
[doi:10.1007/0-387-28678-0](https://doi.org/10.1007/0-387-28678-0) .

Higham, N. J. (2002). Computing the nearest correlation matrix—a problem
from finance. *IMA Journal of Numerical Analysis*, **22**(3), 329–343.
[doi:10.1093/imanum/22.3.329](https://doi.org/10.1093/imanum/22.3.329) .
Algorithm 3.3 concerns correlation matrices. Here
[`Matrix::nearPD()`](https://rdrr.io/pkg/Matrix/man/nearPD.html) retains
the supplied covariance diagonal.

## See also

[`sm_plot_frechet()`](https://joonho112.github.io/sitemix/reference/sm_plot_frechet.md)
to plot the range for each site.

[`vignette("a7-variance-smoothing-and-frechet")`](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
for an applied example.

[`vignette("m7-frechet-envelope-theory")`](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md)
for the derivation and assumptions.

Other covariance:
[`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)

## Examples

``` r
library(sitemix)

# A published table counts the students eligible for meals and those enrolled
# in SNAP. It leaves out how many are in both groups.
counts <- readRDS(
  system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
)
published <- subset(
  counts,
  year == 2024,
  select = c(site_id, year, n_jt, c_jt_frpm, c_jt_snap)
)
head(published, 3)
#> # A tibble: 3 × 5
#>   site_id  year  n_jt c_jt_frpm c_jt_snap
#>   <chr>   <int> <int>     <int>     <int>
#> 1 S001     2024     9         1         2
#> 2 S002     2024    10         8         7
#> 3 S003     2024     8         4         1

# The call warns that it sets the covariances to zero.
est <- sm_estimate_from_aggregates(
  published,
  family = "multivariate",
  sampling_relation = "same_units",
  vjt = TRUE
)
#> Warning: Working-independence default selected for D1 aggregate input.
#> ✖ Expected `identified within-site covariance off-diagonals`.
#> ℹ Actual: `off-diagonals structurally unidentified from marginal aggregates`.
#> ℹ Fix: Use `sm_frechet_envelope()` for dependence sensitivity under an eligible design.

# Which covariances do the two counts allow?
envelope <- sm_frechet_envelope(est, population_regime = "d1a")
ranges <- envelope$raw_pairwise_intervals
head(
  ranges[c(
    "site_id", "n_common",
    "pairwise_covariance_lower", "pairwise_covariance_upper"
  )],
  3
)
#> # A tibble: 3 × 4
#>   site_id n_common pairwise_covariance_lower pairwise_covariance_upper
#>   <chr>      <dbl>                     <dbl>                     <dbl>
#> 1 S001           9                  -0.00274                   0.00960
#> 2 S002          10                  -0.00600                   0.014  
#> 3 S003           8                  -0.00781                   0.00781

# The covariance matrix at S001 with the smallest covariance
envelope$projected_negative_dependence_stress[["S001::2024"]]
#>              frpm         snap
#> frpm  0.010973937 -0.002743484
#> snap -0.002743484  0.019204390
```
