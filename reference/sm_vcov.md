# Read or construct a covariance matrix for one site and year

If you called
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
with `vjt = TRUE`, the `V` column already contains the covariance
objects. For the first row, use `v1 <- est$V[[1L]]` and `as.matrix(v1)`.
Check `v1$indicator_order` and `v1$vcov_scale` before matching the
entries to estimates.

Use `sm_vcov()` when you have a covariance matrix of your own. It checks
the matrix and records how it was calculated.

## Usage

``` r
sm_vcov(
  matrix,
  site_id = NA_character_,
  year = NA_integer_,
  indicator_order = colnames(matrix),
  family,
  vcov_method = NA_character_,
  estimate_scale,
  vcov_scale,
  matrix_boundary_rule = "none",
  scalar_correction_rule = rep("none", length(indicator_order)),
  psd_repair = "none",
  matrix_rank = NULL,
  positive_support = NA_integer_,
  n_jt = NA_integer_,
  n_eff = NA_real_,
  population_size = NA_real_,
  sampling_fraction = NA_real_,
  fpc_variance_multiplier = 1,
  fpc_se_multiplier = 1,
  variance_multiplier_applied = 1,
  se_multiplier_applied = 1,
  sampling_design = "not_specified",
  variance_rule = "plugin",
  diag_contract = "not_checked"
)
```

## Arguments

- matrix:

  A finite, numeric, symmetric positive semidefinite matrix with \\K\\
  rows and columns, \\K \ge 1\\.

- site_id:

  One character or integer site ID, stored as text. The default is
  `NA_character_`.

- year:

  One integer year. The default is `NA_integer_`.

- indicator_order:

  A character vector of \\K\\ distinct, nonempty indicator names in
  matrix order. Both axes must match this order. The default is
  `colnames(matrix)`. If neither axis has names, supply the vector
  explicitly.

- family:

  Required. Use `"binomial"` for a single proportion, `"multivariate"`
  for several binary indicators or `"multinomial"` for mutually
  exclusive, exhaustive categories.

- vcov_method:

  Use the default `NA_character_` only for `"binomial"`. For
  `"multivariate"`, choose `"sur"` or `"working_independence"`. For
  `"multinomial"`, use `"multinomial"`. See *Covariance methods*.

- estimate_scale:

  Required. The scale of the reported point estimates, one of `"none"`,
  `"arcsine"`, `"arcsine_anscombe"` or `"logit"`.

- vcov_scale:

  Required. The scale of the matrix, one of `"raw"`, `"arcsine_delta"`,
  `"logit_delta"` or `"reference_raw"`. See *Covariance scale*.

- matrix_boundary_rule:

  How the calculation treats a proportion of zero or one. Use `"none"`
  (default), `"diagonal_boundary_floor"` or `"simplex_preserve"`.

- scalar_correction_rule:

  One character label for each indicator, in `indicator_order`. The
  default is `"none"` for every indicator. See *Scalar correction
  rules*.

- psd_repair:

  Record `"none"` (default) or `"eigen_clip_tol"` if small negative
  eigenvalues were clipped. This argument records a repair already made.

- matrix_rank:

  One integer or `NULL` (default) to compute the rank. For multinomial
  counts use `positive_support - 1`, even for a census. Otherwise use
  the numerical rank.

- positive_support:

  For multinomial counts, supply the number of categories with positive
  counts, from 1 to \\K\\. Otherwise leave the default `NA_integer_`.

- n_jt:

  The common positive integer denominator, or `NA_integer_` (default)
  when unavailable or denominators differ.

- n_eff:

  The positive denominator used for the working SE, or `NA_real_`
  (default) if unavailable or it varies. For Anscombe the SE uses
  `n + 1/2` and the point estimate uses `n + 3/4`. Otherwise the package
  records `n`. A finite-population correction leaves this field
  unchanged.

- population_size:

  The fixed population size \\N\\ for this site and year under simple
  random sampling without replacement (SRSWOR). Supply a positive whole
  number. Otherwise use `NA_real_` (default).

- sampling_fraction:

  The fraction \\n/N\\, one number or one per indicator. Each fraction
  must be positive, at most one and imply an integer sample size.
  Without SRSWOR use `NA_real_` (default).

- fpc_variance_multiplier:

  The conventional finite-population multiplier \\q = (N-n)/(N-1)\\,
  zero for a census. Supply one value or one per indicator. All four
  multipliers default to 1 when the design is unspecified.

- fpc_se_multiplier:

  Square root of the conventional multiplier, one value or one per
  indicator.

- variance_multiplier_applied:

  The actual variance multiplier, one value or one per indicator. Under
  SRSWOR use \\q\\ for the plug-in calculation or \\(N-n)/N\\ for the
  design correction.

- se_multiplier_applied:

  Square root of the applied variance multiplier, one value or one per
  indicator.

- sampling_design:

  Use `"not_specified"` (default) or `"SRSWOR"`.

- variance_rule:

  Use `"plugin"` (default) or `"design_corrected"`. Supply one label or
  one per indicator.

- diag_contract:

  Which squared SE agrees with the diagonal. The default is
  `"not_checked"` for an object constructed without corresponding
  estimate rows. See *Diagonal and standard errors*.

## Value

A list of class `sm_vcov`. Each argument has a field of the same name.
The `matrix` field holds the named covariance matrix. The remaining
fields identify the site, year, indicators, scales, calculation, rank
and sampling design. [`as.matrix()`](https://rdrr.io/r/base/matrix.html)
returns just the named numeric matrix.

## Details

In the example, the first two estimates describe eligibility for free or
reduced-price meals and enrollment in SNAP at S001 in 2024. The matrix
lists `frpm` first and `snap` second. The first diagonal entry is about
0.01097, the square of the SE for the proportion eligible. The reported
arcsine estimate has a different SE. Calling
[`as.matrix()`](https://rdrr.io/r/base/matrix.html) leaves the scale and
order unchanged.

For example, to record a variance of 0.01 for one proportion, use
`sm_vcov(matrix(0.01, 1, 1), indicator_order = "rate", family = "binomial", estimate_scale = "none", vcov_scale = "raw")`.
The constructor labels an unnamed matrix. It never rearranges entries to
match a new order.

The constructor checks dimensions, names, field values, symmetry and
positive semidefiniteness. For multinomial matrices it also checks that
the rows sum to zero. Symmetry, positive semidefiniteness, zero row sums
and numerical rank each have a tolerance that depends on matrix scale
and has a small absolute minimum. The tolerance for numerical rank is
stricter than that for positive semidefiniteness.
[`format()`](https://rdrr.io/r/base/format.html),
[`print()`](https://rdrr.io/r/base/print.html) and
[`as.matrix()`](https://rdrr.io/r/base/matrix.html) repeat these checks
and can fail after an inconsistent edit.

## Scalar correction rules

The `scalar_correction_rule` labels refer to individual standard errors.
Use `"none"` for no correction, `"binomial_bc"` for the correction using
\\n-1\\, and `"wilson_boundary_surrogate"` or
`"agresti_coull_boundary_surrogate"` for a boundary SE based on the
Wilson or Agresti–Coull calculation.

## Covariance scale

For overlapping indicators with joint counts (B) and for multinomial
categories (C), the matrix describes `theta_raw` even if the reported
estimates are on the arcsine or logit scale. For one proportion (A or
D0) and for published margins under working independence (D1), the
matrix describes `theta_hat`.

## Multivariate student-level covariance (Scenario B)

Let \\y_i\\ be student \\i\\'s vector of binary responses and \\Q =
\sum_i (y_i - \bar y)(y_i - \bar y)^\top\\. The plug-in covariance of
the proportions is \\Q/n^2\\, or \\qQ/n^2\\ under SRSWOR. With
`bias_correction = "binomial_bc"` and \\n\>1\\, use \\Q/\[n(n-1)\]\\ or,
under SRSWOR, \\(N-n)Q/\[Nn(n-1)\]\\. Positive rescaling preserves
symmetry, positive semidefiniteness and correlations wherever defined. A
census gives a zero matrix with undefined correlations.

A constant indicator has zero covariance with every other indicator. The
Wilson rule can put a positive variance on its diagonal to match the
separate raw SE. That entry uses the conventional finite-population
multiplier even when the other indicators use the design correction.
Agresti–Coull boundary adjustment is unavailable for this matrix. The
package checks the method, scales, diagonal, denominators and boundary
rules against the estimate rows.

## Multinomial covariance (Scenario C)

Let \\\hat\pi\\ be the vector of category proportions and \\M =
\mathrm{diag}(\hat\pi)-\hat\pi\hat\pi^\top\\. The plug-in matrix is
\\M/n\\, or \\qM/n\\ under SRSWOR. With
`bias_correction = "binomial_bc"` and \\n\>1\\, it is \\M/(n-1)\\ or,
under SRSWOR, \\(N-n)M/\[N(n-1)\]\\. One variance rule and one
multiplier apply to the entire matrix. It remains positive semidefinite
with zero row sums because the proportions sum to one.

For counts 6, 4 and 0, the last row and column are zero. A positive
Wilson SE for the last category leaves its diagonal at zero. The scalar
and matrix calculations can therefore use different multipliers.
Agresti–Coull boundary adjustment is unavailable for this matrix. With
\\S\\ positive counts, `matrix_rank` records \\S-1\\, here 1. At a
census the recorded rank still describes the categories present, even
though the sampling covariance matrix is zero.

## Diagonal and standard errors

Read `diag_contract` before comparing diagonal entries with squared
standard errors.

- `"row_se_squared"`:

  Use `se^2` in A, D0 and D1.

- `"row_se_raw_squared"`:

  Use `se_raw^2` in B and C.

- `"row_se_raw_squared_except_boundary_surrogates"`:

  In C a boundary diagonal stays zero even when the scalar SE is
  positive. The remaining entries agree with `se_raw^2`.

- `"not_checked"`:

  The object was constructed without checking against estimate rows.

## Covariance methods

- `NA_character_`:

  A single binomial proportion.

- `"sur"`:

  Joint counts give the covariances of binary proportions directly. The
  connection to seemingly unrelated regressions (Zellner, 1962) is
  through equations with only an intercept and correlated responses for
  the same student.

- `"multinomial"`:

  The proportions of mutually exclusive categories sum to one.

- `"working_independence"`:

  Published marginal counts alone leave the joint counts unknown. The
  zeros off the diagonal in D1 express the working assumption of
  independence.

## Standard-error methods

The `var_method` column identifies the calculation for each estimate,
while `vcov_method` describes the matrix.

- Arcsine SEs use `"arcsine_vst"`, `"arcsine_anscombe"` or
  `"arcsine_delta_binomial_bc"`.

- Logit SEs use `"logit_delta"` or `"logit_delta_binomial_bc"`.

- Proportions use `"binomial"` or `"binomial_bc"`.

- `"wilson_boundary_surrogate"` identifies the Wilson SE at zero or one.

- `"agresti_coull_boundary_surrogate"` identifies the alternative SE.

- Suppressed counts use `"suppressed_drop"` or
  `"suppression_sensitivity"`.

After
[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md),
check `var_method_smoothed`. Its suffix identifies the model, either
`" + gvf_smooth_loglinear"` or `" + gvf_smooth_gam"`. When `se` is
overwritten the label also changes in `var_method`. Older labels ending
in `" + fh_smooth_*"` remain readable.

## References

Zellner, A. (1962). An efficient method of estimating seemingly
unrelated regressions and tests for aggregation bias. *Journal of the
American Statistical Association*, **57**(298), 348–368.
[doi:10.1080/01621459.1962.10480664](https://doi.org/10.1080/01621459.1962.10480664)

## See also

[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
to estimate proportions and request a matrix,
[`sm_plot_covariance()`](https://joonho112.github.io/sitemix/reference/sm_plot_covariance.md)
to plot it,
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
with `level = "vcov"` to check it and
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
for sensitivity to dependence in D1.

- [`vignette("m2-scalar-se-binomial")`](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
  for scalar SEs.

- [`vignette("m3-multivariate-sur-covariance")`](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md)
  for joint counts.

- [`vignette("m4-multinomial-simplex")`](https://joonho112.github.io/sitemix/articles/m4-multinomial-simplex.md)
  for category counts.

- [`vignette("m5-aggregate-engines")`](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md)
  for published counts.

- [`vignette("m6-variance-smoothing-theory")`](https://joonho112.github.io/sitemix/articles/m6-variance-smoothing-theory.md)
  for smoothing.

- [`vignette("m7-frechet-envelope-theory")`](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md)
  for covariance bounds.

Other covariance:
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)

## Examples

``` r
library(sitemix)
est <- sm_estimate(
  subset(prek_sim, year == 2024),
  family = "multivariate",
  indicators = c("frpm", "snap"),
  vjt = TRUE
)

# The covariance matrix of the two proportions at S001
v <- est$V[[1]]
v
#> sm_vcov[2x2] site_id=S001 year=2024 family=multivariate vcov_method=sur vcov_scale=raw
#>           frpm      snap
#> frpm  0.010970 -0.002743
#> snap -0.002743  0.019200
#> matrix_rank=2 psd_repair=none estimate_scale=arcsine matrix_boundary_rule=none indicators=frpm,snap

# The numbers alone, with the indicators as row and column names
as.matrix(v)
#>              frpm         snap
#> frpm  0.010973937 -0.002743484
#> snap -0.002743484  0.019204390
```
