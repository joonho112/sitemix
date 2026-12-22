# Compare reported standard errors with a fitted variance model

Fit a regression to the logarithms of the estimated variances across
rows. By default, the result puts `se_smoothed` beside `se` so you can
compare the two standard errors (SEs). Point estimates stay fixed.

This experimental generalized variance function is intended for
sensitivity analysis. Small samples alone do not establish that
smoothing will improve precision, interval coverage or a subsequent
analysis. The model describes variance estimates. It does not fit a
Fay–Herriot model or estimate posterior means for the sites.

## Usage

``` r
sm_smooth_variance(
  x,
  method = c("loglinear", "gam"),
  scale = c("se", "se_raw"),
  scope = c("all", "tier2"),
  by = NULL,
  formula = NULL,
  bias_correct = TRUE,
  min_n = NULL,
  min_rows = 50L,
  overwrite = FALSE,
  return_diagnostics = FALSE,
  ...
)
```

## Arguments

- x:

  A `sitemix_estimates` table from
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  or one of its wrappers. Start from the original estimates. Refit
  objects saved by version 0.3.1 from their inputs. Rows with missing
  estimates due to suppression can stay in the table. The function
  rejects the whole table if it contains rows from a suppression
  sensitivity analysis. Fit the variance model before that analysis.

- method:

  Use `"loglinear"` (default) for
  [`stats::lm()`](https://rdrr.io/r/stats/lm.html) or `"gam"` for a
  generalized additive model. The latter requires the optional package
  `mgcv`.

- scale:

  Select `"se"` (default) for the SE on each row's `estimate_scale` or
  `"se_raw"` for the SE of the proportion. With
  `estimate_scale = "none"`, both are in proportion units.

- scope:

  Use `"all"` (default) for every eligible row or `"tier2"` to restrict
  the fit to \\11 \le n \le 29\\. This range is fixed. It ignores the
  reporting threshold (`accountability_n`) and the flag that depends on
  it (`flag_below_accountability`). The Tier 2 definition in
  [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  depends on the reporting threshold.

- by:

  Distinct column names, or `NULL` (default) to pool rows across years.
  The default formula adds a fixed effect for each named column, treated
  as a factor. For example, `by = "year"` adds year effects to one
  model. For separate fits, call the function on each year's data.

- formula:

  A formula with `log_var` on the left, or `NULL` (default) for the
  model in *Details*. Available columns are `log_var`, `log_n`, `n`,
  `theta_raw`, `p_offset` and factors named `by_1`, `by_2` and so on in
  the order supplied to `by`. Include desired factors explicitly. For
  `se_raw`, include `offset(p_offset)` or another term for the rate.
  Ordinary formula operators and
  [`offset()`](https://rdrr.io/r/stats/offset.html) are allowed. GAM
  formulas also allow `s()`, `te()`, `ti()` and `t2()`.

- bias_correct:

  If `TRUE` (default), add half the estimated residual variance before
  applying the exponential function. If `FALSE`, omit this term. This
  choice is separate from `bias_correction` in
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md).

- min_n:

  An additional lower limit on `n`, inclusive. Supply one finite number
  of at least 1, or `NULL` (default).

- min_rows:

  Minimum number of eligible rows required to fit. Supply one whole
  number of at least 2. The default is `50L`.

- overwrite:

  Leave at `FALSE` (default) to keep both SE columns. With `TRUE`, a
  successful fit also replaces the selected SE on eligible rows.
  Replacing `se` leaves `se_raw` unchanged, even for untransformed
  estimates. Replacing `se_raw` also updates `se` on rows with
  `estimate_scale = "none"`. See *Value* for the effect on covariance
  matrices and subsequent analyses.

- return_diagnostics:

  If `TRUE`, keep the residuals and fitted model after a successful fit.
  The default is `FALSE`.

- ...:

  Additional arguments to
  [`stats::lm()`](https://rdrr.io/r/stats/lm.html) or
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), according to
  `method`.

## Value

A `sitemix_estimates` tibble with the same rows and point estimates as
`x`. The function adds or updates the following columns.

- `se_smoothed` or `se_raw_smoothed`:

  The fitted alternative for `se` or `se_raw`, respectively. Ineligible
  rows keep their input SE.

- `var_method_smoothed`:

  Fitted rows add `" + gvf_smooth_loglinear"` or `" + gvf_smooth_gam"`
  to the original method. Other rows keep `var_method`. Whenever an
  overwrite replaces `se`, it also updates `var_method`. This includes a
  replacement of `se_raw` on rows with `estimate_scale = "none"`. On
  transformed rows, replacing `se_raw` leaves `se` and `var_method`
  unchanged.

- `se_pre_smoothing`, `se_raw_pre_smoothing`:

  Each overwritten column is saved immediately before its most recent
  replacement. Keep the initial estimates separately if you fit more
  than once.

- `residual_log_var`:

  With `return_diagnostics = TRUE`, a completed fit adds residuals on
  fitted rows and `NA` elsewhere. The `smoother_fit` attribute holds the
  model.

Covariance matrices and finite-population information stay unchanged. If
any eligible row has a `V` matrix on the selected scale, an attempted
overwrite raises `sitemix_error_smoothing_v_stale` because the diagonal
could disagree with the new SE. A matrix on another scale can remain in
the table. Use the original SEs to interpret that matrix.

For published margins,
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
uses the current `se_raw` for the D1b independence diagonal, pairwise
covariance ranges and covariance scenarios. Replacing only `se` has no
effect on these results. D1a uses the original proportions and common
denominator regardless of smoothing.

Two attributes describe completed and skipped fits.
`smoother_fit_summary` records status, method, formula, number of
eligible rows and the relation to `V`. After a fit it also reports rank,
convergence, prediction checks and model summaries. `smoothing` records
settings, the alternative column, eligible row indices and `v`. Its
`v$relation` is `"absent"`, `"matching"`, `"incompatible"` or `"mixed"`.
Its `v$matrix_effect` records whether matrices were absent or retained
unchanged. For reporting, use
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) before
renaming columns or combining results.

## Details

**What can change?** In the example, the working variance on the arcsine
scale is already \\1/(4n)\\. Its logarithm is a linear function of
\\\log n\\ with slope \\-1\\. The fitted and original SEs therefore
agree up to rounding. Agreement here tells us little about the accuracy
of either SE.

The model uses only observed rows with a finite, positive denominator
and a finite, positive SE in the selected column. A census with zero
sampling SE contributes no row to this regression. Both fitting and
prediction use the same eligible rows. In the example, all 50 sites
qualify by default. Only 27 qualify with `scope = "tier2"`, too few for
the default `min_rows`.

**How is the variance fitted?** Write `log_var` for the logarithm of the
squared SE and `log_n` for the logarithm of the denominator. The default
formula is `log_var ~ log_n`. For `method = "gam"`, the default replaces
`log_n` with `s(log_n)`. The package requests restricted maximum
likelihood (`method = "REML"`) in
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html). The default
Gaussian model uses an identity link. Check any fitting warnings even
when a model is returned.

Only `scale = "se_raw"` adds `offset(p_offset)` to either default
formula. Choosing `scale = "se"` with untransformed estimates leaves the
offset out, even when the two input SE columns agree. The offset is
`log(p_star * (1 - p_star))`. Use `theta_raw` for `p_star` in the
interior. At a flagged boundary, the function uses the Wilson center
\\(C+z^2/2)/(n+z^2)\\, where \\C\\ counts cases and \\z\\ is
`qnorm(0.975)`. It keeps the result away from zero and one at machine
precision. A finite-population correction already in the input SE enters
the response. The default formula adds no further term for that
correction.

With `bias_correct = TRUE`, the fitted SE is \\\sqrt{\exp(\hat\eta +
\hat\sigma^2/2)}\\, where \\\hat\eta\\ is the predicted log variance
including any offset. The residual variance is `sigma(fit)^2` for a
linear model or `summary(fit)$scale` for a GAM. Under normal log-scale
errors with constant variance, the result estimates the square root of
the conditional mean of the variance inputs. This calculation treats the
fitted parameters as fixed. It does not ensure an unbiased estimate of
the true sampling variance. Reconsider the correction if the error
distribution or variance changes.

**Warnings and errors.**

- `sitemix_warning_smoother_skipped`:

  Fewer than `min_rows` rows qualify. The alternative SE and method
  columns copy the inputs. The call skips the fit even with
  `overwrite = TRUE`. It adds no new pre-smoothing values, residuals or
  fitted model.

- `sitemix_warning_smoother_multi_year_default`:

  Eligible rows span several years and `by = NULL`.

- `sitemix_warning_unexpected_slope`:

  For a loglinear fit to `se` with only arcsine or Anscombe-arcsine rows
  eligible, the finite coefficient of `log_n` differs from \\-1\\ by
  more than 0.15.

- `sitemix_warning_raw_scale_smoothing`:

  The first request for `scale = "se_raw"` after loading the package.
  Check the rate term if you supply your own formula.

`sitemix_error_invalid_smoothing_flag` means that a logical argument was
not a single `TRUE` or `FALSE`. A fit must use all eligible rows, have
full rank and positive residual degrees of freedom, and yield finite
coefficients, residuals and predictions. A GAM must also report
convergence.

## References

Wood, S. N. (2017). *Generalized Additive Models: An Introduction with
R* (2nd ed.). Chapman and Hall/CRC.

## See also

[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
for the original estimates,
[`sm_plot_smoothing()`](https://joonho112.github.io/sitemix/reference/sm_plot_smoothing.md)
to plot the original and smoothed SEs,
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
for checks on their uncertainty and
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) for the GAM fit.

[`vignette("a7-variance-smoothing-and-frechet", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
gives a worked example. See
[`vignette("m6-variance-smoothing-theory", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/m6-variance-smoothing-theory.md)
for assumptions and simulation results.

## Examples

``` r
library(sitemix)
est <- sm_estimate(
  subset(prek_sim, year == 2024),
  family = "binomial",
  indicator = "frpm",
  vst = "none"
)

# The model predicts the SE from the number of students. S003 and S005 both have
# eight, so they receive the same smoothed SE.
smoothed <- sm_smooth_variance(est)
subset(
  smoothed,
  site_id %in% c("S003", "S005"),
  select = c(site_id, n, theta_raw, se, se_smoothed)
)
#> # A tibble: 2 × 5
#>   site_id     n theta_raw    se se_smoothed
#>   <chr>   <int>     <dbl> <dbl>       <dbl>
#> 1 S003        8     0.5   0.177       0.160
#> 2 S005        8     0.875 0.117       0.160
```
