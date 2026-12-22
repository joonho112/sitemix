# Experimental models for variance smoothing

Abstract

[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
fits a relationship between supplied variance estimates and their
denominators. This article describes the log-linear and additive models,
the raw-scale offset, and the assumptions behind transforming fitted
log-variances back to standard errors.

## 1. What the smoother estimates

Suppose we estimate a proportion at each of two schools. One school has
five students in the sample and the other has 100. On the arcsine
square-root scale, their estimated standard errors (SEs) are about 0.224
and 0.050. How much of this difference can we explain by sample size
alone?

In this example, all of it. The uncorrected arcsine working SE is
1/(2\sqrt n) for a sample of size n without a finite-population
correction. A regression of log variance on log sample size will recover
this relationship exactly. We have learned how the SEs were calculated.
We still need to ask how well they describe sampling uncertainty.

[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
lets us examine this question by fitting a generalized variance function
(GVF) across rows of an estimates table. It takes the logarithm of each
supplied variance estimate as the response. By default it places a
fitted SE beside the original SE and leaves both point estimates,
`theta_raw` and `theta_hat`, unchanged. Smoothing is experimental and
requires a separate call.

The distinction matters in small-area estimation. In the Fay–Herriot
model, direct estimates of outcomes provide information about unobserved
area means. The model treats the sampling variances of the direct
estimates as known (Fay & Herriot, 1979, p. 271). Here we model
estimates of those variances. The resulting SEs do not give posterior
means for the schools.

Section 7 uses the 50 simulated pre-kindergarten sites in `prek_sim` to
examine the calculations. In Section 8 we generate binomial counts in a
separate experiment. There we know the population proportions, so we can
also assess the accuracy of the estimated variances.

## 2. Variances and predictors

For a given indicator at site j in year t, let n\_{jt} be the
denominator, s\_{jt} the selected SE and v\_{jt}=s\_{jt}^2 the variance
estimate. We know the reported SE but generally do not know the true
sampling variance. Both s\_{jt} and n\_{jt} must be finite and strictly
positive. Section 6 gives the remaining conditions.

| Quantity | Name in R | Interpretation |
|:---|:---|:---|
| \log v\_{jt} | `log_var` | Logarithm of the squared input SE |
| \log n\_{jt} | `log_n` | Logarithm of the denominator |
| \ell^{\mathrm{off}}\_{jt}=\log\[p^\*\_{jt}(1-p^\*\_{jt})\] | `p_offset` | Contribution of the estimated rate, defined in Section 4 |
| \tilde s\_{jt} | `se_smoothed` or `se_raw_smoothed` | SE obtained from the fitted log variance |

The choice of `scale` determines both the column we use and the default
regression we fit. With `scale = "se"` we use `se` on the scale named by
`estimate_scale`. With `scale = "se_raw"` we use `se_raw` on the
proportion scale and include the rate term in the table. If we estimated
the proportions with `vst = "none"`, the original SEs in the two columns
agree. The two default regressions can still yield different results.

## 3. The default log-linear model

For `method = "loglinear"` and `scale = "se"`, the default formula is
`log_var ~ log_n`. With `by = NULL` and no weights,
[`stats::lm()`](https://rdrr.io/r/stats/lm.html) estimates the intercept
\beta_0 and slope \beta_1 by ordinary least squares. Write
\varepsilon\_{jt} for the error in log variance.

\log v\_{jt} \\=\\ \beta_0 + \beta_1 \log n\_{jt} + \varepsilon\_{jt}.
\tag{M6.1}

For the arcsine example in Section 1, \log v=-\log 4-\log n. Thus we
expect an intercept of -\log 4 and a slope of -1.

With `scale = "se_raw"`, the default formula is
`log_var ~ log_n + offset(p_offset)`. An offset enters the regression
with coefficient one. Here v^{\mathrm{raw}}\_{jt} is the square of
`se_raw`.

\log v^{\mathrm{raw}}\_{jt} \\=\\ \beta_0 + \beta_1 \log n\_{jt} +
\ell^{\mathrm{off}}\_{jt} + \varepsilon\_{jt}. \tag{M6.2}

For an interior sample proportion \hat\pi, the usual plug-in variance is
\hat\pi(1-\hat\pi)/n. Subtracting the offset from its logarithm leaves
-\log n. In this case M6.2 also reproduces the supplied SE exactly.
Boundary adjustments and sampling corrections can change this
relationship.

Both default formulas treat columns named in `by` as factors and include
their main effects. For example, `by = "year"` allows the intercept to
vary by year while estimating a common slope.

### Returning from log-variance to SE

Suppose that, conditional on the predictors, the log variance has mean
\eta\_{jt} and normally distributed errors with a common variance
\sigma\_\varepsilon^2. The [log-normal mean
formula](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/Lognormal.html)
then gives

E(v\_{jt}\mid\text{predictors})=
\exp(\eta\_{jt}+\sigma\_\varepsilon^2/2).

Write \hat\eta\_{jt} for the predicted log variance, including any
offset. With `bias_correct = TRUE` (the default), the function
substitutes estimates for the two parameters and returns the square root
of the fitted variance.

\tilde v\_{jt}=\exp\\\left(\hat\eta\_{jt}
+\tfrac12\hat\sigma\_\varepsilon^2\right), \qquad \tilde
s\_{jt}=\sqrt{\tilde v\_{jt}}.

The estimate of \sigma\_\varepsilon^2 is `stats::sigma(fit)^2` for a
linear model and `summary(fit)$scale` for the additive model in Section
5. The square root of a conditional mean variance generally differs from
the conditional mean SE. With `bias_correct = FALSE`, the function omits
the half-variance term. Under the same assumptions, \exp(\eta\_{jt}) is
the conditional median of the variance inputs.

The half-variance adjustment depends on the assumed distribution.
Jensen’s inequality alone cannot supply it. A common adjustment needs
separate justification if the errors depart from normality or their
variance differs across rows. The calculation also treats the fitted
parameters as fixed. It does not account for uncertainty in the
regression or guarantee an unbiased estimate of the true sampling
variance. The `bias_correction` argument to
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
concerns the original SE calculation and is a separate choice.

## 4. The Wilson-centered raw-scale offset

At a site with C\_{jt} cases among n\_{jt} students, write
\hat\pi\_{jt}=C\_{jt}/n\_{jt}. For an interior proportion, M6.2 uses
p^\*\_{jt}=\hat\pi\_{jt}. When all or none of the students are cases,
the logarithm of \hat\pi\_{jt}(1-\hat\pi\_{jt}) is undefined. On these
flagged rows the function uses the Wilson score center (Wilson, 1927),
with z=\Phi^{-1}(0.975).

p^\*\_{jt} \\=\\ \frac{\hat\pi\_{jt} + z^2/(2n\_{jt})}{1 + z^2/n\_{jt}}
\\=\\ \frac{C\_{jt} + z^2/2}{n\_{jt} + z^2}.

Taking z\approx 2 gives the related plus-four center (Agresti & Coull,
1998). Using the Wilson center in this offset is a choice made in
sitemix. The function keeps p^\*\_{jt} away from zero and one at machine
precision before computing `p_offset = log(p_star * (1 - p_star))`.

For example, with zero cases among ten students, p^\* is about 0.139 and
`p_offset` is about -2.124. A custom formula can use `offset(p_offset)`
directly. The point estimate remains zero. The offset changes a
predictor only. If the supplied SE is zero, the row still cannot enter a
regression of log variance.

### Inputs with a finite-population correction

Suppose the n students are a simple random sample drawn without
replacement from a roster of N\>n students. The supplied SE already
reflects the finite-population correction (FPC). For the plug-in arcsine
calculation with `anscombe = FALSE`, define q=(N-n)/(N-1). The supplied
variance is q/(4n), giving

\log(s^2)=-\log 4-\log n+\log q.

If q varies with sample size, the fitted slope in M6.1 can differ from
-1. The default formula includes no separate FPC offset. For Anscombe or
bias-corrected inputs use the corresponding SE calculations in [Binomial
standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md).
At a census the sampling SE for the finite population is zero, and the
regression excludes the row.

The sampling fields continue to describe the original design calculation
after smoothing. Their presence gives no assurance that the fitted SE
estimates uncertainty under that design.

## 5. An additive model for a curved relationship

A constant slope may be too restrictive. With `method = "gam"`,
`scale = "se"` and `by = NULL`, the default generalized additive model
(GAM) replaces the linear term in M6.1 with a smooth function f of log
sample size.

\log v\_{jt} \\=\\ \beta_0 + f(\log n\_{jt}) + \varepsilon\_{jt}.
\tag{M6.3}

This option requires the `mgcv` package. In its call to
[`mgcv::gam()`](https://stat.ethz.ch/R-manual/R-devel/library/mgcv/html/gam.html),
sitemix specifies `method = "REML"` to select smoothness by restricted
maximum likelihood. The default model has Gaussian errors and an
identity link. Under the usual settings,
[`mgcv::s()`](https://stat.ethz.ch/R-manual/R-devel/library/mgcv/html/s.html)
uses a thin plate regression spline for `s(log_n)`. Its penalty limits
the curvature of the fitted relationship. The default formula adds
`offset(p_offset)` for `scale = "se_raw"` and factor main effects for
columns named in `by`.

The spline and penalty are standard tools in additive models (Wood,
2017). Here we apply them to log variance estimates. A more flexible fit
need not give better estimates of sampling variance or better interval
coverage. If you change the family or error structure, reconsider the
log-normal interpretation of the transformation in Section 3.

## 6. Which rows are fitted

Consider the 50 simulated sites in `prek_sim`. All 50 have positive,
finite SEs and denominators in 2024 for the indicator examined below.
Only 27 have between 11 and 29 students. Switching from `scope = "all"`
to `scope = "tier2"` would therefore change whether we can fit a model
at the default minimum of 50 rows.

The function first checks the estimates table. It rejects a table
containing rows from a suppression sensitivity analysis, where the
variance is unidentified. Rows with missing SEs due to suppression may
remain in the table. The following rules determine which rows contribute
to both fitting and prediction.

- With `scope = "all"` (default), exclude suppressed rows and use rows
  with a positive, finite denominator and a positive, finite selected
  SE.
- With `scope = "tier2"`, also require 11\le n\le29. The limits are
  fixed. Changing `accountability_n` or the corresponding
  `flag_below_accountability` does not move them. The Tier 2 definition
  in
  [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  uses an adjustable reporting threshold.
- If you supply `min_n`, require `n >= min_n` as well.

The alternative column retains the input SE on all other rows, including
a zero for an exact census and a missing value for a suppressed
estimate. If fewer than `min_rows` rows qualify, the whole column copies
the selected SE and `var_method_smoothed` copies `var_method`. Both
summary attributes record `status = "skipped"`. Neither original SE
column changes, even with `overwrite = TRUE`. It adds no new residuals,
fitted model or saved pre-smoothing values.

### Warnings and fit diagnostics

First check `attr(result, "smoother_fit_summary")$status`, where
`result` is the returned table. A copied SE and a fitted SE that happens
to equal the input can look identical. The following warnings help
distinguish these cases and identify assumptions worth checking.

| Warning | What to check |
|:---|:---|
| `sitemix_warning_smoother_skipped` | Fewer than `min_rows` rows qualified. Count the eligible rows before interpreting the alternative column. |
| `sitemix_warning_smoother_multi_year_default` | Eligible rows span several years with `by = NULL`. A year effect allows a different intercept. For separate fits, call the function on each year’s data. |
| `sitemix_warning_unexpected_slope` | For a log-linear fit to `se` with only arcsine or Anscombe-arcsine rows eligible, the finite `log_n` coefficient differs from -1 by more than 0.15. Check which adjustments the input SEs include. |
| `sitemix_warning_raw_scale_smoothing` | The first `scale = "se_raw"` request after loading the package prompts a reminder about the offset. A custom formula needs its own term for the rate. |

The `smoother_fit_summary` attribute gives the formula, eligible row
count and relation to any covariance matrices. For a completed fit it
also reports rank, convergence, prediction checks and model summaries.
The `smoothing` attribute gives the settings and indices of the eligible
rows. With `return_diagnostics = TRUE`, a completed fit adds
`residual_log_var` and the `smoother_fit` attribute.

A custom formula must have `log_var` on the left and use the terms
listed in
[`?sm_smooth_variance`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md).
The fit must include every eligible row, have full rank and positive
residual degrees of freedom, and give finite coefficients, residuals and
predictions. A GAM must also report convergence. A failed check stops
the calculation. A returned fit can still carry an optimization warning,
as Section 8 illustrates.

### Overwrite and covariance matrices

With `overwrite = FALSE`, compare the fitted SE with the original one in
the same row. Read `se_smoothed` alongside `se`, or `se_raw_smoothed`
alongside `se_raw`. The column `var_method_smoothed` describes the
current alternative.

With `overwrite = TRUE` and a successful fit, the selected column also
changes on eligible rows.

- Selecting `"se"` replaces `se` alone. Even on untransformed rows it
  can then differ from `se_raw`.
- Selecting `"se_raw"` replaces `se_raw` and also updates `se` where
  `estimate_scale = "none"`. Rows with transformed estimates keep their
  transformed SEs.

Wherever `se` changes, `var_method` records the fitted method. For each
column replaced, `se_pre_smoothing` or `se_raw_pre_smoothing` saves the
values just before the latest replacement. Save the initial estimates
separately if you plan to fit more than once.

Smoothing leaves every covariance matrix in `V` unchanged. Suppose a
matrix on the selected scale has a diagonal equal to the original
squared SE. Replacing the SE could break that equality. If enough rows
qualify for a fit and one of them has a matrix on that scale, a call
with `overwrite = TRUE` stops (`sitemix_error_smoothing_v_stale`). If
too few rows qualify, the fit is skipped, and both the SEs and `V` stay
as they are. A matrix on a different scale can remain in the table.
Check `attr(result, "smoothing")$v` for the scales compared.

Keep the alternative and `var_method_smoothed` together. The package
checks them by site, year and indicator, including after a skipped fit.
Selecting only the original set of columns and any required FPC fields
discards the fit details. In that case
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
reports `smoothing_present = FALSE`. Any overwritten SE and its method
label remain in the table. Return to the saved input for the original
values.

## 7. Fits to the simulated sites

We estimate the proportion of students eligible for free or
reduced-price meals (FRPM) in 2024 at each of the 50 simulated sites. We
then fit M6.1 to the arcsine SEs. All 50 rows qualify.

``` r

library(sitemix)
library(dplyr)

est <- prek_sim |>
  filter(year == 2024) |>
  sm_estimate(family = "binomial", indicator = "frpm")

arcsine_fit <- est |>
  sm_smooth_variance(method = "loglinear", return_diagnostics = TRUE)
sm_plot_smoothing(arcsine_fit)
```

![Smoothed against original arcsine standard errors for 50 sites. Every
point lies on the dashed line of
equality.](m6-variance-smoothing-theory_files/figure-html/arcsine-fit-1.png)

Every point lies on the dashed line. The fit returns the SEs we gave it,
since they follow (M6.1) without error. The figure would look the same
if the SEs described the sampling uncertainty poorly.

On the proportion scale the rate matters as well. We fit M6.2, and then
the same model without the offset, so that the fitted SE can depend on
sample size alone.

``` r

with_rate <- est |>
  sm_smooth_variance(
    method = "loglinear", scale = "se_raw", return_diagnostics = TRUE
  )
#> Warning: Raw-scale variance smoothing is using a scale-aware default offset.
#> ✖ Expected `` raw-scale model includes the rate-dependent offset `p_offset` ``.
#> ℹ Actual: `` `scale = "se_raw"` requested ``.
#> ℹ Fix: If you override `formula`, include `offset(p_offset)` or another rate-dependent term.
without_rate <- est |>
  sm_smooth_variance(
    method = "loglinear", scale = "se_raw", formula = log_var ~ log_n,
    return_diagnostics = TRUE
  )

sm_plot_smoothing(without_rate)
```

![Smoothed against original standard errors of the proportions, in
percentage points, from the model without the offset. Fifteen of 50
sites lie above the dashed line of equality, the farthest at 15.1
against 10.5 points, and 35 lie below
it.](m6-variance-smoothing-theory_files/figure-html/raw-fit-1.png)

``` r


bind_rows(
  "arcsine" = coef(attr(arcsine_fit, "smoother_fit")),
  "raw, with offset" = coef(attr(with_rate, "smoother_fit")),
  "raw, without offset" = coef(attr(without_rate, "smoother_fit")),
  .id = "model"
)
#> # A tibble: 3 × 3
#>   model               `(Intercept)`  log_n
#>   <chr>                       <dbl>  <dbl>
#> 1 arcsine                     -1.39 -1    
#> 2 raw, with offset             0    -1    
#> 3 raw, without offset         -1.75 -0.935
```

The table gives the intercept and slope of each fit. For the first two
they are the values we derived in Section 3, -\log 4\approx-1.386 and -1
on the arcsine scale and zero and -1 on the proportion scale. A figure
for the second fit would again show all points on the line.

Without the offset, sites of the same size receive the same SE whatever
their rate. S001 has nine students and a rate of 11.1%, and its SE rises
from 10.5 to 15.1 percentage points. S003 has eight students and a rate
of 50%, and its SE falls from 17.7 to 16.0. The binomial model gives us
no reason to make these changes. The offset keeps the dependence on the
rate in the fit.

Finally suppose the target at each site is a finite population twice the
size of the sample.

``` r

sampled_half <- system.file(
  "extdata", "prek_sim_counts.rds", package = "sitemix"
) |>
  readRDS() |>
  filter(year == 2024) |>
  select(site_id, year, n_jt, c_jt_frpm)

half_fit <- sampled_half |>
  sm_estimate_from_counts(
    family = "binomial", indicator = "frpm", fpc = 2 * sampled_half$n_jt
  ) |>
  sm_smooth_variance(method = "loglinear")

half_fit |>
  filter(site_id == "S001") |>
  select(site_id, n, population_size, fpc_variance_multiplier, se, se_smoothed)
#> # A tibble: 1 × 6
#>   site_id     n population_size fpc_variance_multiplier    se se_smoothed
#>   <chr>   <int>           <dbl>                   <dbl> <dbl>       <dbl>
#> 1 S001        9              18                   0.529 0.121       0.121
```

At S001 we now sample nine of 18, so the variance multiplier is 9/17.
The SE is about 0.1213 and its fitted alternative about 0.1207. The
multiplier varies with sample size, and the fit absorbs only part of
that variation. The columns that describe the sampling design are
unchanged. They describe the original SE and not the fitted one. To
assess the accuracy of fitted SEs, we need a known target.

## 8. What the fixed simulation shows

Does a fitted SE give a more accurate estimate of variance, an interval
with coverage closer to 95%, or more accurate weights? These questions
can yield different answers even with the same point estimates.

### Design and comparisons

In each of 60 replicates we generated independent binomial counts for 84
combinations of a denominator n and a population proportion p. The 12
denominators ranged from 8 to 150 and the seven proportions from 0.02 to
0.98. To form four strata, we crossed n\le20 versus n\>20 with rates
near a boundary (p\le0.10 or p\ge0.90) versus rates in between.

The initial estimates used `vst = "arcsine"`,
`boundary_method = "wilson_floor"` and `min_n = 1`, with no FPC. Within
each replicate we fit both models on each scale using all eligible rows,
`min_rows = 50`, `bias_correct = TRUE` and `overwrite = FALSE`. The
proportions and transformed estimates were the same for all three SE
choices on their respective scales.

The simulation script calculates the variance targets separately from
the package. With `scale = "se_raw"` the target is the exact binomial
variance p(1-p)/n, and both fitted models include the rate offset. With
`scale = "se"` the target is the arcsine working approximation 1/(4n).
This approximation can differ from the finite-sample variance of the
transformed proportion.

We compare the methods in three ways.

- **Variance accuracy.** For estimated variance \hat v and target v,
  average \[(\hat v-v)/v\]^2 over the simulated rows. This is the
  relative mean squared error (MSE) in the table.
- **Coverage.** Center a symmetric normal interval on the sample
  proportion or its arcsine square root and use the selected SE. Count
  the fraction of intervals containing p or \arcsin\sqrt p,
  respectively.
- **Weights.** Within a replicate, normalize the 1/\hat v weights to sum
  to one. Do the same for 1/v. Half the sum of the absolute differences
  gives the total variation distance. The table averages this distance
  over replicates. We did not fit a hierarchical model.

### Results on the proportion scale

| Method     | Relative variance MSE | 95% interval coverage | Weight distance |
|:-----------|----------------------:|----------------------:|----------------:|
| Unsmoothed |                0.7404 |                0.9373 |          0.1984 |
| Loglinear  |                1.5980 |                0.9452 |          0.2042 |
| GAM        |                1.5889 |                0.9442 |          0.2047 |

Both fitted models moved pooled coverage closer to 95%. For the
log-linear fit the change was about 0.8 percentage points, from 93.73%
to 94.52%. Yet relative variance MSE more than doubled for each fit, and
the estimated weights moved slightly farther from the target weights.
The improvement in pooled coverage alone would give an incomplete
account of this comparison.

### Results on the arcsine scale

All three calculations reproduced 1/(4n) to numerical precision. The
proportion of intervals covering \arcsin\sqrt p was about 0.9101 for
each. Even the original SE, which agrees with the working target by
construction, gave coverage well below 95% on this grid.

There is an additional limitation for the GAM. The simulation script
suppresses warnings during fitting. We reran it with warning collection
enabled using sitemix 1.0.0, R 4.6.2 and `mgcv` 1.9-4 on macOS (Apple
silicon). **Each of the 60 arcsine GAM fits issued an optimization
warning** (“Fitting terminated with step failure”). Each fit also
reported `converged = TRUE`. We observed no such step warning in the 60
raw-scale GAM fits or in either set of log-linear fits.

The two runs returned identical simulation values. On the arcsine scale
the response is already an exact linear function of log sample size.
Reproducing that line tells us little about how well a spline can
estimate an unknown relationship. The numerical agreement does not
establish that smoothness selection succeeded.

### How far do the results extend?

The script compares each fitted method with the original SEs on the same
scale. It requires all five conditions below.

1.  Pooled relative MSE falls by at least 10%.
2.  Relative MSE rises by no more than 10% in any of the four strata.
3.  The absolute difference between pooled coverage and 0.95 rises by at
    most 0.01.
4.  The corresponding increase is at most 0.03 in each stratum.
5.  The average weight distance falls by at least 5%.

The script counted a tie when both relative MSEs were at most 10^{-20}
or both weight distances were at most 10^{-12}, respectively. None of
the four combinations of method and scale met every criterion. This
comparison gives us little reason to replace the original SEs for these
data.

The experiment used one grid of independent binomial counts. It included
no finite-population sampling, suppression, covariance matrices, trends
across years or subsequent hierarchical analysis. In other applications,
the accuracy of generalized variance functions has depended on how
observations were grouped and on how rarely particular groups occurred
(Siems & Münnich, 2025). That study examined other models and data. For
a new set of sites, assess the proposed SEs under the sampling design
and for the comparisons you intend to make.

### Reproducing the comparison

The examples in Section 7 use only the installed package. The separate
simulation uses `tools/ci/audit-smoothing-simulation.R` in the
development repository. The script is excluded from the package archive
and installation. From the repository root, with the development
dependencies and `mgcv` installed, run
`Rscript --vanilla tools/ci/audit-smoothing-simulation.R --seed=20260712 --reps=60`.
This command reproduces the numerical comparison with the script’s usual
warning suppression. To see the fit warnings, run a copy in the same
directory with the call to `suppressWarnings` removed from
`.sm_simulation_fit_alternatives()`.

For a worked GAM example, see [Variance smoothing and Fréchet
sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md).
That example uses untransformed estimates and the default
`scale = "se"`, so it omits the rate offset. For the assumptions behind
the dependence calculations, see [Pairwise Fréchet bounds and projected
dependence
scenarios](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md).

## References

Agresti, A., & Coull, B. A. (1998). Approximate is better than “exact”
for interval estimation of binomial proportions. *The American
Statistician*, *52*(2), 119–126.
<https://doi.org/10.1080/00031305.1998.10480550>

Fay, R. E., & Herriot, R. A. (1979). Estimates of income for small
places: An application of James-Stein procedures to census data.
*Journal of the American Statistical Association*, *74*(366), 269–277.
<https://doi.org/10.1080/01621459.1979.10482505>

Siems, I., & Münnich, R. (2025). Assessing the quality of generalized
variance functions. *AStA Wirtschafts- Und Sozialstatistisches Archiv*,
*19*(3–4), 205–221. <https://doi.org/10.1007/s11943-025-00365-5>

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, *22*(158), 209–212.
<https://doi.org/10.1080/01621459.1927.10502953>

Wood, S. N. (2017). *Generalized additive models: An introduction with
R* (2nd ed.). Chapman; Hall/CRC. <https://doi.org/10.1201/9781315370279>
