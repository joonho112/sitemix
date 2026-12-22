# Understanding returned estimates and uncertainty

Abstract

Find the proportion, standard error and covariance matrix for a
particular site and year. This reference explains which quantities share
a scale, what the diagnostic tables check, and which information
survives when you select rows or prepare a report.

At site S001 in 2024, one of nine students was eligible for free or
reduced-price meals. A row of estimates for this site gives both 0.111
and 0.340. Which number should we report? Which standard error belongs
with it? And if we compare meal eligibility with SNAP enrollment, which
covariance should we use?

``` r

library(sitemix)
library(dplyr)

est <- prek_sim |>
  filter(year == 2024) |>
  sm_estimate(
    family = "multivariate", indicators = c("frpm", "snap"), vjt = TRUE
  )

s001 <- est |>
  filter(site_id == "S001")
s001
#> sitemix_estimates: 2 rows x 20 columns | family=multivariate | role=summary_uncertainty
#> groups=1 sites=1 years=1 indicators=2 V=TRUE K=TRUE
#> # A tibble: 2 × 20
#>   site_id  year indicator theta_raw theta_hat se_raw    se     n n_eff
#>   <chr>   <int> <chr>         <dbl>     <dbl>  <dbl> <dbl> <int> <dbl>
#> 1 S001     2024 frpm          0.111     0.340  0.105 0.167     9     9
#> 2 S001     2024 snap          0.222     0.491  0.139 0.167     9     9
#> # ℹ 11 more variables: estimate_scale <chr>, transform <chr>, var_method <chr>,
#> #   flag_small_n <lgl>, flag_zero_cell <lgl>, input_mode <chr>,
#> #   flag_suppressed <lgl>, framing <chr>, flag_below_accountability <lgl>,
#> #   V <list>, K <int>
```

In the console a line above the table also gives the number of sites,
years and indicators. Below, `x` stands for any result of
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
or the functions for counts and published tables. Use `names(x)` for the
columns and `names(attributes(x))` for information carried with the
table. The data are simulated.

## Read the scalar estimates

A `sitemix_estimates` tibble has one row per combination of `site_id`,
`year` and `indicator`. These three columns identify an estimate. A
subgroup can form part of the site identifier or serve as an indicator,
depending on how the original table was arranged.

### Which estimate and standard error go together?

| To report | Estimate | Standard error |
|:---|:---|:---|
| A proportion | `theta_raw` | `se_raw` |
| A percentage | `100 * theta_raw` | `100 * se_raw` in percentage points |
| An estimate on the scale in `estimate_scale` | `theta_hat` | `se` |

For S001, `theta_raw` is 1/9. Under independent sampling with a common
probability of eligibility, the estimate is 11.1% with an estimated
standard error (SE) of 10.5 percentage points. The default arcsine
square-root transformation gives `theta_hat` of 0.340 and `se` of 0.167.
Both numbers in this second pair are on the transformed scale.

The first 18 columns of a current result include the three identifiers,
these two pairs and the fields below.

| Field | How to read it |
|:---|:---|
| `n` | Denominator for the proportion. When a publisher hides the denominator, this can be an upper bound. |
| `n_eff` | Denominator used to calculate the transformed SE. This field has a specific meaning here, separate from a survey effective sample size. |
| `estimate_scale`, `transform` | The scale of `theta_hat` and `se` and the transformation used to obtain the estimate. |
| `var_method` | The calculation used for `se`. For example, `"arcsine_vst"` identifies the usual arcsine SE. |
| `input_mode` | Student records (`"student_level"`), counts (`"counts_full_suff"`) or published counts (`"aggregate"`). |
| `framing` | Whether subgroups were treated as sites or as indicators, when specified. |
| `flag_small_n`, `flag_below_accountability` | Whether `n` falls below `min_n` or `accountability_n`, respectively. Neither flag removes the row. |
| `flag_zero_cell` | `TRUE` for an observed zero or one, `FALSE` for an interior proportion and `NA` for a suppressed numerator. |
| `flag_suppressed` | Whether the publisher withheld the count. |

With `vst = "none"` the two point estimates agree. The other reported
scales are `"arcsine"`, `"arcsine_anscombe"` and `"logit"`. The Anscombe
adjustment uses n+3/4 in the point transformation and n+1/2 for `n_eff`.
It leaves `theta_raw` unchanged. Otherwise `n_eff` equals `n` on
observed rows. A boundary rule can supply a positive `se_raw` when
`theta_raw` is zero or one. See [Binomial standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
for these calculations.

### When a published count is missing

A published table with no suppressed rows can have the same 18 columns
as a result from student records. When the table includes suppressed
counts, `estimate_status` distinguishes three cases.

| `estimate_status` | What the row contains |
|:---|:---|
| `"identified"` | A proportion and its SE on each scale. |
| `"suppressed_missing"` | A retained row with both estimates and both SEs missing. This is the result of `suppression = "drop"`. |
| `"suppression_sensitivity"` | The four ordinary values remain missing. Separate columns describe an assumed variance calculation. |

For a sensitivity calculation, `sensitivity_probability` is the assumed
probability, `sensitivity_n` the observed denominator, and
`sensitivity_var_raw` and `sensitivity_var` the variances on the raw and
reported scales. Neither variance is an SE for an observed estimate. The
method and the analyst’s acknowledgement appear in `sensitivity_method`
and `sensitivity_acknowledged`.

For example, if the denominator is four, a probability of one half gives
a raw sensitivity variance of 0.25/4=0.0625. If the publisher also hides
the denominator, `n` and `n_eff` can instead contain
`suppressed_n_bound`. The method then reads
`"unquantified_hidden_denominator"`. The sensitivity denominator and
both variances are missing. A bound of ten makes `flag_small_n` false at
the default threshold even if fewer than ten students contributed.
Consult the source table and
`attr(x, "suppression")$denominator_observed_on_suppressed`. [Sampling
uncertainty from published
aggregates](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md)
illustrates both cases.

### After variance smoothing

The default call to
[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
retains the original columns and adds `se_smoothed`. With
`scale = "se_raw"`, it adds `se_raw_smoothed` instead. Keep the
alternative with `var_method_smoothed`. Rows outside the fit retain
their input SE, as do all rows when the fit is skipped.

A successful overwrite saves the previous values of each column it
replaces in `se_pre_smoothing` or `se_raw_pre_smoothing`. With several
fits, these are the values immediately before the last replacement.
Replacing `se` leaves `se_raw` unchanged. Replacing `se_raw` also
updates `se` on untransformed rows. When `se` changes, `var_method`
changes with it. A completed fit with `return_diagnostics = TRUE` adds
`residual_log_var` and retains the model in `attr(x, "smoother_fit")`.

The smoother leaves covariance matrices unchanged. An overwrite that
would replace an eligible SE on the scale of a stored matrix stops with
`sitemix_error_smoothing_v_stale`. If a matrix on another scale remains,
interpret it using the original SEs. See [Experimental models for
variance
smoothing](https://joonho112.github.io/sitemix/articles/m6-variance-smoothing-theory.md)
for the conditions on a fit.

### Keep the sampling history with the result

Attributes describe the analysis that produced the rows. For example,
`attr(x, "family")` identifies the estimation family. The table below
gives the names to use as the second argument to
[`attr()`](https://rdrr.io/r/base/attr.html).

| Information | Attributes |
|:---|:---|
| Estimation | `family`, `sitemix_role` (usually `"summary_uncertainty"`) and an optional `description` |
| Student records | `student_counts`, including groups no longer represented in the estimates |
| Published counts | `aggregate_case` (D0 or D1) and `suppression`, including the rule for hidden denominators |
| Several published rates | `sampling_relation`, `denominator_pattern`, `d1_regime` and a table by site and year in `d1_regime_by_group` |
| Smoothing | `smoothing` for settings and eligible rows, `smoother_fit_summary` for the outcome of the fit and, if requested and fitted, `smoother_fit` |
| Sampling and variance calculations | `sm_design` and `sm_design_version`, used to check the settings against the rows |

For example, a request for bias correction can matter even if every
observed proportion was zero or one and no interior estimate received
the correction. The object retains the request. Editing an SE or
`var_method` or removing design information can cause an error during
assignment, extraction or a subsequent call to
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md).
Recover a saved result or re-estimate from the source data. Neither
[`rbind()`](https://rdrr.io/r/base/cbind.html) nor
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
can combine separately estimated sampling histories. For a joint
analysis, combine compatible inputs before estimating.

A result saved with version 0.3.1 can lack the sampling history. For an
otherwise valid object, run `d <- sm_diagnose(x, verbose = FALSE)`. If
`attr(d, "design_status")` is `"unverified"`, the diagnostic table omits
`student_counts`. You can still inspect the estimates and extract a
plain table. Re-estimate from the original inputs before smoothing or
using either Fréchet calculation. Restoring a class label cannot recover
the sampling information.

## Retain the finite-population information

When `fpc` supplies the size N of a fixed population, the result adds
eight columns. The calculations assume simple random sampling without
replacement. Without `fpc` these columns are absent from the estimates.

| Field | Meaning |
|:---|:---|
| `population_size` | Size N of the population of interest for that site and year |
| `sampling_fraction` | Fraction observed, n/N |
| `sampling_design` | `"SRSWOR"` |
| `variance_rule` | `"plugin"` or `"design_corrected"` |
| `fpc_variance_multiplier` | Conventional factor q=(N-n)/(N-1) for N\>n, zero for a census |
| `fpc_se_multiplier` | \sqrt q |
| `variance_multiplier_applied` | Factor used for this row relative to the same variance rule without a finite population correction |
| `se_multiplier_applied` | Square root of the applied variance factor |

The plug-in calculation and boundary substitutes use q. A corrected
interior variance uses (N-n)/N. The two variance multipliers need not
agree even in a single row. At a census both are zero, including when
N=n=1. None of these choices changes `n_eff`. [Binomial standard errors
and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
explains the denominators behind the two rules.

Suppose three of eight sampled students meet a criterion at a site whose
roster has twenty.

``` r

est_fpc <- tibble(site_id = "F", year = 2024L, n_jt = 8L, c_jt_rate = 3L) |>
  sm_estimate_from_counts(
    family = "binomial", indicator = "rate", fpc = 20
  )

est_fpc |>
  as.data.frame() |>
  select(n, n_eff, population_size:variance_rule) |>
  glimpse()
#> Rows: 1
#> Columns: 10
#> $ n                           <int> 8
#> $ n_eff                       <dbl> 8
#> $ population_size             <dbl> 20
#> $ sampling_fraction           <dbl> 0.4
#> $ fpc_variance_multiplier     <dbl> 0.6315789
#> $ fpc_se_multiplier           <dbl> 0.7947194
#> $ variance_multiplier_applied <dbl> 0.6315789
#> $ se_multiplier_applied       <dbl> 0.7947194
#> $ sampling_design             <chr> "SRSWOR"
#> $ variance_rule               <chr> "plugin"
```

The sample covers 8/20=0.4 of the roster. Both variance factors are
(20-8)/(20-1)=12/19, about 0.632. The corresponding factors for the SE
are about 0.795. The denominator `n_eff` remains eight.

### Select columns according to their use

| Expression or operation | Result |
|:---|:---|
| `x["n"]` | A one-column tibble |
| `x[, "n", drop = TRUE]` | A vector of denominators |
| `x[, "V", drop = TRUE]` | A list of covariance objects when `V` is present |
| `x[c("site_id", "theta_hat")]` | A tibble without the estimation class |
| `as.data.frame(x)` | A data frame with all column contents, including any matrices, without the top-level estimation attributes |
| Filter a current result to complete sites and years | The estimate class and the settings for the retained estimates |

To keep a current `sitemix_estimates` object, retain the first 18
columns in their original order, from `site_id` through
`flag_below_accountability`. Removing, moving or renaming one of those
columns produces a plain tibble. If the first 18 remain and `fpc` was
supplied, removing even one of the eight design fields raises
`sitemix_error_design_lost`. This applies to both samples and censuses.
Renaming a matrix or linked smoothing column can also raise an error.
For a report, convert to a data frame first, then select and rename the
columns you need.

The distinction also matters with `dplyr`. Filtering one binary
indicator to one site can preserve the estimation class. Selecting just
the site and proportion gives an ordinary table. A subset of student
estimates can still contain the original site identifiers in its
attributes. Review the rows, identifiers and list columns before sharing
a report.

## Read the diagnostic fields together

Call `sm_diagnose(x, verbose = FALSE)` for the summary. Change `level`
to locate individual estimates or matrices. At each level,
`diag_severity` gives the most serious finding and `diag_notes`
describes the findings.

| `level` | Unit of observation | Where to look |
|:---|:---|:---|
| `"summary"` | One row for the result | `n_cells` counts estimates, including unavailable rows. `n_groups` counts sites and years in combination. |
| `"row"` | One row per estimate | The original fields plus `diag_warnings` and `diag_errors`. These codes are separate from warnings or errors issued by R. |
| `"vcov"` | One row per site and year | Requires `V`. Check `repeated_v_equal`, `psd_ok`, `row_sum_zero_ok` where applicable, and the two scales. |

### Who contributed to each estimate?

For a result from student records, let
`d <- sm_diagnose(x, verbose = FALSE)`. Compare `n_original_input` with
`n_original_complete`. A site-year with no complete records contributes
to `n_original_dropped_groups` but has no estimate. In
`attr(d, "student_counts")`, `n_input`, `n_complete` and `dropped`
describe each original group. The diagnostic field `in_current` shows
which groups are still present after filtering. The summary counts their
complete records once in `n_current_complete`, even when a student
contributes to several indicators.

When a publisher suppresses a count, use the row diagnostics to check
`suppression_sensitivity_role` and
`sensitivity_numeric_variance_available`. Even an acknowledged
sensitivity calculation can lack a numerical variance when the
denominator is hidden.

The summary fields `min_n`, `median_n` and `max_n` describe observed
denominators and exclude bounds on hidden counts. Counts of size flags
can include those bounds. The field `n_flag_both` counts rows with both
a small denominator and an observed boundary proportion. Each observed
`var_method` also has a count named `n_var_method_<label>`.

### Which uncertainty checks passed?

| Summary field | Interpretation |
|:---|:---|
| `n_identified`, `n_suppressed_missing`, `n_suppression_sensitivity` | Counts of rows with an estimate, a retained missing value or a separate sensitivity calculation |
| `scalar_uncertainty_finite` | At least one estimate is identified and all identified `theta_hat` and `se` values are finite |
| `scalar_se_positive` | At least one estimate is identified and every identified `se` is positive |
| `n_zero_uncertainty_census` | Identified census rows with zero SEs on both scales |
| `scalar_se_nonpositive_unexplained` | An identified row has a finite, nonpositive reported SE that the census rule cannot explain |
| `indicator_scale_consistent` | Each indicator uses one estimate scale |
| `v_present`, `v_valid` | Whether the result contains `V` and whether the matrices passed validation |
| `estimate_vcov_scale_compatible` | Whether the reported estimate and matrix scales agree |
| `smoothing_present`, `smoothing_provenance_valid` | Whether smoothing settings remain and whether they agree with the result |
| `smoothing_v_relation`, `v_stale` | How the smoothing scale relates to the matrix scale and whether an unchanged matrix accompanies replaced SEs on a matching scale |

Without `V`, validity and scale compatibility are `NA`. A valid raw
matrix can accompany transformed estimates. In that case
`v_valid = TRUE` and `estimate_vcov_scale_compatible = FALSE`. Without
smoothing, `smoothing_provenance_valid` is `NA` and `v_stale` is
`FALSE`. Dropping the active alternative SE can discard the detailed fit
attributes. A later `smoothing_present = FALSE` cannot rule out an
earlier overwrite. Consult `var_method` and the original estimates.

## Choose rows for inverse-variance weighting

Suppose we plan to use the reported estimates with weights 1/s^2, where
s is `se`. A row needs an identified, finite `theta_hat` and a finite,
strictly positive `se`. For proportions use `theta_raw` and `se_raw`
instead. A census can have zero sampling uncertainty for a well-defined
population. Its reciprocal variance is undefined. A suppressed count,
even with a sensitivity variance, supplies no observed rate to weight.

Keep these rows in the report and record why they were excluded from the
calculation. A column such as `has_weight` below marks the rows that can
receive a weight. [Using estimates and covariance matrices in further
analyses](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md)
compares these cases for a single site.

``` r

est |>
  as_tibble() |>
  mutate(
    has_weight = is.finite(theta_hat) & is.finite(se) & se > 0
  ) |>
  count(indicator, has_weight)
#> # A tibble: 2 × 3
#>   indicator has_weight     n
#>   <chr>     <lgl>      <int>
#> 1 frpm      TRUE          50
#> 2 snap      TRUE          50
```

All 50 sites have a weight for both indicators. A finite weight alone
does not establish the assumptions of a subsequent model. The analyst
chooses and fits that model separately.

## Which scenarios return a matrix?

Set `vjt = TRUE` to request a covariance matrix for each site and year.
For a direct estimate, the appropriate pair of columns depends on what
was observed.

| Input | Estimate to use with `V` | Matrix and diagonal |
|:---|:---|:---|
| A, one binary outcome | `theta_hat` | One entry, `se^2` |
| B, overlapping outcomes | `theta_raw` | Joint counts determine the covariances. The diagonal equals `se_raw^2`. |
| C, exclusive and exhaustive categories | `theta_raw` | Multinomial covariance. A category with proportion zero or one has a zero row and column. |
| D0, one published proportion | `theta_hat` | One entry, `se^2` |
| D1, several published proportions | `theta_hat` | The diagonal equals `se^2`. Off-diagonal zeros assume working independence. |

For B, counts alone support a matrix for two or three indicators after a
check of the joint counts. With four or more, supply student records for
a matrix. Counts still support separate estimates without `V`. For D0
and D1, any suppressed row precludes a matrix. Fréchet scenarios are
returned separately.

## Match a covariance matrix to its estimates

Each indicator row for the same site and year contains a copy of the
same `sm_vcov` object in `V`. Use the matrix once for the entire group.
For row `i`, let `v <- x$V[[i]]`. Then `as.matrix(v)` gives the named
numeric matrix. Keep `v` to interpret its entries. The methods for
`print(v)`, `format(v)` and `as.matrix(v)` check the matrix and can stop
if its contents and labels disagree.

| Question | Fields on `v` |
|:---|:---|
| Which estimates belong here? | `site_id`, `year` and `indicator_order` identify both axes of `matrix`. |
| What was estimated? | `family` and `vcov_method` distinguish a single proportion, joint binary outcomes (`"sur"`), multinomial proportions and working independence. |
| What is the scale? | `estimate_scale` describes the reported point estimate. `vcov_scale` describes the matrix. `diag_contract` tells which squared SEs to compare with the diagonal. |
| Which denominators apply? | `n_jt` and `n_eff` give common denominators where available. If denominators vary, consult the rows. |
| Which adjustments apply? | `matrix_boundary_rule` describes the matrix treatment of boundary proportions. `scalar_correction_rule` gives the individual SE rules in indicator order. |
| What is the rank? | `matrix_rank` gives the numerical rank except for C, where it records `positive_support - 1`. The latter counts one fewer than the number of categories with positive counts. |
| Was the matrix adjusted for roundoff? | `psd_repair` records any adjustment for positive semidefiniteness. |

The matrix also records the eight sampling fields listed above. Some
factors and rules can differ by indicator. Without a specified finite
population, `sampling_design` is `"not_specified"`, the population size
and sampling fraction are missing and the four multipliers are one.

### Which diagonal should match?

A value of `"row_se_squared"` in `diag_contract` refers to `se^2`. For
example, the default D1 matrix has `vcov_scale = "arcsine_delta"`. For B
the value `"row_se_raw_squared"` refers to `se_raw^2`. The matrix
remains on the proportion scale even if the reported estimates are
arcsine transformed.

In C the interior diagonal entries also equal `se_raw^2`. A Wilson SE
for an empty category can be positive while its matrix diagonal is zero.
The label `"row_se_raw_squared_except_boundary_surrogates"` records this
exception. The value `"not_checked"` offers no assurance about the
diagonal. See [Covariance for overlapping binary
indicators](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md)
and [Covariance for multinomial
proportions](https://joonho112.github.io/sitemix/articles/m4-multinomial-simplex.md)
for the underlying calculations.

### What happens when we select rows?

B, C and D1 include `K` with `V`. The matrix has `K` rows and `K`
columns. A and D0 use a one-by-one matrix without `K`. For a joint
analysis keep every indicator for each selected site and year.
Reordering complete groups of estimates realigns the matrix axes with
the indicators. Keeping the matrix for only part of a group raises an
error.

For individual estimates we can remove both `V` and `K` before selecting
rows. For D1, `attr(x, "d1_regime_by_group")$K` still describes the
indicator set at estimation. To find the present number of indicators,
count the remaining rows in each group. The original denominator pattern
and requests for correction still apply.

For a contrast with weights a and estimates \hat\theta on the scale of
V, the estimate is a^\top\hat\theta and its variance is a^\top V a. This
calculation requires no inverse. It also works for a singular
multinomial matrix or a zero matrix from a census. For a census in C the
matrix has numerical rank zero even though `matrix_rank` still describes
the observed categories.

## Compare two indicators at one site

### Put the matrix beside the table

We return to S001 and look at the matrix together with the rows it
belongs to.

``` r

v <- s001$V[[1]]
v$indicator_order
#> [1] "frpm" "snap"
v$vcov_scale
#> [1] "raw"
v$diag_contract
#> [1] "row_se_raw_squared"

s001 |>
  as.data.frame() |>
  select(indicator, theta_raw, se_raw) |>
  mutate(se_raw_squared = se_raw^2)
#>   indicator theta_raw    se_raw se_raw_squared
#> 1      frpm 0.1111111 0.1047566     0.01097394
#> 2      snap 0.2222222 0.1385799     0.01920439

sm_plot_covariance(s001)
```

![Covariance matrix of FRPM and SNAP at S001. The variances are 0.0110
and 0.0192 and the covariance is
-0.00274.](m8-output-contract_files/figure-html/matrix-and-table-1.png)

The rows and columns follow `indicator_order`, here `frpm` and `snap`.
The scale is `"raw"`, so the entries describe proportions and belong
with `theta_raw`. The diagonal agrees with the squares of `se_raw`, as
`diag_contract` says. The covariance below the diagonal is in the matrix
alone. No column of the table holds it.

[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
makes the same comparison for all 50 matrices.

``` r

est |>
  sm_diagnose(level = "vcov", verbose = FALSE) |>
  count(vcov_method, vcov_scale, v_valid, repeated_v_equal)
#> # A tibble: 1 × 5
#>   vcov_method vcov_scale v_valid repeated_v_equal     n
#>   <chr>       <chr>      <lgl>   <lgl>            <int>
#> 1 sur         raw        TRUE    TRUE                50
```

### Calculate the difference and its SE

The difference between two proportions is a^\top\hat\theta with weights
a=(1,-1). Names keep the weights, the estimates and the matrix in the
same order.

``` r

a <- c(frpm = 1, snap = -1)
theta <- setNames(s001$theta_raw, s001$indicator)[names(a)]
V <- as.matrix(v)[names(a), names(a)]

tibble(
  difference = sum(a * theta),
  se = sqrt(drop(t(a) %*% V %*% a))
)
#> # A tibble: 1 × 2
#>   difference    se
#>        <dbl> <dbl>
#> 1     -0.111 0.189
```

Meal eligibility minus SNAP enrollment is 1/9-2/9=-1/9, or **−11.1
percentage points**. Its estimated SE is **18.9 percentage points**
under independent sampling of students with a common joint distribution.
We can verify that SE by hand. The two variances are 8/729 and 14/729
and the covariance is -2/729, since no student met both criteria.
Subtracting twice the covariance from the sum of the variances gives
26/729.

## Use a Fréchet scenario for sensitivity analysis

Suppose a publisher reports that 20, 70 and 40 of the same 100 students
met criteria `a`, `b` and `c`, respectively. We want the difference
between the proportions meeting `a` and `b`. Its value is
0.20-0.70=-0.50. The report omits the overlaps needed to estimate the
sampling variance directly.

For published marginal counts (D1),
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
returns a table called `raw_pairwise_intervals`. A formal interval for
one pair (D1a) requires `sampling_relation = "same_units"`, a common
positive, finite denominator within each site and year, and the
independent, identically distributed plug-in calculation. Use it only
with `fpc = NULL`, `bias_correction = NULL` and `anscombe = FALSE`. The
interval holds the observed marginal proportions fixed. It does not
account for their sampling error.

For `a` and `b` the possible joint proportions run from zero to 0.20.
The corresponding raw covariance endpoints are -0.0014 and 0.0006. If we
want this pair alone, we can pass the complete D1 estimates to
`sm_frechet_envelope(d1_est, population_regime = "d1a", indicator = c("a", "b"))`.
This selection also works with a three-indicator `V` in the input. See
the [pair selection
example](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md).

### Read the variance for a three-indicator scenario

For three indicators the matrix made from all three lower endpoints can
imply a negative variance for some combination of the rates. In this
example the function adjusts that matrix to make it positive
semidefinite (PSD) within numerical tolerance. The adjustment considers
all three pairs even if we want just one. The first estimate of several
published proportions (D1) in a session gives the warning about working
independence.

``` r

published <- tibble(
  site_id = "D", year = 2025L, indicator = c("a", "b", "c"),
  c_jt = c(20L, 70L, 40L), n_jt = 100L
)

d1_est <- published |>
  sm_estimate_from_aggregates(
    family = "multivariate", sampling_relation = "same_units", vst = "none"
  )
#> Warning: Working-independence default selected for D1 aggregate input.
#> ✖ Expected `identified within-site covariance off-diagonals`.
#> ℹ Actual: `off-diagonals structurally unidentified from marginal aggregates`.
#> ℹ Fix: Use `sm_frechet_envelope()` for dependence sensitivity under an eligible design.
envelope <- sm_frechet_envelope(d1_est, population_regime = "d1a")

summary(envelope) |>
  select(
    scenario, projection_status, projection_distance_relative,
    sign_changes, raw_interval_violations, projected_order_reversals
  ) |>
  glimpse()
#> Rows: 2
#> Columns: 6
#> $ scenario                     <chr> "negative_dependence_stress", "positive_d…
#> $ projection_status            <chr> "projected", "already_psd"
#> $ projection_distance_relative <dbl> 0.16526, 0.00000
#> $ sign_changes                 <int> 0, 0
#> $ raw_interval_violations      <int> 0, 0
#> $ projected_order_reversals    <int> 0, 0
```

[`summary()`](https://rdrr.io/r/base/summary.html) gives one row per
site, year and scenario. The first matrix was adjusted (`"projected"`),
by about 16.5% of its size in the Frobenius norm. No covariance changed
its sign or left its original range, and the order of the two scenarios
is the same for each pair. In other data those counts can be positive.

We take the adjusted matrix and calculate the variance of the difference
as before.

``` r

stress <- envelope$projected_negative_dependence_stress[["D::2025"]]
round(stress, 5)
#>          a        b        c
#> a  0.00160 -0.00103 -0.00050
#> b -0.00103  0.00210 -0.00147
#> c -0.00050 -0.00147  0.00240

a <- c(a = 1, b = -1, c = 0)
drop(t(a) %*% stress[names(a), names(a)] %*% a)
#> [1] 0.005760642
```

The adjusted covariance for `a` and `b` is about -0.00103. The variance
for this scenario is therefore about 0.0016+0.0021-2(-0.00103)=0.00576.
The pairwise limit -0.0014 would give 0.0065. The scenario describes one
sensitivity calculation, and it gives neither endpoint of the range for
this pair. The matrix is a plain numeric matrix without the labels of an
`sm_vcov` object, so save the scenario, the site and the year with any
number you take from it.

With just two indicators, both matrices are returned unchanged, so their
off-diagonal entries coincide with the D1a pairwise endpoints. Use
`raw_pairwise_intervals` to report a formal pairwise interval. For
different or unknown groups, D1b records
`frechet_scope = "heuristic_stress_test"` and the results remain
hypothetical. See [Pairwise Fréchet bounds and projected dependence
scenarios](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md)
for both calculations. The help for
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
lists the older, deprecated matrix names.

## Save the result and share a report

To return to an analysis, save the complete result. The matrices and the
sampling information come back with it.

``` r

file <- tempfile(fileext = ".rds")
saveRDS(est, file)

again <- readRDS(file)
identical(again, est)
#> [1] TRUE
```

A report needs less. Suppose we want to send the two rows for S001 to
somebody else. We selected them from 50 sites, and the numbers of
students at all 50 are still attached.

``` r

s001 |>
  attr("student_counts")
#> # A tibble: 50 × 5
#>    site_id  year n_input n_complete dropped
#>    <chr>   <int>   <int>      <int> <lgl>  
#>  1 S001     2024       9          9 FALSE  
#>  2 S002     2024      10         10 FALSE  
#>  3 S003     2024       8          8 FALSE  
#>  4 S004     2024      14         14 FALSE  
#>  5 S005     2024       8          8 FALSE  
#>  6 S006     2024      11         11 FALSE  
#>  7 S007     2024       9          9 FALSE  
#>  8 S008     2024      10         10 FALSE  
#>  9 S009     2024      17         17 FALSE  
#> 10 S010     2024      23         23 FALSE  
#> # ℹ 40 more rows

report <- s001 |>
  as.data.frame() |>
  select(
    school = site_id, year, indicator, n,
    proportion = theta_raw, se = se_raw, flag_small_n
  )
report
#>   school year indicator n proportion        se flag_small_n
#> 1   S001 2024      frpm 9  0.1111111 0.1047566         TRUE
#> 2   S001 2024      snap 9  0.2222222 0.1385799         TRUE

attributes(report) |>
  names()
#> [1] "names"     "row.names" "class"
```

[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) removes
the attributes.
[`as_tibble()`](https://tibble.tidyverse.org/reference/as_tibble.html)
removes the class and keeps them, so use it for calculations and not for
a file you share. Neither function checks disclosure risk. The report
still says that one of nine students was eligible, and the publisher’s
rules may not allow that.

## Before using the result elsewhere

| Purpose | What to retain |
|:---|:---|
| Reproduce the analysis | Save the original inputs, call, package version and complete estimate object. A [`saveRDS()`](https://rdrr.io/r/base/readRDS.html) and [`readRDS()`](https://rdrr.io/r/base/readRDS.html) round trip preserves the attributes and any matrices. |
| Analyze a contrast | Keep the complete site and year, the indicator order and the named weights. Verify the scale, the diagonal and any smoothing history before using the matrix. |
| Check a sensitivity calculation | Save the complete Fréchet result, including the original pairwise intervals, scenario labels and diagnostics. A scenario matrix alone omits this information. |
| Share a report | Use reviewed identifiers, estimates and matching SEs with units, method and flags. Include applicable status, suppression and population fields and account for excluded rows. A CSV preserves only the values written to it. |

## Related examples

- [Using estimates and covariance matrices in further
  analyses](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md)
  applies the selection and contrast calculations across sites.
- [Sampling uncertainty in site-level
  proportions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md)
  explains when the same observed proportion has different sampling
  variances.
- [Pairwise Fréchet bounds and projected dependence
  scenarios](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md)
  shows why the pairwise endpoints need not form a feasible covariance
  matrix.
