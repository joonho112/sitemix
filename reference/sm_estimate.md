# Estimate site-year proportions and standard errors

Estimate a proportion and its standard error (SE) for each site and
year. For example, to estimate the fraction of students eligible for
free or reduced-price meals, use `family = "binomial"` and
`indicator = "frpm"` with the student records in
[prek_sim](https://joonho112.github.io/sitemix/reference/prek_sim.md).
The first pair of columns to look at is `theta_raw` and `se_raw`.
Multiply both by 100 to report a percentage and its SE in percentage
points.

With several outcomes per student, choose `"multivariate"` if the
outcomes can overlap and `"multinomial"` if each student belongs to
exactly one category. Set `vjt = TRUE` to estimate the covariances.

## Usage

``` r
sm_estimate(
  data,
  family,
  indicator = NULL,
  indicators = NULL,
  id_cols = c("site_id", "year"),
  vst = c("arcsine", "logit", "none"),
  boundary_method = c("wilson_floor", "agresti_coull", "none"),
  bias_correction = NULL,
  vjt = FALSE,
  min_n = 10L,
  accountability_n = 30L,
  fpc = NULL,
  anscombe = FALSE,
  from_counts = FALSE,
  na_action = c("drop_rows", "error"),
  description = NULL,
  from_aggregates = FALSE,
  aggregate_case = c("auto", "D0", "D1"),
  framing = NA_character_,
  sampling_relation = c("unknown", "same_units", "different_units"),
  suppression = c("drop", "upper_bound"),
  suppression_col = NULL,
  suppression_flag_value = NULL,
  suppression_when = NULL,
  suppressed_theta_hat = 0.5,
  suppression_sensitivity_acknowledge = FALSE,
  suppressed_n_strategy = c("observed_n", "worst_case_bound"),
  suppressed_n_bound = NULL,
  numerator_col = NULL,
  denominator_col = NULL,
  indicator_col = NULL,
  subgroup_col = NULL
)
```

## Arguments

- data:

  A data frame or tibble with the two columns in `id_cols`. For student
  records, include the outcome columns named in `indicator` or
  `indicators`. For counts, supply `n_jt` and the `c_jt_*` columns
  described in
  [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md).
  For published tables, see
  [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  for column names and how to specify your own.

- family:

  Required. Use `"binomial"` for a single binary outcome,
  `"multivariate"` for several binary outcomes that can overlap, or
  `"multinomial"` for mutually exclusive and exhaustive categories.
  Published tables allow only the first two choices.

- indicator:

  One name, or `NULL` (default). In student records, name the binary
  column (logical or numeric 0/1) for A or the category column (factor
  or character) for C. For A counts, give the suffix of the count
  column. In a wide D0 table, `"snap"` selects `c_jt_snap`. In a long D0
  table, first subset the rows to SNAP. This argument labels all
  remaining rows. Leave it `NULL` for B, multinomial counts and D1.

- indicators:

  A character vector, or `NULL` (default). Give the indicator names in
  order for B or D1, or the category suffixes in order for C counts. A
  wide D0 table accepts a single suffix here in place of `indicator`.
  Omit for A, categorical student records and long D0 tables.

- id_cols:

  Names of the site and year columns, in that order. Defaults to
  `c("site_id", "year")`.

- vst:

  Scale for `theta_hat` and `se`. Use `"arcsine"` (default) for the
  arcsine square root, `"logit"` for the log odds or `"none"` for the
  proportion. The result records this choice in `estimate_scale`.

- boundary_method:

  How to calculate `se_raw` when the observed proportion is zero or one.
  The default, `"wilson_floor"`, uses the half-width of the 95 percent
  Wilson interval divided by the corresponding normal quantile. The
  `"agresti_coull"` option uses an adjusted binomial SE. Choose `"none"`
  to retain a zero raw SE. All three leave the observed proportion
  unchanged and set `flag_zero_cell = TRUE`. The logit is undefined at
  either endpoint.

- bias_correction:

  By default (`NULL`) use the observed proportion in the binomial
  variance formula. Use `"binomial_bc"` for the \\n-1\\ correction at
  interior proportions, including the delta method SEs. The correction
  for B and C applies to the joint matrix. Incompatible with
  `anscombe = TRUE`.

- vjt:

  Set to `TRUE` to include a covariance matrix for each site and year in
  `V`. Defaults to `FALSE`. If any observed proportion is zero or one,
  matrix output precludes the Agresti–Coull choice. See *Scale
  conventions* for the scale of each matrix.

- min_n:

  The `flag_small_n` indicator marks denominators below this positive
  integer (default `10L`). The estimate stays in the result.

- accountability_n:

  The `flag_below_accountability` indicator marks denominators below
  this positive integer (default `30L`). The row stays in the result.

- fpc:

  Population size for simple random sampling without replacement. Leave
  `NULL` (default) for no finite population correction. Supply a
  positive whole number for a common size. If sizes differ, supply one
  value per input row, repeating the same size within each site and
  year. For example, with student records in `d`, use
  `fpc = d$roster_size` if each student's row gives the size of the full
  roster. Each size must be at least the retained sample size. Equality
  gives a census. Omit `fpc` if any aggregate row is suppressed,
  including rows kept for a sensitivity analysis.

- anscombe:

  Set to `TRUE` for the adjusted arcsine estimate and SE in *Details*.
  Defaults to `FALSE`. Requires `vst = "arcsine"` and rules out
  `boundary_method = "agresti_coull"` and
  `bias_correction = "binomial_bc"`.

- from_counts:

  Set to `TRUE` for one row of sufficient counts per site and year.
  Defaults to `FALSE`.
  [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
  sets this argument for you. Leave `from_aggregates` off.

- na_action:

  With student records, `"drop_rows"` (default) warns and omits records
  with missing values for any requested indicator. With `"error"` any
  such value raises `sitemix_error_input_missing`.

- description:

  A single string, or `NULL` (default). An optional label stored in the
  returned object's `description` attribute.

- from_aggregates:

  A single logical value (default `FALSE`). Set to `TRUE` for published
  aggregates (D0/D1).
  [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  sets it for you. Leave `from_counts = FALSE` for this input type.

- aggregate_case:

  For a published table, `"auto"` (default) infers the case from the
  indicators. Specify `"D0"` for one indicator or `"D1"` for several.
  Ignored for other inputs once the value has been checked.

- framing:

  How you arranged published subgroups. The default is `NA_character_`.
  Choose `"subgroup_as_site"` for separate site and subgroup pairs or
  `"subgroup_as_indicator"` for several groups within each site. This
  labels the result without reshaping the table. After a pivot, specify
  this argument to keep the label. If omitted, the result has missing
  `framing` values even if the input contains a column of that name.
  Other values raise `sitemix_error_invalid_framing`.

- sampling_relation:

  Who contributed to each D1 count? Use `"same_units"` for the same
  people (D1a), `"different_units"` for different groups (D1b), or
  `"unknown"` (default) when the table does not say. The `d1_regime`
  labels are `"D1a"`, `"D1b"` and `"unknown"`, respectively. Only D1
  uses this information. Other values raise
  `sitemix_error_invalid_sampling_relation`.

- suppression:

  How to handle published rows with suppressed counts. Despite its name,
  `"drop"` (default) keeps a row with a known denominator and leaves its
  estimates and SEs missing. First exclude hidden denominators if using
  this option. In D1 retain complete sets of indicators for each site
  and year.

  With `"upper_bound"`, the main estimates and SEs remain missing.
  Separate columns describe a sensitivity analysis. If any rows are
  suppressed, this option requires `vst = "arcsine"`, `anscombe = FALSE`
  and explicit acknowledgement below. Suppressed rows cannot supply
  covariance matrices or inputs to
  [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md).

- suppression_col:

  Name of the publisher's flag column. By default (`NULL`) use
  `suppression_flag` if present. A missing numerator can also identify a
  suppressed row.

- suppression_flag_value:

  One or more values that mark suppression. With text or factor flags,
  specify how the publisher marked a suppressed count. Use `"*"` for an
  asterisk. Include `""` only if a blank means suppressed. For logical
  flags, including those returned by the subgroup pivots, leave the
  default `NULL` or supply a single `TRUE`. If `TRUE` denotes an
  observed count, reverse the flag first. A function of counts alone in
  `suppression_when` can bypass flag conversion.

- suppression_when:

  An optional function of counts `C` and `N`, returning one logical
  value per row. By default (`NULL`), sitemix uses the flag and missing
  numerators. A function replaces this rule. Its optional `flag`
  argument receives the logical flag after conversion. For example,
  `function(C, N, flag) is.na(C) | flag` marks both missing numerators
  and flagged rows. Always mark a missing numerator when the denominator
  is positive.

- suppressed_theta_hat:

  Probability for the variance calculation with
  `suppression = "upper_bound"`. Supply a finite number strictly between
  zero and one. With suppressed rows the value must be `0.5` (default),
  which maximizes Bernoulli variance. The function records it in
  `sensitivity_probability` and leaves the estimate missing.

- suppression_sensitivity_acknowledge:

  Set to `TRUE` to acknowledge that the additional variances describe a
  hypothetical case. Required for `"upper_bound"` with suppressed rows.
  Defaults to `FALSE`.

- suppressed_n_strategy:

  Use `"observed_n"` (default) for published denominators. Use
  `"worst_case_bound"` to record an upper bound for a hidden
  denominator. Both choices retain any published denominator as `n`,
  `n_eff` and the sensitivity denominator on suppressed rows. When the
  denominator is hidden, `n` and `n_eff` record the bound. No numerical
  sensitivity variance is available. Size flags compare the bound with
  the thresholds. A bound of 10 can leave `flag_small_n` false even if
  fewer than 10 students contributed.

- suppressed_n_bound:

  Positive integer no larger than `min_n`, or `NULL` (default). Required
  for a hidden denominator when recording a bound with `"upper_bound"`
  and `"worst_case_bound"`. A bound never replaces an observed
  denominator.

- numerator_col:

  Name of the column to use as `c_jt`. With `NULL` (default), use `c_jt`
  in a long table or the `c_jt_*` columns in a wide table.

- denominator_col:

  Name of the column to map to `n_jt`. Leave `NULL` (default) to use the
  standard denominator columns.

- indicator_col:

  A single column name, or `NULL` (default). Maps long-form aggregate
  indicator labels to `indicator`; `NULL` uses that name if present.

- subgroup_col:

  A single column name, or `NULL` (default). This identifies the
  subgroup column, called `subgroup` by default. Before estimation,
  either select one subgroup and remove this column or use one of the
  two subgroup pivots. Naming the column does not perform the pivot.

## Value

A `sitemix_estimates` tibble. Each row describes one indicator or
category at a site in a given year. The first 18 columns are present for
every input.

- `site_id`, `year`, `indicator`:

  The site (character), year (integer) and indicator or category name
  (character).

- `theta_raw`, `se_raw`:

  Observed proportion \\C/n\\ and its SE on the proportion scale.

- `theta_hat`, `se`:

  Estimate and SE on the selected scale. Both pairs are numeric. When
  the publisher suppresses a count, all four entries are missing, even
  for a sensitivity analysis.

- `n`:

  Integer denominator. If the publisher withholds the denominator, this
  can be a recorded upper bound.

- `n_eff`:

  Denominator for the transformed SE. With the Anscombe adjustment, this
  is \\n+1/2\\, although the point transformation uses \\n+3/4\\.
  Otherwise it equals `n`. The finite population correction leaves it
  unchanged.

- `estimate_scale`, `transform`:

  The scale of `theta_hat` and `se` (`"none"`, `"arcsine"`,
  `"arcsine_anscombe"` or `"logit"`) and the name of the transformation.

- `var_method`:

  The SE calculation used for the row. See the method labels in
  *Details*.

- `flag_small_n`, `flag_below_accountability`:

  Flags for the two size thresholds. Each is true below its threshold.

- `flag_zero_cell`:

  `TRUE` for an observed zero or one, `FALSE` for an interior proportion
  and `NA` if the numerator is suppressed.

- `flag_suppressed`:

  `TRUE` if the publisher suppressed this count. Always `FALSE` for
  student records and sufficient counts.

- `input_mode`, `framing`:

  The input type and the subgroup arrangement, if specified. Input types
  are `"student_level"`, `"counts_full_suff"` and `"aggregate"`.

Additional columns depend on the call.

- Suppression:

  If a published table contains suppressed rows, `estimate_status`
  distinguishes observed estimates, retained missing values and
  sensitivity analyses. To interpret a sensitivity analysis, use its
  assumed probability and denominator, `sensitivity_probability`,
  `sensitivity_n`, `sensitivity_var_raw` and `sensitivity_var`. With an
  observed denominator, probability 0.5 gives raw variance \\0.25/n\\.
  With a hidden denominator the sensitivity denominator and variances
  are missing. `sensitivity_method` and `sensitivity_acknowledged`
  record the choice and its acknowledgement.

- Sampling without replacement:

  With `fpc`, `population_size`, `sampling_fraction` and
  `sampling_design` describe the sample. The conventional variance
  factor is `fpc_variance_multiplier`. Its square root is
  `fpc_se_multiplier`. Check `variance_rule` to identify the
  calculation. The factors applied to the variance and SE, relative to
  this rule without a correction, appear in
  `variance_multiplier_applied` and `se_multiplier_applied`.

- Covariances:

  With `vjt = TRUE`, `V` is a list of
  [`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
  objects. A and D0 give a one-by-one matrix. B, C and D1 also have an
  integer column `K` giving the number of indicators or categories. Each
  matrix has `K` rows and `K` columns.

Use `attr(x, "family")` to see which family produced `x`. Other
attributes include the optional label `description` and `sitemix_role`
(normally `"summary_uncertainty"`).

For published tables, `aggregate_case` gives D0 or D1 and `suppression`
records how suppressed rows and their denominators were handled. For D1,
`sampling_relation` records who contributed, `denominator_pattern`
describes the denominators (`"common"`, `"varying"`, `"incomplete"` or
`"mixed"`) and `d1_regime` records the case. Use `d1_regime_by_group` to
see the number of indicators, relation, pattern and case for each site
and year. After smoothing, `smoothing` describes the target, method, fit
and relationship to the original matrices.

## Details

**Choosing the input.** By default each row describes one student. The
two wrappers select the input for you.

[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
sets `from_counts` for counts from a common sample.

[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
sets `from_aggregates` for published tables. The letters in the table
identify these cases in the examples and methods articles.

|                      |            |                |               |
|----------------------|------------|----------------|---------------|
| Input                | `binomial` | `multivariate` | `multinomial` |
| Student rows         | A          | B              | C             |
| Sufficient counts    | A          | B              | C             |
| Published aggregates | D0         | D1             | Not supported |

For example, the numbers of students eligible for meals and enrolled in
SNAP do not tell us how many meet both conditions. To estimate their
covariance in B from counts, supply both marginal counts and the joint
count. With more indicators, supply every pairwise count in the order
given by `indicators`. For two or three indicators, `vjt = TRUE` checks
that a common sample could produce the counts. With four or more, use
student records to estimate the matrix. You can still use counts for the
separate estimates with `vjt = FALSE`.

For published tables, D0 uses one numerator and denominator. D1 uses
several marginal counts. Its optional matrix sets the covariances to
zero under a working independence assumption. Equal denominators alone
do not establish that the same students contributed to each count.
Record what you know in `sampling_relation`. See
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
to examine other assumptions about overlap.

**Missing observations and order.** With student records, each estimate
uses students with complete data on all requested indicators. Adding an
indicator can therefore change the denominator for the first one. Use
`attr(sm_diagnose(x, verbose = FALSE), "student_counts")` to find
losses, including groups that lost all their records. The call stops if
no complete records remain anywhere.

For a categorical variable, the result includes every category observed
in at least one group after exclusions. It omits unused factor levels.
To compare the same categories in separate analyses, supply counts,
including zeros for absent categories.

An explicit indicator order takes precedence. Otherwise indicator and
category factors retain the order of the levels used. Site identifiers
are converted to character, including factors. Text sorts in UTF-8 byte
order and years sort numerically. Empty site identifiers and empty
category labels are invalid.

**Input errors.** The call stops if you leave out `family`
(`sitemix_error_invalid_family`) or set both `from_counts` and
`from_aggregates` to `TRUE` (`sitemix_error_input_path_conflict`). It
also stops if you ask for multinomial estimates from published
aggregates (`sitemix_error_ambiguous_dispatch`). For C, supply all
category counts with `from_counts = TRUE`. The function checks argument
values even when the chosen input does not use them. It checks required
columns and combinations of arguments for the input in use.

**How the SE depends on the sample.** Let \\C\\ of \\n\\ students have
the outcome, and write \\p=C/n\\. For independent students with a common
probability of the outcome, the usual estimated variance of an interior
proportion is \\p(1-p)/n\\. With `bias_correction = "binomial_bc"` the
denominator is \\n-1\\.

For simple random sampling without replacement from a list of size
\\N\>1\\, the default variance has the additional factor
\\(N-n)/(N-1)\\. For the corrected interior variance, the factor is
\\1-n/N\\. The SE takes the square root of the corresponding factor. At
a census, including a list of one student, the sampling SE is zero for
that list.

**Changing the scale.** By default `theta_hat` is \\\arcsin\sqrt{p}\\.
Before either correction, the first-order approximation for its SE at an
interior proportion is \$\$\mathrm{SE}(\hat\theta) = 1 /
(2\sqrt{n}).\$\$ The default calculation also uses this expression at
zero and one, where the usual derivative argument breaks down. The
choice of `boundary_method` affects the SE on the proportion scale. For
corrected interior variances the arcsine and logit SEs follow from the
delta method.

With `anscombe = TRUE` the estimate becomes
\$\$\arcsin\sqrt{(C+3/8)/(n+3/4)}.\$\$ The approximate SE uses \\n+1/2\\
in place of \\n\\. Requesting this adjustment on another scale raises
`sitemix_error_anscombe_requires_arcsine`. See
[`vignette("m2-scalar-se-binomial", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md).

**Reading the method labels.** The `var_method` column records how the
function obtained the SE for each row.

- Arcsine: `"arcsine_vst"`, `"arcsine_anscombe"`, or
  `"arcsine_delta_binomial_bc"`.

- Logit: `"logit_delta"` or `"logit_delta_binomial_bc"`.

- Untransformed: `"binomial"` or `"binomial_bc"`.

- `"wilson_boundary_surrogate"` identifies the Wilson SE at zero or one.

- `"agresti_coull_boundary_surrogate"` identifies the alternative SE.

- Suppressed rows: `"suppressed_drop"` or `"suppression_sensitivity"`.

[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
records experimental alternatives with `" + gvf_smooth_loglinear"` or
`" + gvf_smooth_gam"` in `var_method_smoothed`. They replace
`var_method` only when an allowed overwrite is requested. Older
`" + fh_smooth_*"` labels can still be read. The method used for a
covariance matrix is recorded separately in its `vcov_method` field. See
[`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md).

## Scale conventions

For a single outcome (A or D0) and published margins (D1), the matrix
diagonal equals `se^2`. For example, with the default arcsine
transformation, `vcov_scale` is `"arcsine_delta"`.

For overlapping indicators (B) and mutually exclusive categories (C),
use the matrix with `theta_raw`, even if you transformed the individual
estimates. The diagonal usually equals `se_raw^2`. In C a category with
proportion zero or one has a zero row and column. Its separate Wilson SE
can still be positive. This preserves the constraint that the category
proportions sum to one.

To check which variance belongs on the diagonal, see `diag_contract` in
[`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md).
With `fpc` the matrix also records the population size, sampling
fraction, correction, applied multiplier and variance rule. See
[`vignette("m8-output-contract", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/m8-output-contract.md).

## Using the estimates in other analyses

Run
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
before selecting rows. For inverse-variance weighting, use identified,
finite estimates with finite, strictly positive SEs. A census with a
zero SE has no ordinary inverse-variance weight. Keep suppressed rows
and sensitivity analyses separate. `sensitivity_var` cannot serve as an
SE.

If you use a smoothed SE, keep `var_method_smoothed` and the original SE
and method. For a joint analysis, retain whole groups of indicators for
each site and year. Check the order (`indicator_order` and the matrix
dimension names) and scale (`vcov_scale`) against the estimates. For a
worked analysis, see
[`vignette("a8-downstream-workflows", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md).

## Saving estimates and preparing reports

Use [`saveRDS()`](https://rdrr.io/r/base/readRDS.html) to keep a
complete result. For a report, use `as.data.frame(x)` and select the
identifiers, an estimate and its matching SE, scale, method and flags.
Include `estimate_status` and any `sensitivity_*` columns needed to
interpret the row. Converting to a data frame does not check whether a
row is suitable for analysis.

Printing an estimate shows the number of sites, years and indicators and
whether the result includes matrices. Use `format(x)` for a short
description of its dimensions.

A subset can retain the original student counts even after rows have
been removed. Keep the 18 required columns in order and all eight design
columns when you supplied `fpc`. Removing or renaming a required column
gives a plain table. Keep `V` and `K` together when both are present.
Renaming a matrix column or a linked smoothing column can cause an
error. Extracting one column with `drop = TRUE` returns its vector or
list. For example, `x[, "theta_raw", drop = TRUE]` extracts the
proportions.

With dplyr, filtering a single indicator to one site can retain the
estimate class. Selecting only the site and proportion yields a table
for reporting. To analyze several sets of records together, combine
compatible inputs and estimate again. Binding results cannot combine
their sampling histories. For results saved by version 0.3.1, repeat the
estimation from the original inputs before further calculations.

## References

Agresti, A. & Coull, B. A. (1998). Approximate is better than "exact"
for interval estimation of binomial proportions. *The American
Statistician*, **52**(2), 119–126.
[doi:10.1080/00031305.1998.10480550](https://doi.org/10.1080/00031305.1998.10480550)

Anscombe, F. J. (1948). The transformation of Poisson, binomial and
negative-binomial data. *Biometrika*, **35**(3/4), 246–254.
[doi:10.1093/biomet/35.3-4.246](https://doi.org/10.1093/biomet/35.3-4.246)

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, **22**(158), 209–212.

## See also

- [`vignette("a1-getting-started", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a1-getting-started.md)
  for a first analysis.

- [`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md),
  [`sm_plot_se()`](https://joonho112.github.io/sitemix/reference/sm_plot_se.md)
  and
  [`sm_plot_trends()`](https://joonho112.github.io/sitemix/reference/sm_plot_trends.md)
  to plot the estimates and their standard errors.

- [`vignette("m1-statistical-foundations", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md)
  for the sampling assumptions.

- [`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
  and
  [`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md)
  for tables with subgroups.

Other estimation:
[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md),
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)

## Examples

``` r
library(sitemix)
students <- subset(prek_sim, year == 2024)

# What share of the students at each site is eligible for free or
# reduced-price meals, and how precisely do we know it?
est <- sm_estimate(students, family = "binomial", indicator = "frpm")
head(est[c("site_id", "n", "theta_raw", "se_raw")], 3)
#> # A tibble: 3 × 4
#>   site_id     n theta_raw se_raw
#>   <chr>   <int>     <dbl>  <dbl>
#> 1 S001        9     0.111  0.105
#> 2 S002       10     0.8    0.126
#> 3 S003        8     0.5    0.177

# The same estimates on the arcsine scale, the default for theta_hat and se
head(est[c("site_id", "n", "theta_hat", "se", "estimate_scale")], 3)
#> # A tibble: 3 × 5
#>   site_id     n theta_hat    se estimate_scale
#>   <chr>   <int>     <dbl> <dbl> <chr>         
#> 1 S001        9     0.340 0.167 arcsine       
#> 2 S002       10     1.11  0.158 arcsine       
#> 3 S003        8     0.785 0.177 arcsine       

# A student can be eligible for meals and enrolled in SNAP. The covariance
# matrix of the two proportions uses the number of students in both groups.
both <- sm_estimate(
  students,
  family = "multivariate",
  indicators = c("frpm", "snap"),
  vjt = TRUE
)
head(both[c("site_id", "indicator", "n", "theta_raw", "se_raw")], 2)
#> # A tibble: 2 × 5
#>   site_id indicator     n theta_raw se_raw
#>   <chr>   <chr>     <int>     <dbl>  <dbl>
#> 1 S001    frpm          9     0.111  0.105
#> 2 S001    snap          9     0.222  0.139
as.matrix(both$V[[1]])
#>              frpm         snap
#> frpm  0.010973937 -0.002743484
#> snap -0.002743484  0.019204390
```
