# Estimate site-year proportions from published aggregate rows

Estimate proportions and standard errors by site and year from a table
of published counts. For example, a school may report how many students
were eligible for free or reduced-price meals and how many enrolled in
SNAP without reporting how many students met both conditions.

## Usage

``` r
sm_estimate_from_aggregates(
  data,
  family,
  indicator = NULL,
  indicators = NULL,
  id_cols = c("site_id", "year"),
  numerator_col = NULL,
  denominator_col = NULL,
  indicator_col = NULL,
  subgroup_col = NULL,
  aggregate_case = c("auto", "D0", "D1"),
  framing = NA_character_,
  sampling_relation = c("unknown", "same_units", "different_units"),
  accountability_n = 30L,
  suppression = c("drop", "upper_bound"),
  suppression_col = NULL,
  suppression_flag_value = NULL,
  suppression_when = NULL,
  suppressed_theta_hat = 0.5,
  suppression_sensitivity_acknowledge = FALSE,
  suppressed_n_strategy = c("observed_n", "worst_case_bound"),
  suppressed_n_bound = NULL,
  ...
)
```

## Arguments

- data:

  A data frame of counts in long or wide form, as described below. Each
  row must identify the site and year.

- family:

  Use `"binomial"` for one proportion per site and year (D0) or
  `"multivariate"` for two or more proportions (D1). Required. For
  mutually exclusive and exhaustive categories, supply complete category
  counts to
  [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md).
  Here `"multinomial"` raises `sitemix_error_ambiguous_dispatch`.

- indicator:

  A single name for D0. In a long table it labels every row, replacing
  any existing labels. In a wide table it selects the numerator with
  that exact suffix. The default `NULL` keeps the long labels or uses
  the sole wide numerator. Leave this argument `NULL` for D1.

- indicators:

  A character vector of distinct names to select and order at least two
  D1 indicators. The default `NULL` uses all available indicators. For
  wide D0, a single suffix here can replace `indicator`. Omit
  `indicators` for long D0.

- id_cols:

  Names of the site and year columns, in that order. Defaults to
  `c("site_id", "year")`.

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

- aggregate_case:

  By default, `"auto"` treats one distinct indicator as D0 and two or
  more as D1. Specify `"D0"` or `"D1"` to require that case. The case
  must agree with `family`.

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

- accountability_n:

  The `flag_below_accountability` indicator marks denominators below
  this positive integer (default `30L`). The row stays in the result.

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

- ...:

  Additional named arguments to
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md),
  such as `vst`, `min_n` and `vjt`. Use full names. This function sets
  `from_aggregates = TRUE` and `from_counts = FALSE`. Omit both
  switches, even if you would set them to `FALSE`.

  `sitemix_error_invalid_from_aggregates` means the first switch was
  supplied.

  `sitemix_error_input_path_conflict` means that you supplied
  `from_counts`.

## Value

A `sitemix_estimates` tibble with one row for each site, year and
indicator. Pair `theta_raw` with `se_raw` for the proportion and its
standard error. Pair `theta_hat` with `se` on the scale named by
`estimate_scale`. The `var_method` column records how the standard error
was calculated.

Where `flag_suppressed` is true, both estimates and both standard errors
are missing. With `suppression = "upper_bound"`, separate
`sensitivity_*` columns describe the variance under the stated
assumptions. A hidden denominator leaves the sensitivity variance
missing even when a bound is recorded.

With `vjt = TRUE`, the `V` column contains one-by-one matrices for D0 or
diagonal matrices for D1, stored as
[`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
objects. See
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
for all columns and attributes.

## Details

**Selecting one rate.** In a long table, each site, year and indicator
has one row with numerator `c_jt` and denominator `n_jt`. Filter the
rows to the rate of interest first. For instance, `indicator = "frpm"`
assigns that label to every remaining row, even if the table has no
`indicator` column. Replacing several labels issues a warning and can
create duplicate rows for the same site, year and indicator.

In a wide table, each site and year has one row. Here
`indicator = "frpm"` selects `c_jt_frpm`. Supply either one common
`n_jt` or a matching `n_jt_<indicator>` for each selected
`c_jt_<indicator>`. Mixing the two denominator formats is an error. With
several numerators, select one for D0 using either `indicator` or
`indicators`, never both.

**Percentages.** The numerator `c_jt` must be a whole number. If the
table gives a percentage and a number of students, compute the count
first, for instance with `round(n_jt * percent / 100)`. A percentage
rounded to one decimal place identifies the count for at most 1,000
students, and a whole percentage for at most 100. For more students the
count is approximate, and the SE does not include the rounding error.

**Column names.** The column arguments refer to the original table. The
function reads them together, so you can swap two names. A column
assigned to a new role no longer supplies its old role by default. After
mapping, a long `c_jt` or `indicator` column cannot occur alongside wide
numerator columns. Remove joint counts before selecting wide marginal
counts. For example, when `c_jt_a` and `c_jt_b` are present, `c_jt_a_b`
could be a joint count. The function rejects this combination even if
you select only `"a"`. Use long form for an indicator named `"a_b"` in
such a table.

**Estimating several rates.** For the wide table in the example,
`sm_estimate_from_aggregates(wide, "multivariate", vjt = TRUE)`
estimates both rates. Each site and year must have the same ordered set
of indicators. Denominators can differ. Even if both denominators are
nine, the counts might describe different students. Set
`sampling_relation = "same_units"` only when you know the counts
describe the same students.

The two totals alone cannot tell us how often the outcomes coincide. For
D1 the first call warns about working independence, even if you omit the
matrix. With `vjt = TRUE`, the diagonal entries are `se^2` on the scale
in `estimate_scale`. The zeros elsewhere express the assumption made for
this calculation. See
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
for pairwise bounds on raw covariances under its stated assumptions and
for separate sensitivity analyses.

**Subgroups.** A `subgroup` column requires a choice even if each site
and year occurs only once. To analyze just one subgroup, keep its rows
and remove the subgroup column. To keep all subgroups, choose one of two
arrangements.

- [`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
  gives each site and subgroup pair its own identifier (D0, Framing X).

- [`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md)
  keeps the groups as indicators within sites (D1, Framing Y).

Specify `framing` to retain this label in the estimates. For an
indicator pivot called `fy`, use
`indicators = attr(fy, "indicator_set")` to preserve its order.

**Suppressed counts.** By default, either a publisher flag or a missing
numerator with a positive denominator marks a row as suppressed. A
missing flag by itself leaves the row unmarked. In wide form a publisher
flag applies to every selected indicator in that row. Use long form if
the publisher flags indicators separately. A custom `suppression_when`
replaces the default rule. Check the counts first with
[`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md).

With `suppression = "drop"`, the row stays in the result and requires a
published denominator. If the publisher also hides the denominator,
exclude the row first (the entire site and year for D1) or specify a
justified bound for a sensitivity analysis. The bound does not establish
the sample size. When any retained row is suppressed, leave
`vjt = FALSE` and `fpc = NULL`. Suppressed rows cannot enter either the
D1a or the D1b calculation in
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md).

## See also

[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md)
to plot the estimates, including the rows that the publisher withheld.

[`vignette("a5-published-aggregates")`](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md)
for examples with published counts.

[`vignette("m5-aggregate-engines")`](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md)
for the assumptions behind D0 and D1.

Other estimation:
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md),
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)

## Examples

``` r
library(sitemix)

# A published table with one row for each site
counts <- readRDS(
  system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
)
published <- subset(
  counts,
  year == 2024,
  select = c(site_id, year, n_jt, c_jt_frpm)
)
head(published, 3)
#> # A tibble: 3 × 4
#>   site_id  year  n_jt c_jt_frpm
#>   <chr>   <int> <int>     <int>
#> 1 S001     2024     9         1
#> 2 S002     2024    10         8
#> 3 S003     2024     8         4

meals <- sm_estimate_from_aggregates(
  published,
  family = "binomial",
  indicator = "frpm"
)
head(meals[c("site_id", "n", "theta_raw", "se_raw")], 3)
#> # A tibble: 3 × 4
#>   site_id     n theta_raw se_raw
#>   <chr>   <int>     <dbl>  <dbl>
#> 1 S001        9     0.111  0.105
#> 2 S002       10     0.8    0.126
#> 3 S003        8     0.5    0.177

# A table with other column names. A "*" marks a count that was withheld.
report <- data.frame(
  site_id = c("S", "T", "U"), year = 2024L, indicator = "meals",
  cases = c(1L, 2L, NA), total = 10L, flag = c("", "", "*")
)
rates <- sm_estimate_from_aggregates(
  report,
  family = "binomial",
  numerator_col = "cases",
  denominator_col = "total",
  suppression_col = "flag",
  suppression_flag_value = "*"
)
rates[c("site_id", "n", "flag_suppressed", "theta_raw", "se_raw")]
#> # A tibble: 3 × 5
#>   site_id     n flag_suppressed theta_raw  se_raw
#>   <chr>   <int> <lgl>               <dbl>   <dbl>
#> 1 S          10 FALSE                 0.1  0.0949
#> 2 T          10 FALSE                 0.2  0.126 
#> 3 U          10 TRUE                 NA   NA     
```
