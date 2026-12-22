# Check site estimates, standard errors, and covariance matrices

`sm_diagnose()` summarizes how many students contributed to each
estimate and checks the reported uncertainty. Start with the summary. To
find the estimates behind a count in the summary, request
`level = "row"`. For a joint analysis, check the scale of each
covariance matrix with `level = "vcov"`.

## Usage

``` r
sm_diagnose(x, level = c("summary", "row", "vcov"), verbose = TRUE)
```

## Arguments

- x:

  A `sitemix_estimates` tibble produced by
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  or one of its wrappers.

- level:

  One of `"summary"` (default), `"row"`, or `"vcov"`. The last requires
  a `V` column. Request it with `vjt = TRUE` when estimating the
  proportions.

- verbose:

  If `TRUE` (default), print a short summary in addition to returning
  the requested tibble. Use `FALSE` for the tibble alone.

## Value

A tibble. The class and the meaning of a row depend on `level`.

- `"summary"`:

  One row of class `sitemix_diagnostics_summary`. Compare `n_cells`
  (estimates, including suppressed rows) with `n_groups` (site-years).
  Each observed `var_method` adds an integer column named
  `n_var_method_<label>`. The columns `scalar_uncertainty_finite` and
  `scalar_se_positive` check the identified estimates and SEs.
  `indicator_scale_consistent` checks for a common scale within each
  indicator.

- `"row"`:

  One row per input estimate, of class `sitemix_diagnostics_row`. The
  original columns are retained. `diag_warnings` and `diag_errors` are
  lists of diagnostic codes. A code in these columns does not itself
  issue an R warning or stop the call.

- `"vcov"`:

  One row per site-year matrix, of class `sitemix_diagnostics_vcov`.
  Compare `estimate_scale` and `vcov_scale`. A valid matrix on the
  probability scale can accompany transformed estimates. `psd_ok`
  compares the smallest eigenvalue (`min_eigenvalue`) with `-psd_tol`.
  The checks also cover repeated copies of a matrix and, where
  applicable, zero row sums.

In the summary, `min_n`, `median_n` and `max_n` describe observed
denominators. The counts `n_flag_small_n` and
`n_flag_below_accountability` include comparisons using an upper bound
on a hidden denominator. A bound of 10 leaves `flag_small_n` false at
the default threshold even if fewer than 10 students contributed. On a
sensitivity row, `sensitivity_n` is missing when only a bound is known.

The summary separates `n_identified`, `n_suppressed_missing` and
`n_suppression_sensitivity`. The last two count rows whose estimates and
SEs remain missing. When present, `estimate_status` labels the three
groups `"identified"`, `"suppressed_missing"`, and
`"suppression_sensitivity"`. `suppression_sensitivity_role` describes
the hypothetical variance calculation.

`sensitivity_numeric_variance_available` tells you whether the available
counts allow a numerical variance. Check `sensitivity_acknowledged` to
see whether the analyst acknowledged this use of the counts.

The summary distinguishes a stored matrix (`v_present`), its validity
(`v_valid`), and whether its scale matches that of the estimates
(`estimate_vcov_scale_compatible`). After selecting columns, check
`var_method` as well as `smoothing_present`. The latter reports whether
the smoothing settings are still attached. `smoothing_provenance_valid`
says whether those settings agree with the estimates and with the record
of the fit. It is `FALSE` if, for example, someone changed `scope` by
hand. `smoothing_v_relation` compares the scales used for smoothing and
covariance, and `v_stale` flags an unchanged matrix after replacement of
standard errors on a matching scale.

## Details

**Which estimates need a closer look?** In the example below, 4 of the
50 sites had fewer than 10 students in 2024. Those 4 are among the 33
sites with fewer than 30 students. The two counts overlap because
`flag_small_n` compares `n` with `min_n` and `flag_below_accountability`
compares it with `accountability_n`. Both comparisons are strict. Both
flags leave the estimates in place.

An observed proportion of 0 or 1 sets `flag_zero_cell` to `TRUE`. When a
publisher withholds a count, `flag_suppressed` is `TRUE` and
`flag_zero_cell` is `NA`. Use
[`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
to examine the original published rows. Its three tiers are mutually
exclusive.

**Which students contributed?** For estimates from student records,
compare `n_original_input` with `n_original_complete` in the summary. A
site-year with no complete records contributes to
`n_original_dropped_groups` but has no estimate. To find it, look for
`dropped` in `attr(result, "student_counts")`. This table gives
`n_input` and `n_complete` for each original site-year at all three
levels. After subsetting, `in_current` identifies the site-years still
represented. The summary counts their complete students once in
`n_current_complete`, even with several indicators.

**When can a standard error be zero?** Suppose all 10 students in a
finite population of 10 are observed. Under simple random sampling
without replacement (`"SRSWOR"`), there is no sampling uncertainty about
that population's proportion. If `n` equals `population_size` and both
`se_raw` and `se` are zero under this design, `scalar_se_positive` is
`FALSE` but `zero_uncertainty_census` is `TRUE` for the row. The summary
counts these cases in `n_zero_uncertainty_census`. An unexplained
nonpositive SE is an error.

**Reading the result.** At each level, `diag_notes` lists findings
separated by semicolons. The most serious finding determines
`diag_severity`, in the following order.

- `"error"`:

  Check for invalid estimates, standard errors or matrices, mixed scales
  for one indicator, inconsistent smoothing settings, or a matrix left
  unchanged when smoothing replaced standard errors on the same scale.

- `"warning"`:

  Check for suppressed estimates, sensitivity calculations, a lack of
  identified estimates, or differences between the scales of the
  estimates, smoothing, and matrices.

- `"note"`:

  Examples include small denominators, observed proportions of 0 or 1,
  and zero sampling uncertainty in a census.

- `"ok"`:

  None of the checks at this level raised a concern. The choice of a
  subsequent model still depends on the study design.

The function first checks `x` and can stop if its recorded design is
inconsistent. For an older object, say `old_fit`, run
`result <- sm_diagnose(old_fit, verbose = FALSE)`. If
`attr(result, "design_status")` is `"unverified"`, the design cannot be
verified and `student_counts` is omitted. Re-estimate from the original
data before smoothing or analyzing dependence.

## See also

- [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  for producing estimates and descriptions of the estimate columns.

- [`sm_plot_se()`](https://joonho112.github.io/sitemix/reference/sm_plot_se.md)
  for a plot of each standard error against the number of students, with
  the flagged estimates marked.

- [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  for examining suppression in published input data.

- [`vignette("a6-diagnostics-and-suppression")`](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
  for the applied walkthrough of all three levels.

Other audit:
[`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)

## Examples

``` r
library(sitemix)
est <- sm_estimate(
  subset(prek_sim, year == 2024),
  family = "binomial",
  indicator = "frpm"
)

# One row for the whole result. How many of the 50 sites have fewer than ten
# students, and how many have fewer than 30?
checks <- sm_diagnose(est, verbose = FALSE)
checks[c("n_cells", "n_flag_small_n", "n_flag_below_accountability")]
#> # A tibble: 1 × 3
#>   n_cells n_flag_small_n n_flag_below_accountability
#>     <int>          <int>                       <int>
#> 1      50              4                          33

# One row for each site. S001 has nine students and falls below both.
rows <- sm_diagnose(est, level = "row", verbose = FALSE)
head(rows[c("site_id", "n", "flag_small_n", "flag_below_accountability")], 3)
#> # A tibble: 3 × 4
#>   site_id     n flag_small_n flag_below_accountability
#>   <chr>   <int> <lgl>        <lgl>                    
#> 1 S001        9 TRUE         TRUE                     
#> 2 S002       10 FALSE        TRUE                     
#> 3 S003        8 TRUE         TRUE                     
```
