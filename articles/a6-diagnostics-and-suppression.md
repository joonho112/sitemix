# Checking estimates and handling suppressed data

Abstract

Of 50 sites, four enrolled fewer than 10 students and 33 enrolled fewer
than 30. Which sites did we count twice? We trace each flag to its
source and examine what we can report when a count is withheld.

In 2024, what proportion of students at each site were eligible for free
or reduced-price meals (FRPM)? We can answer this question for all 50
sites in `prek_sim`, a simulated study of pre-kindergarten enrollment.
We will use these records to check how many students enter each
estimate. We then repeat the check with published counts, some of which
we deliberately withhold.

## How many estimates need attention?

We begin with the [first
analysis](https://joonho112.github.io/sitemix/articles/a1-getting-started.md),
one record per student and one estimate per site.
[`sm_plot_se()`](https://joonho112.github.io/sitemix/reference/sm_plot_se.md)
plots each standard error (SE) against the number of students behind it.

``` r

library(sitemix)
library(dplyr)

students <- prek_sim |>
  filter(year == 2024)

est <- sm_estimate(students, family = "binomial", indicator = "frpm")

sm_plot_se(est)
```

![Scatterplot of the standard error against the number of students for
50 sites. Four triangles mark sites with 8 or 9 students, below both
thresholds. The 29 squares mark sites with 10 to 29 students, below the
reporting threshold only. The 17 circles mark sites with 33 to 103
students.](a6-diagnostics-and-suppression_files/figure-html/estimates-1.png)

The figure sorts the sites into three groups. Triangles are below both
thresholds, 10 and 30 students. Squares are below the second only. To
count them, we ask
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
for one row per estimate.

``` r

flags <- sm_diagnose(est, level = "row", verbose = FALSE)

flags |>
  count(flag_small_n, flag_below_accountability, name = "sites")
#> # A tibble: 3 × 3
#>   flag_small_n flag_below_accountability sites
#>   <lgl>        <lgl>                     <int>
#> 1 FALSE        FALSE                        17
#> 2 FALSE        TRUE                         29
#> 3 TRUE         TRUE                          4
```

Four sites have fewer than 10 students and 33 have fewer than 30. The
four are included in the 33. Thus 17 sites have at least 30 students.

| Flag | Meaning |
|----|----|
| `flag_small_n` | The denominator is below the estimation call’s `min_n` (default 10). |
| `flag_below_accountability` | The denominator is below `accountability_n` (default 30). |
| `flag_zero_cell` | The observed numerator is zero or equals the denominator. It is `NA` when suppression hides the numerator. |
| `flag_suppressed` | The published input row was identified as suppressed. Student records have no such rows. |

The table also explains each flag. S002, with ten students, falls below
only the second threshold, because both comparisons use a strict
inequality.

``` r

flags |>
  select(site_id, n, diag_severity, diag_notes) |>
  head(4)
#> sitemix_diagnostics_row: 4 rows | ok=0 note=4 warning=0 error=0
#> # A tibble: 4 × 4
#>   site_id     n diag_severity diag_notes                   
#>   <chr>   <int> <chr>         <chr>                        
#> 1 S001        9 note          small_n; below_accountability
#> 2 S002       10 note          below_accountability         
#> 3 S003        8 note          small_n; below_accountability
#> 4 S004       14 note          below_accountability
```

Read `diag_notes` for all the reasons a row was flagged. The most severe
one determines `diag_severity`, in the order shown below.

| Severity | Examples of the conditions recorded |
|----|----|
| `error` | An SE of zero without an explanation, mixed scales within an indicator, inconsistent smoothing information, or a matrix that no longer matches SEs on the same scale. |
| `warning` | A suppressed row, a covariance matrix on a different scale from the estimates, or mixed relations between smoothed SEs and the matrix. |
| `note` | Small denominators, proportions of 0 or 1, reporting thresholds, or a census. |
| `ok` | None of the preceding conditions applies. |

These are labels in a table. R may also signal a warning or an error
during the call. For example, the function stops if its input is not a
valid estimate object, even with `verbose = FALSE`.

### Is every standard error usable?

Without `level`, the function summarizes all the estimates in one row.

``` r

sm_diagnose(est, verbose = FALSE) |>
  select(n_cells, n_flag_small_n, n_flag_below_accountability,
         scalar_uncertainty_finite, scalar_se_positive,
         indicator_scale_consistent, diag_severity) |>
  glimpse()
#> Rows: 1
#> Columns: 7
#> $ n_cells                     <int> 50
#> $ n_flag_small_n              <int> 4
#> $ n_flag_below_accountability <int> 33
#> $ scalar_uncertainty_finite   <lgl> TRUE
#> $ scalar_se_positive          <lgl> TRUE
#> $ indicator_scale_consistent  <lgl> TRUE
#> $ diag_severity               <chr> "note"
```

We have 50 estimates (`n_cells`). The proportions and SEs are finite,
all the SEs are positive, and each indicator uses a single scale. When a
publisher withholds a count, the summary checks the estimates it can
evaluate and counts suppressed rows separately.

An SE of zero merits a closer look. If our target is the proportion on a
roster and we observe everyone on it, there is no sampling uncertainty.
In that case `scalar_se_positive` is false and `diag_notes` for the row
includes `zero_uncertainty_census`. An inverse-variance weight would
involve division by zero.

### Which students did we lose?

A site can disappear at two different points. At estimation, the default
`na_action = "drop_rows"` excludes students with a missing value on any
requested indicator, and the function warns. If a site has no complete
records in a year, it contributes no estimate for that year. Set
`na_action = "error"` to stop at missing values.

We can also drop sites ourselves after estimation. Here we keep only
S001. The attribute `student_counts` of the summary has one row for each
site in the original data.

``` r

one_site <- est |>
  filter(site_id == "S001") |>
  sm_diagnose(verbose = FALSE)

attr(one_site, "student_counts") |>
  head(3)
#> # A tibble: 3 × 6
#>   site_id  year n_input n_complete dropped in_current
#>   <chr>   <int>   <int>      <int> <lgl>   <lgl>     
#> 1 S001     2024       9          9 FALSE   TRUE      
#> 2 S002     2024      10         10 FALSE   FALSE     
#> 3 S003     2024       8          8 FALSE   FALSE
```

At S001, all nine students contributed to the estimate. At S002 all ten
did too, but we removed S002 when we selected S001. Its row has
`dropped = FALSE` and `in_current = FALSE`. A site lost at estimation
would have `n_complete = 0` and `dropped = TRUE`. Compare `n_input` with
`n_complete` once per site and year, even when you estimate several
indicators.

The subset still carries identifiers for the other 49 sites. Before
sharing a table, use `as.data.frame(est)` and select the rows and
columns approved for release.

## Can we use the covariance matrix with these estimates?

A student can both qualify for meals and be enrolled in the Supplemental
Nutrition Assistance Program (SNAP). To estimate the covariance, we ask
for `V` with `vjt = TRUE`. With `level = "vcov"`, the diagnostic table
has one row for each matrix.

``` r

both <- sm_estimate(
  students,
  family = "multivariate",
  indicators = c("frpm", "snap"),
  vjt = TRUE
)

matrices <- sm_diagnose(both, level = "vcov", verbose = FALSE)

matrices |>
  count(v_valid, estimate_scale, vcov_scale, estimate_vcov_scale_compatible)
#> # A tibble: 1 × 5
#>   v_valid estimate_scale vcov_scale estimate_vcov_scale_compatible     n
#>   <lgl>   <chr>          <chr>      <lgl>                          <int>
#> 1 TRUE    arcsine        raw        FALSE                             50
```

All 50 matrices pass the numerical checks (`v_valid`), yet
`estimate_vcov_scale_compatible` is false. The estimates in `theta_hat`
are on the arcsine square-root scale. The matrices describe the
proportions in `theta_raw`. For a difference in proportions, use
`theta_raw` with these matrices.

A valid matrix has no eigenvalue below zero, apart from rounding. At
S001 the smallest is 0.0101. The column `min_eigenvalue` reports it, and
`psd_tol` gives the tolerance. If you have [smoothed the
SEs](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md),
check `smoothing_v_relation` and `v_stale` as well. Even on the right
scale, the diagonal of a matrix can cease to agree with the variances
you plan to use. See [Understanding the returned
estimates](https://joonho112.github.io/sitemix/articles/m8-output-contract.md).

## What did the publisher release?

We can check published counts before we estimate a single proportion.
[`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
groups the input rows by the variables in `by`. We use the counts for
the same simulated sites, this time for all five years.

``` r

counts <- system.file("extdata", "prek_sim_counts.rds", package = "sitemix") |>
  readRDS()

published <- counts |>
  transmute(site_id, year, indicator = "frpm", c_jt = c_jt_frpm, n_jt)

published |>
  sm_suppression_report(by = "year") |>
  select(year, n_rows, n_tier1, n_tier2, n_tier3, n_denominator_missing)
#> # A tibble: 5 × 6
#>    year n_rows n_tier1 n_tier2 n_tier3 n_denominator_missing
#>   <int>  <int>   <int>   <int>   <int>                 <int>
#> 1  2021     50       0      32      18                     0
#> 2  2022     50       0      31      19                     0
#> 3  2023     50       0      33      17                     0
#> 4  2024     50       0      33      17                     0
#> 5  2025     50       0      33      17                     0
```

In 2024 all 50 counts were available. The 33 sites below 30 and the
remaining 17 now fall in separate groups. Each input row belongs to at
most one of the following tiers.

| Report column | Rows counted |
|----|----|
| `n_tier1` | Rows that the publisher suppressed. |
| `n_tier2` | Rows that are not suppressed and have an observed denominator below the threshold. |
| `n_tier3` | Rows that are not suppressed and have an observed denominator at or above the threshold. |

The threshold is `accountability_n`, by default 30. A row that meets it
still needs to satisfy any other conditions the publisher places on
release. An observed numerator, even zero, requires a positive
denominator. With both counts missing and no flag, the default report
increments `n_denominator_missing` and leaves the row out of all three
tiers. This can explain a shortfall in their sum.

Changing `min_n` changes the small-sample flag in
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md).
The report merely records `min_n` as an attribute. A third convention
applies to `sm_smooth_variance(scope = "tier2")`, which uses 11 through
29 regardless of these two settings.

### What does a blank mean?

Suppose an asterisk means that the publisher withheld the count, and a
blank means the count is available. Give the report and the estimator
the same marker.

``` r

flagged <- tribble(
  ~site_id, ~c_jt, ~n_jt, ~suppression_flag,
  "A",          1,    10, "",
  "B",          2,    10, "",
  "C",         NA,    10, "*"
) |>
  mutate(year = 2024L, indicator = "frpm")

rates <- sm_estimate_from_aggregates(
  flagged,
  family = "binomial",
  suppression_flag_value = "*"
)

sm_plot_estimates(rates)
```

![Dot plot of three sites with ten students each. Site A has an estimate
of 10% and a standard error of 9.5 percentage points, and site B has 20%
and 12.6. The row for site C reads withheld in both
panels.](a6-diagnostics-and-suppression_files/figure-html/marker-1.png)

Site C stays in the result without an estimate, and the figure says so.
An estimate of zero would be a point at 0%. Even without the asterisk,
the missing numerator paired with a positive denominator would mark C as
suppressed. Passing `suppression_flag_value = ""` here would flag A and
B as well.

Use `suppression_col` if the column has a different name. For text or
factor values, supply the marker explicitly. For a logical column,
`TRUE` means suppressed and you can omit the marker. Reverse the values
first if `TRUE` means observed. [Estimating proportions from published
aggregates](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md)
shows how to read such a file.

A function supplied in `suppression_when` replaces the default rule. It
receives the decoded logical `flag` and must still mark a missing
numerator with a positive denominator. For example,
`function(C, N, flag) is.na(C) | flag` also marks a row with both counts
missing.

### What if the publisher withheld the denominator too?

At site R the publisher reports four students. At site S we know only
that there were at most nine. Neither site reports how many students
were eligible. Can we calculate a variance for either one?

For an observed denominator, the default `suppression = "drop"` keeps
the row and leaves its estimate and SE missing. We can also ask how
large the binomial variance could be at that sample size. Use
`suppression = "upper_bound"` with explicit acknowledgement,
`vst = "arcsine"` and `anscombe = FALSE`.

Exclude rows with hidden denominators from an ordinary analysis. To
retain one for a sensitivity analysis, verify that the publisher
suppressed it, mark it explicitly, and use
`suppressed_n_strategy = "worst_case_bound"`. Set `suppressed_n_bound`
to a documented positive integer no greater than `min_n`.

``` r

withheld <- tribble(
  ~site_id, ~c_jt,       ~n_jt, ~suppression_flag,
  "R",      NA_integer_,    4L, TRUE,
  "S",      NA_integer_,    NA, TRUE
) |>
  mutate(year = 2024L, indicator = "frpm")

scenario <- sm_estimate_from_aggregates(
  withheld,
  family = "binomial",
  suppression = "upper_bound",
  suppression_sensitivity_acknowledge = TRUE,
  suppressed_n_strategy = "worst_case_bound",
  suppressed_n_bound = 9L
)

scenario |>
  select(site_id, n, theta_raw, se_raw, sensitivity_n, sensitivity_var_raw)
#> # A tibble: 2 × 6
#>   site_id     n theta_raw se_raw sensitivity_n sensitivity_var_raw
#>   <chr>   <int>     <dbl>  <dbl>         <int>               <dbl>
#> 1 R           4        NA     NA             4              0.0625
#> 2 S           9        NA     NA            NA             NA
```

For R the largest value of p(1-p) is 1/4, so the variance at a sample
size of four can be as large as 0.25/4 = 0.0625. This is a sensitivity
calculation. The estimate and its SE remain missing. For S it would be a
mistake to divide by nine. If the actual size were three, the
corresponding maximum would be three times as large. The function stores
the bound of nine in `n` and leaves both sensitivity columns missing.

The size flags compare the recorded `n` with each threshold. A bound of
ten would escape `flag_small_n` at its default even if the true size
were three. In the summary from
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md),
the minimum, median and maximum sample size use only observed
denominators, here four.

While suppressed rows are in the table, leave `vjt` and `fpc` at their
defaults. These rows cannot enter either Fréchet calculation.

## Which information should travel with the estimates?

Keep the reporting flags, suppression status, and scale beside each
estimate and SE. [Using estimates and covariance matrices in further
analyses](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md)
shows how to do this. A small site may warrant additional scrutiny.
Before changing the SE, examine the [sampling
assumptions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md)
and consider what a [sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
would tell you.
