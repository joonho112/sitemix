# Count suppressed values and small denominators in a published table

`sm_suppression_report()` counts how often a publisher withheld a value
and how often an observed group fell below a reporting threshold. Use it
before
[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
to see which counts and denominators are available. It does not fill in
hidden values.

## Usage

``` r
sm_suppression_report(
  x,
  by = c("subgroup", "year"),
  id_cols = c("site_id", "year"),
  numerator_col = NULL,
  denominator_col = NULL,
  indicator_col = NULL,
  subgroup_col = NULL,
  suppression_col = NULL,
  suppression_flag_value = NULL,
  suppression_when = NULL,
  min_n = 10L,
  accountability_n = 30L
)
```

## Arguments

- x:

  A data frame or tibble with site and year identifiers. In a long table
  use `c_jt` and `n_jt` for the numerator and denominator. In a wide
  table use `c_jt_<indicator>` with either a common `n_jt` or matching
  `n_jt_<indicator>` columns. Keep the two layouts separate, including
  after renaming columns.

- by:

  Distinct names of columns to group by after mapping the names and
  expanding wide rows. The default is `c("subgroup", "year")`. Use
  `NULL` for one overall row.

- id_cols:

  Two column names, site followed by year. Defaults to
  `c("site_id", "year")`.

- numerator_col:

  Name of the column to use as `c_jt`. Leave `NULL` (default) for the
  standard names in `x`.

- denominator_col:

  Name of the column to use as `n_jt`. Leave `NULL` (default) for the
  standard names in `x`.

- indicator_col:

  Name of the indicator column in a long table. With `NULL` (default),
  use `indicator` if present. A long table without this column gets the
  label `"aggregate"`.

- subgroup_col:

  Name of the subgroup column. With `NULL` (default), use `subgroup` if
  present.

- suppression_col:

  Name of the publisher's suppression flag. With `NULL` (default), use
  `suppression_flag` if present. In a wide table the flag applies to
  every indicator in the row.

- suppression_flag_value:

  One or more markers for suppression. Each must have a value. For a
  logical flag, `TRUE` means suppressed. Leave the default `NULL` or
  supply a single `TRUE`. Negate a column that marks observed rows. For
  a character or factor flag, specify the marker, for example `"*"` for
  an asterisk or `""` for a blank. Missing flags alone do not indicate
  suppression.

- suppression_when:

  A function of the numerators `C`, denominators `N` and optionally the
  logical `flag`. The default (`NULL`) uses the Tier 1 rule above.
  Return `TRUE` or `FALSE` for each expanded row or a single logical
  value for all rows. Do not return `NA`. Always mark a missing
  numerator with a positive denominator. For example,
  `function(C, N, flag) is.na(C) | flag` also marks rows with both
  counts missing. A function of counts alone can omit the marker for a
  text or factor flag. Supply the marker when using `flag`,
  `suppression_flag`, or `...` in the function, or when grouping by
  `suppression_flag`.

- min_n:

  Positive whole number (default `10L`) saved in the `min_n` attribute.
  Changing it alone leaves the tier counts unchanged.

- accountability_n:

  Positive whole number (default `30L`) setting the smallest denominator
  for Tier 3.

## Value

A `sitemix_suppression_report` tibble with one row for each combination
of the `by` columns. A wide input row contributes once per indicator.
The grouping columns are followed by these results.

- `n_rows`, `n_tier1`, `n_tier2`, `n_tier3`:

  Integer counts of all rows in the group and those in each tier.

- `pct_suppressed`, `pct_below_accountability`:

  Proportions from 0 to 1. Both use `n_rows` as the denominator. The
  first counts Tier 1 alone. The second counts Tiers 1 and 2 together,
  including suppressed rows with large or hidden denominators.

- `n_denominator_missing`, `n_suppressed_hidden_denominator`:

  Integer counts of all rows missing a denominator and the subset in
  Tier 1, respectively.

- `median_n_suppressed`:

  Median of observed denominators in Tier 1, or `NA` if none are
  observed.

- `denominator_observed_on_suppressed`:

  `TRUE` if every Tier 1 denominator is observed, including when Tier 1
  is empty.

- `suppression_sources`:

  Comma-separated reasons for suppression in the group. The attribute
  `suppression_detection_path` records the rule used for the table as a
  whole.

- `recommended_action`:

  A suggested action for the group. When a denominator is hidden on a
  suppressed row, exclude the row before estimation or consider the
  sensitivity analysis in *Details*. The label for that choice is
  `"drop_or_acknowledge_unquantified_sensitivity"`.

- `sensitivity_role`:

  `"none"` if Tier 1 is empty and `"nonidentified_variance_sensitivity"`
  otherwise. The published counts do not identify the suppressed
  proportion.

- `sensitivity_numeric_variance_available`:

  `TRUE` if there is at least one Tier 1 row and every Tier 1
  denominator is observed.

- `sensitivity_requires_acknowledgement`:

  `TRUE` if there is at least one Tier 1 row. A sensitivity analysis
  then requires explicit acknowledgement.

- `upper_bound_role`:

  Older name for `sensitivity_role`. It uses `"not_applicable"` when
  Tier 1 is empty.

Two older column names give the same information.

- `upper_bound_numeric_variance_available` indicates whether a variance
  can be calculated. The current name is
  `sensitivity_numeric_variance_available`.

- `upper_bound_requires_acknowledgement` indicates whether the analyst
  must acknowledge the sensitivity assumption. This is also recorded in
  `sensitivity_requires_acknowledgement`.

## Details

Suppose a site reports that 1 of 9 students was eligible for free or
reduced-price meals. At the default threshold of 30, this row falls in
Tier 2. If the publisher withholds the 1 but reports the 9, the row
falls in Tier 1 alone. The denominator is the same in both cases.

- Tier 1:

  The publisher flagged the count as suppressed or the numerator is
  missing and the denominator is positive. A function supplied in
  `suppression_when` replaces this rule.

- Tier 2:

  The count is available and the observed denominator is smaller than
  `accountability_n`.

- Tier 3:

  The count is available and the observed denominator is at least
  `accountability_n`.

An observed numerator, including zero, requires a denominator. When both
counts are missing, the row counts toward `n_denominator_missing`. It
enters Tier 1 only if a flag or your rule marks it as suppressed.
Otherwise it belongs to no tier. The three tier counts can therefore sum
to less than `n_rows`.

The size flags in
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
can overlap. Here, changing `accountability_n` moves rows with observed
counts between Tiers 2 and 3. It has no effect on the fixed range of 11
to 29 students used by `sm_smooth_variance(scope = "tier2")`.

**When the denominator is hidden.** A bound on the denominator does not
tell us how many students contributed. Keep the denominator missing in
the report. At estimation, `suppression = "drop"` retains missing
estimates for suppressed rows with observed denominators. First exclude
rows with hidden denominators, including the entire affected site-year
when estimating several indicators together (D1).

For a sensitivity analysis with a hidden denominator, verify suppression
and explicitly mark the row. In
[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md),
set these options together.

- `suppression = "upper_bound"`

- `suppression_sensitivity_acknowledge = TRUE`

- `suppressed_n_strategy = "worst_case_bound"`

- `suppressed_n_bound` equal to a justified positive integer no larger
  than `min_n`.

With suppressed rows this analysis uses `vst = "arcsine"` and
`anscombe = FALSE`. The estimate and SE stay missing. A separate
variance calculation at probability 0.5 is possible only with an
observed denominator.

## See also

- [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  for estimating proportions and handling suppressed input rows.

- [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
  for the post-estimation diagnostics.

- [`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
  and
  [`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md)
  for reshaping subgroup data after checking the original table. The
  second function can drop an entire site and year when a subgroup count
  is suppressed.

- [`vignette("a5-published-aggregates")`](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md)
  and
  [`vignette("a6-diagnostics-and-suppression")`](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
  for the applied walkthroughs.

Other audit:
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)

## Examples

``` r
library(sitemix)

# How many of the 50 sites have fewer than 30 students in each year?
counts <- readRDS(
  system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
)
published <- subset(
  counts,
  select = c(site_id, year, n_jt, c_jt_frpm)
)
published$indicator <- "frpm"
report <- sm_suppression_report(
  published,
  by = "year",
  numerator_col = "c_jt_frpm"
)
report[c("year", "n_rows", "n_tier1", "n_tier2", "n_tier3")]
#> # A tibble: 5 × 5
#>    year n_rows n_tier1 n_tier2 n_tier3
#>   <int>  <int>   <int>   <int>   <int>
#> 1  2021     50       0      32      18
#> 2  2022     50       0      31      19
#> 3  2023     50       0      33      17
#> 4  2024     50       0      33      17
#> 5  2025     50       0      33      17
```
