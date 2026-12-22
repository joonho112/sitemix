# Arrange subgroup counts as separate indicators at the same site

Keep each site's ID and use the subgroup names as indicators (Framing
Y). Each indicator keeps its own numerator and denominator. In the
simulated example, site S001 has two rows for 2024. The rate for
`frpm_yes` is based on 8 cases among 12 students and that for `frpm_no`
on 3 among 7.

Use
[`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
to give each group its own site ID (Framing X) or to prepare counts for
shares of a common total. Both functions reshape counts. Neither
estimates rates, standard errors or dependence between groups.

## Usage

``` r
sm_pivot_subgroups_to_indicators(
  data,
  site_col = "site_id",
  year_col = "year",
  subgroup_col,
  numerator_col,
  denominator_col,
  indicator_set = NULL,
  na_action = c("drop_row", "keep_na"),
  suppression_col = NULL,
  suppression_flag_value = NULL
)
```

## Arguments

- data:

  A data frame or tibble with one row per site, year and subgroup. If a
  file reports schools, districts and states together, split it by
  reporting level before calling either subgroup function.

- site_col:

  Name of the character or factor column of site IDs. The default is
  `"site_id"`. Keep leading zeros in the IDs.

- year_col:

  Name of the column of whole-number years. The default is `"year"`.
  Each row needs a site ID and a year.

- subgroup_col:

  Name of the required character or factor column of subgroup labels.
  Labels cannot be empty or missing.

- numerator_col:

  Name of the required column of case counts. Use whole numbers or `NA`
  for missing counts.

- denominator_col:

  Name of the required column of subgroup sizes. Use whole numbers or
  `NA` for missing sizes.

- indicator_set:

  A character vector of at least two distinct subgroup labels in the
  desired order. Each must occur in the data. The default, `NULL`,
  selects all observed labels in order of first appearance for
  characters or in order of used factor levels. The total labels listed
  in
  [`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
  become `"ALL"` before checking for duplicate rows or labels. Two
  labels that then coincide cannot be separate indicators.

- na_action:

  With `"drop_row"` (default), remove the whole site-year if any
  selected group is absent, has a missing count (numerator or
  denominator) or carries a suppression flag. With `"keep_na"`, keep
  these site-years and add a row for each absent group.

- suppression_col:

  Name of a logical, character or factor column marking suppressed
  counts. With `NULL` (default), the function uses `suppression_flag` if
  present. If the column is absent or the flag is missing, the row has
  no suppression flag.

- suppression_flag_value:

  The value or values that mark suppression. For a logical flag, leave
  this at `NULL` (default) or supply a single logical `TRUE`. If `TRUE`
  means observed, reverse the flag first. To read character or factor
  flags, supply one or more exact markers without missing values, for
  example `"*"` or `c("*", "")` if a blank also means suppressed.

## Value

A tibble with one row per selected subgroup in each retained site-year,
ordered by site, year and `indicator_set`. Every site-year has the same
indicators. The function stops if no site-years remain or if there are
fewer than two indicators.

- `site_id`, `year`:

  The original site ID and the integer year.

- `indicator`, `source_subgroup`:

  The subgroup label used for estimation and the publisher's original
  spelling.

- `c_jt`, `n_jt`:

  Case count and denominator for this subgroup at this site in this
  year.

- `suppression_flag`:

  Logical. On a source row this records the publisher's flag. An
  inserted row has `TRUE`, with `NA` for both counts and `NA_character_`
  for `source_subgroup`.

- `framing`:

  The label `"subgroup_as_indicator"`.

The `indicator_set` attribute gives the selected subgroup order. The
`framing` and `na_action` attributes record the choices used to prepare
the table for `aggregate_case = "D1"`.

## Details

**Who contributes to each rate?** Two groups of 12 students can have the
same denominator even if no student belongs to both. Groups may also
overlap. The published counts alone generally cannot tell us how many
students belong to both groups.

For the table `pivoted_y` below, call
[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
with `family = "multivariate"` (D1), `framing = "subgroup_as_indicator"`
and `indicators = attr(pivoted_y, "indicator_set")` to keep the subgroup
order. Choose `sampling_relation` from what the source tells you about
the students. Use `"same_units"` only if all the rates describe the same
observed students, `"different_units"` if the sets of students differ
and `"unknown"` (default) when the source does not say. The pivot makes
no such choice.

The first D1 fit warns about working independence even if you omit the
covariance matrix. With `vjt = TRUE`, the zeros off the diagonal express
this assumption. See
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
for conditions on pairwise covariance bounds on the original scale and
for projected sensitivity scenarios.

**Missing and suppressed counts.** If the publisher withholds the count
for one of the two groups at S001, the default drops both rows for that
year. Use `na_action = "keep_na"` to inspect them. A site-year with none
of the selected labels is absent in either case.

When estimating from this table, `suppression = "drop"` requires
observed denominators. Exclude site-years with hidden denominators
first. For a sensitivity analysis with a justified denominator bound,
use `suppression = "upper_bound"`,
`suppression_sensitivity_acknowledge = TRUE`,
`suppressed_n_strategy = "worst_case_bound"` and `suppressed_n_bound`.
An absent row supplies no such bound. With the denominator hidden, the
bound alone gives no numerical variance estimate. When keeping
suppressed rows for estimation, leave `vjt = FALSE` and `fpc = NULL`.

## See also

- [`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
  for separate site IDs or shares of a common total.

- [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  for subgroup rates and
  [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
  for sensitivity to dependence.

- [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  to check flags in the source file.

- [`vignette("a5-published-aggregates", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md)
  for an example with published counts.

Other reshape:
[`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)

## Examples

``` r
library(sitemix)

# How many students in each of two groups took up a benefit?
subgroups <- data.frame(
  site_id = c("S001", "S001", "S002", "S002"),
  year = 2024L,
  subgroup = c("ell", "non_ell", "ell", "non_ell"),
  c_jt = c(8, 3, 4, 10),
  n_jt = c(12, 7, 6, 15)
)

# The schools stay as they are and each group becomes an indicator.
sm_pivot_subgroups_to_indicators(
  subgroups,
  subgroup_col = "subgroup",
  numerator_col = "c_jt",
  denominator_col = "n_jt"
)
#> # A tibble: 4 × 8
#>   site_id  year indicator source_subgroup  c_jt  n_jt suppression_flag framing  
#>   <chr>   <int> <chr>     <chr>           <int> <int> <lgl>            <chr>    
#> 1 S001     2024 ell       ell                 8    12 FALSE            subgroup…
#> 2 S001     2024 non_ell   non_ell             3     7 FALSE            subgroup…
#> 3 S002     2024 ell       ell                 4     6 FALSE            subgroup…
#> 4 S002     2024 non_ell   non_ell            10    15 FALSE            subgroup…
```
