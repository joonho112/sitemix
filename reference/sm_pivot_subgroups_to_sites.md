# Arrange published counts for subgroup rates or shares of a site total

To estimate a rate within each subgroup, give each site-subgroup pair
its own `site_id`. By default, this function keeps the year and both
subgroup counts (Framing X). To keep the original site ID and label each
subgroup as an indicator, use
[`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md).

To estimate each subgroup's share of a common total, choose one of the
two composition options below. The function prepares counts for
estimation. It does not calculate rates or standard errors.

## Usage

``` r
sm_pivot_subgroups_to_sites(
  data,
  site_col = "site_id",
  year_col = "year",
  subgroup_col,
  numerator_col,
  denominator_col,
  indicator = "subgroup_rate",
  separator = "_",
  level_override = NULL,
  rtype_col = NULL,
  partition_target = c("none", "denominator_composition", "case_composition"),
  partition_tolerance = 0.5,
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

- indicator:

  One nonempty label for the rate in all subgroups. The default is
  `"subgroup_rate"`.

- separator:

  One nonempty string joining site and subgroup labels for subgroup
  rates. The default is `"_"`.

- level_override:

  Leave at `NULL`. Any other value stops the call
  (`sitemix_error_invalid_level_override`).

- rtype_col:

  Leave at `NULL`. Any other value stops the call
  (`sitemix_error_invalid_level_override`). Split the file by reporting
  level before calling this function.

- partition_target:

  Use `"none"` (default) for rates within groups,
  `"denominator_composition"` for shares of the population or
  `"case_composition"` for shares of the cases.

- partition_tolerance:

  Largest absolute difference allowed between the sum of the category
  counts and the corresponding `ALL` count. Supply one finite,
  nonnegative number. The default of `0.5` requires equality for
  whole-number counts.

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

For subgroup rates, a tibble with one row per site, year and subgroup.
It retains rows with missing counts or suppression flags.

- `site_id`, `year`:

  The combined ID and integer year. A recognized total uses `"ALL"` in
  the ID.

- `source_site_id`, `source_subgroup`:

  The original site ID and the publisher's spelling of the subgroup
  label.

- `indicator`, `framing`:

  The supplied rate label and `"subgroup_as_site"`.

- `c_jt`, `n_jt`:

  The subgroup's case count and denominator.

- `suppression_flag`:

  Logical. Only a publisher flag sets this to `TRUE`. A missing count
  alone leaves it `FALSE`.

For a composition, a tibble with one row per original `site_id` and
`year`. Each `c_jt_<category>` column holds a category count. Their sum
gives the common denominator `n_jt`. The `ALL` row serves only to check
the sum. The attributes `partition_categories` and `indicator_order`
give the category order. Pass this order as `indicators` to
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
with `family = "multinomial"` (Scenario C).

## Details

**Which denominator?** In the simulated example, S001 reports 8 cases
among 12 students in `frpm_yes` and 3 among 7 in `frpm_no`. With the
default `partition_target = "none"`, the two rates of interest are 8/12
and 3/7. Use
[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
with `family = "binomial"` and `framing = "subgroup_as_site"` for these
rates (D0).

The first group becomes `S001_frpm_yes` in 2024. If the publisher marks
that row with `"*"`, naming the flag column and setting
`suppression_flag_value = "*"` keeps the row and sets
`suppression_flag = TRUE`.

Suppose the two groups divide the students into mutually exclusive
categories and the school also reports an `ALL` row with 11 cases among
19 students. The first group's share depends on whom we count.

- `"denominator_composition"`:

  Of the 19 students, 12 are in the first group. Use the subgroup
  denominators as category counts and check their sum against the `ALL`
  denominator. Suppressed numerators are allowed. The function checks
  the type of the flag column but does not decode the markers for this
  option.

- `"case_composition"`:

  Of the 11 cases, 8 are in the first group. Use the subgroup numerators
  as category counts and check their sum against the `ALL` numerator.
  All numerators, including the total, must be observed and free of
  suppression flags.

For either composition, every site-year needs exactly one total row and
the same set of at least two categories. Include a row with zero for
each empty category. The selected counts must be observed and
nonnegative. Their sum and the reported total must both be positive and
agree within `partition_tolerance`. Check that the groups cover everyone
counted exactly once. Agreement of the totals alone cannot rule out
overlap.

**Site and subgroup labels.** The function treats `"ALL"`,
`"ALL STUDENT"`, `"ALL STUDENTS"`, `"TOTAL"` and `"OVERALL"` as `"ALL"`.
It accepts differences in case, surrounding spaces and punctuation
between words, as well as `"ALLSTUDENT"`, `"ALLSTUDENTS"` and
`"OVER ALL"`. Two total rows for one site-year give an error.

Choose a separator that distinguishes the pairs across all years. For
example, site `A_B` with subgroup `C` and site `A` with subgroup `B_C`
would both yield `A_B_C`. The function stops in this case. Try
`separator = "|"` and supply all years together so that the function can
check the combined IDs.

## See also

- [`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md)
  for subgroup rates within the original site (Framing Y).

- [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  for rates within groups and
  [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
  for shares of a common total.

- [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  to check flags in the source file.

- [`vignette("a5-published-aggregates", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md)
  for an example with published counts.

Other reshape:
[`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md)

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

# Each school and group becomes a site of its own.
as_sites <- sm_pivot_subgroups_to_sites(
  subgroups,
  subgroup_col = "subgroup",
  numerator_col = "c_jt",
  denominator_col = "n_jt",
  indicator = "take_up"
)
as_sites
#> # A tibble: 4 × 9
#>   site_id     year indicator  c_jt  n_jt suppression_flag framing source_site_id
#>   <chr>      <int> <chr>     <int> <int> <lgl>            <chr>   <chr>         
#> 1 S001_ell    2024 take_up       8    12 FALSE            subgro… S001          
#> 2 S001_non_…  2024 take_up       3     7 FALSE            subgro… S001          
#> 3 S002_ell    2024 take_up       4     6 FALSE            subgro… S002          
#> 4 S002_non_…  2024 take_up      10    15 FALSE            subgro… S002          
#> # ℹ 1 more variable: source_subgroup <chr>

est <- sm_estimate_from_aggregates(
  as_sites,
  family = "binomial",
  framing = "subgroup_as_site"
)
est[c("site_id", "n", "theta_raw", "se_raw")]
#> # A tibble: 4 × 4
#>   site_id          n theta_raw se_raw
#>   <chr>        <int>     <dbl>  <dbl>
#> 1 S001_ell        12     0.667  0.136
#> 2 S001_non_ell     7     0.429  0.187
#> 3 S002_ell         6     0.667  0.192
#> 4 S002_non_ell    15     0.667  0.122
```
