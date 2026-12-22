# Choosing an input format

Abstract

At one site, 18 of 26 students are eligible for meals and 17 are
enrolled in SNAP. We compare what we can estimate from the two totals
with what we can estimate if we also know how many students belong to
both groups.

At site S028 in 2024, 18 of 26 students were eligible for free or
reduced-price meals (FRPM) and 17 were enrolled in SNAP. Suppose we
received just these two counts and the number of students. Could we
reproduce the analysis we would have done with the student records?

We could estimate each proportion and its standard error (SE). To
estimate the covariance between the two proportions we would also need
to know how many students were in both groups. A file of counts can
answer both questions if it includes that joint count.

## Match your data to a function

| Information in the file | Required columns | Function |
|:---|:---|:---|
| One row per student-year | Site and year, plus binary indicators or a categorical variable | [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md) (A/B/C) |
| One row of sufficient counts per site-year | Site and year, `n_jt`, and the complete counts for the chosen family | [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md) (A/B/C) |
| Published numerator/denominator pairs, possibly with suppression or missing joint counts | Site and year, indicator labels, and numerator/denominator columns in long or wide form | [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md) (D0/D1) |

The letters stand for the family: A for one binary indicator, B for
several, and C for mutually exclusive categories. D0 and D1 are
published tables with one and with several indicators. If a published
table includes the joint counts, use
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md).

We use the 2024 records in `prek_sim` and a table of counts made from
the same records. They describe 50 simulated pre-kindergarten sites and
no real children or programs. [Getting started with site-level
proportions](https://joonho112.github.io/sitemix/articles/a1-getting-started.md)
explains the main columns of the result.

``` r

library(sitemix)
library(dplyr)

students <- prek_sim |>
  filter(year == 2024)

counts <- system.file("extdata", "prek_sim_counts.rds", package = "sitemix") |>
  readRDS() |>
  filter(year == 2024)
```

## Estimate from student records

Each indicator is a column that equals one for a student who belongs to
the group and zero otherwise. A logical column would also work. The
other two columns we need are `site_id` and `year`. We estimate both
proportions at every site and plot three sites.

``` r

est_records <- sm_estimate(
  students,
  family = "multivariate",
  indicators = c("frpm", "snap"),
  vjt = TRUE
)

sm_plot_estimates(est_records, site_id = c("S001", "S028", "S031"))
```

![Dot plot of three sites with one row of panels for FRPM and one for
SNAP. At S028, with 26 students, the FRPM estimate is 69.2% with a
standard error of 9.1 percentage points and the SNAP estimate is 65.4%
with a standard error of 9.3 percentage
points.](a2-input-formats_files/figure-html/student-rows-1.png)

At S028 we estimate that 69.2% of students are eligible for meals, with
an SE of 9.1 percentage points, and that 65.4% are enrolled in SNAP,
with an SE of 9.3. Everything in this figure depends on a site’s two
counts and its number of students. We can therefore draw the same figure
from a published table. The argument `vjt = TRUE` adds the covariance
matrix of the two proportions, which the figure does not show.

If your identifiers have other names, give the site first and the year
second, as in `id_cols = c("school", "term")`. Use character or factor
site identifiers and whole numbers for years. For a file covering one
year, add that year to each row.

For one binary indicator, use `family = "binomial"` and name it in
`indicator`. For a mutually exclusive categorical variable, use
`family = "multinomial"` and name its column in `indicator`. [Analyzing
overlapping indicators and mutually exclusive
categories](https://joonho112.github.io/sitemix/articles/a4-multivariate-multinomial.md)
compares the last two families.

## Estimate from sufficient counts

Now suppose we have one row for each site and year. Which counts let us
reproduce the calculation?

- `"binomial"` (A) requires `n_jt` and one `c_jt_<indicator>` column.
- `"multivariate"` (B) requires `n_jt`, every marginal count, and the
  number of students in both groups for every pair, all from the same
  students. For `frpm` and `snap`, supply `c_jt_frpm`, `c_jt_snap` and
  `c_jt_frpm_snap`.
- `"multinomial"` (C) requires `n_jt` and at least two `c_jt_<category>`
  columns whose sum is `n_jt` in each row. Without `indicators` the
  category count columns determine the order. To set a different order,
  list each category exactly once in `indicators`.

``` r

site_counts <- counts |>
  select(site_id, year, n_jt, c_jt_frpm, c_jt_snap, c_jt_frpm_snap)

site_counts |>
  filter(site_id == "S028")
#> # A tibble: 1 × 6
#>   site_id  year  n_jt c_jt_frpm c_jt_snap c_jt_frpm_snap
#>   <chr>   <int> <int>     <int>     <int>          <int>
#> 1 S028     2024    26        18        17             14

est_counts <- sm_estimate_from_counts(
  site_counts,
  family = "multivariate",
  indicators = c("frpm", "snap"),
  vjt = TRUE
)
```

The functions for counts and for published tables call
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
and tell it which type of data you supplied. Leave out its arguments
`from_counts` and `from_aggregates`, and give additional arguments their
full names, such as `min_n = 10L`.

### What does the joint count add?

Of the 17 students at S028 who were enrolled in SNAP, 14 were eligible
for meals. The matrix `V` for S028 has the variances of the two
proportions on its diagonal and their covariance off the diagonal.

``` r

s028 <- est_counts |>
  filter(site_id == "S028")

as.matrix(s028$V[[1]])
#>             frpm        snap
#> frpm 0.008192990 0.003299954
#> snap 0.003299954 0.008705052
```

Under independent sampling of students at the site, the covariance is
(14/26 - (18/26)(17/26))/26, or about 0.0033. It is positive because
students in one group are more likely to be in the other. The two totals
would have told us only that between 9 and 17 students were in both
groups. The covariance is -0.0041 at one end and 0.0077 at the other. We
need it to calculate the SE of a difference between the two proportions.

The name of the joint count follows the order of the indicators. If we
list SNAP first, sitemix looks for `c_jt_snap_frpm`. If the table has
both columns, they must agree in every row. The order changes the
arrangement of the matrix and none of its values.

Supply every pair count even if you only want separate SEs. With
`vjt = TRUE`, sitemix also checks that the counts could have come from
one group of students. It can do this for two or three indicators. With
four or more it cannot, and it stops if you ask for the matrix. Set
`vjt = FALSE` for separate estimates, or estimate the matrix from
student records.

Check names before importing older tables. With indicators `a`, `b` and
`a_b`, the name `c_jt_a_b` could label either the count for `a_b` or the
joint count for `a` and `b`. With `a`, `b_c`, `a_b` and `c`, two pairs
could both generate `c_jt_a_b_c`. The function stops in these cases.
Choose distinct labels or estimate directly from the individual records.
Version 0.3.1 did not stop, so recompute any results from that version
with such names. Renaming a column after its values have been
overwritten cannot recover the missing counts.

## Estimate from published aggregates

A publisher’s table often has one row for each site, year and indicator.
We arrange the FRPM counts in this form and leave out the joint count.
If the source gives percentages, [compute the counts
first](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.html#what-if-the-table-gives-percentages).

``` r

published <- counts |>
  transmute(site_id, year, indicator = "frpm", c_jt = c_jt_frpm, n_jt)

est_published <- sm_estimate_from_aggregates(published, family = "binomial")
```

The function uses one proportion per site and year for
`family = "binomial"` (D0) and several for `family = "multivariate"`
(D1). How we select one proportion depends on how the table is arranged.

**Long tables.** Each row contains `site_id`, `year`, `indicator`,
`c_jt` and `n_jt`, as above. To select meal eligibility from a table
with several indicators, first keep only its rows. In a D0 call,
`indicator = "frpm"` gives this label to every remaining row. If SNAP
rows are still there, the result can have duplicates.

**Wide tables.** Each numerator has its own column, `c_jt_<indicator>`,
and `indicator = "frpm"` selects `c_jt_frpm`. Provide either one common
`n_jt` or the corresponding `n_jt_<indicator>` for every numerator.
Mixing the two forms is an error.

If the counts have other names, give them in `numerator_col` and
`denominator_col`.
[`?sm_estimate_from_aggregates`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
has an example. For text flags, check the publisher’s definition. For
instance, set `suppression_flag_value = "*"` if an asterisk marks a
suppressed count. Include a blank only if it too means suppressed.

## Do the three inputs agree?

We put the three sets of FRPM estimates in one table and look at S028.

``` r

three_inputs <- bind_rows(
  records = est_records,
  counts = est_counts,
  published = est_published,
  .id = "source"
) |>
  filter(indicator == "frpm")

three_inputs |>
  filter(site_id == "S028") |>
  select(source, n, theta_raw, se_raw, input_mode)
#> # A tibble: 3 × 5
#>   source        n theta_raw se_raw input_mode      
#>   <chr>     <int>     <dbl>  <dbl> <chr>           
#> 1 records      26     0.692 0.0905 student_level   
#> 2 counts       26     0.692 0.0905 counts_full_suff
#> 3 published    26     0.692 0.0905 aggregate
```

The estimate and its SE are the same. `input_mode` still records how we
supplied the data. What about the other 49 sites? For each site, we
calculate the distance between the smallest and the largest of the three
values.

``` r

three_inputs |>
  summarise(
    inputs = n(),
    estimate_gap = max(theta_raw) - min(theta_raw),
    se_gap = max(se_raw) - min(se_raw),
    .by = site_id
  ) |>
  count(inputs, estimate_gap, se_gap, name = "sites")
#> # A tibble: 1 × 4
#>   inputs estimate_gap se_gap sites
#>    <int>        <dbl>  <dbl> <int>
#> 1      3            0      0    50
```

At all 50 sites the three inputs give the same proportion and the same
SE. This works because all three summarize the same students. If the
analysis of the records had left out anyone with a missing SNAP value,
the FRPM count would have had to leave out the same students. We also
used the same transformation and the same corrections in each call. See
[Binomial standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
for the calculation.

The inputs differ in what else we can do with them.

- **Student records** let us add an indicator later or change who is
  excluded.
- **Counts** let us do so only if the table also gives the counts for
  that new set of students.
- **Published totals** do not identify the covariance. If we ask
  [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  for the matrix, it puts zeros off the diagonal and warns that it
  assumed independence. At S028 that zero would replace 0.0033. The
  matrix then uses the scale chosen in `vst`, so set `vst = "none"` to
  compare it with the one above. Record whether the two counts describe
  the same students in `sampling_relation`. Equal denominators alone
  cannot tell us that.

A publisher may also hide a count that we need for the proportion
itself. With a known denominator, `suppression = "drop"` keeps the row
and leaves its estimate and SE missing. If the denominator is hidden
too, we have to make further choices. [Estimating proportions from
published
aggregates](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md)
discusses these cases, D1 and subgroups.

Published totals for several groups do not establish that the groups are
mutually exclusive and cover every student. The function therefore
rejects `family = "multinomial"`. Use student records or complete
category counts.

## Choose the next analysis

- [Estimating proportions for a binary
  indicator](https://joonho112.github.io/sitemix/articles/a3-scenario-binomial.md)
  for transformations and proportions at 0 or 1.
- [Analyzing overlapping indicators and mutually exclusive
  categories](https://joonho112.github.io/sitemix/articles/a4-multivariate-multinomial.md)
  when your data have multiple indicators per site-year.
- [Estimating proportions from published
  aggregates](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md)
  for published totals, suppression, and subgroup tables.
- [Sampling uncertainty in site-level
  proportions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md)
  for the sampling assumptions behind every input format.
