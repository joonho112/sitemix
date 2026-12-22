# Estimating proportions from published aggregates

Abstract

We estimate meal eligibility and SNAP enrollment from a table of counts.
We then use the same subgroup counts to answer two questions about rates
within schools and show how a withheld count affects the analysis.

Suppose a school reports how many students were eligible for free or
reduced-price meals (FRPM) and how many were enrolled in SNAP. We want a
proportion and standard error (SE) for each outcome at each school. Can
we also tell how many students belonged to both groups?

We use the 2024 counts from `prek_sim` to construct a table like the one
a school might publish. We deliberately leave out the number of students
in both groups. Later we use a separate example with counts by subgroup.
Both examples are simulated (see
[`?prek_sim`](https://joonho112.github.io/sitemix/reference/prek_sim.md)).
[Choosing an input
format](https://joonho112.github.io/sitemix/articles/a2-input-formats.md)
discusses what to do if you also have the joint counts or the original
student records.

## What proportion were eligible for meals?

A published table often has one row for each site, year and outcome.
Here `c_jt` counts the students in the group, and `n_jt` counts the
students with a recorded value.

``` r

library(sitemix)
library(dplyr)

counts <- system.file("extdata", "prek_sim_counts.rds", package = "sitemix") |>
  readRDS() |>
  filter(year == 2024)

published <- bind_rows(
  frpm = select(counts, site_id, year, c_jt = c_jt_frpm, n_jt),
  snap = select(counts, site_id, year, c_jt = c_jt_snap, n_jt),
  .id = "indicator"
)

published |>
  filter(site_id == "S001")
#> # A tibble: 2 × 5
#>   indicator site_id  year  c_jt  n_jt
#>   <chr>     <chr>   <int> <int> <int>
#> 1 frpm      S001     2024     1     9
#> 2 snap      S001     2024     2     9
```

At S001 one of nine students was eligible for meals and two were
enrolled in SNAP. For one outcome (D0), keep its rows and use
`family = "binomial"`.

``` r

meals <- published |>
  filter(indicator == "frpm") |>
  sm_estimate_from_aggregates(family = "binomial")

meals |>
  select(site_id, n, theta_raw, se_raw, theta_hat, se) |>
  head(3)
#> # A tibble: 3 × 6
#>   site_id     n theta_raw se_raw theta_hat    se
#>   <chr>   <int>     <dbl>  <dbl>     <dbl> <dbl>
#> 1 S001        9     0.111  0.105     0.340 0.167
#> 2 S002       10     0.8    0.126     1.11  0.158
#> 3 S003        8     0.5    0.177     0.785 0.177
```

At S001 the observed proportion (`theta_raw`) is 1/9. Under a binomial
model with independent students and a common probability of eligibility
at the site, the estimate is 11.1% with an SE of 10.5 percentage points
(`se_raw` times 100). On the default arcsine scale, `theta_hat` is
`asin(sqrt(1/9))`, about 0.340, and `se` is `1/(2 * sqrt(9))`, about
0.167.

Select the rows *before* the call. In a long table, `indicator = "frpm"`
would give that name to every row, including those for SNAP. In a wide
table, with one row per site and year, the same argument selects the
numerator column `c_jt_frpm`.

``` r

wide <- counts |>
  select(site_id, year, n_jt, c_jt_frpm, c_jt_snap)

meals_wide <- sm_estimate_from_aggregates(
  wide,
  family = "binomial",
  indicator = "frpm"
)

meals_wide |>
  filter(site_id == "S001") |>
  select(site_id, n, theta_raw, se_raw, theta_hat, se)
#> # A tibble: 1 × 6
#>   site_id     n theta_raw se_raw theta_hat    se
#>   <chr>   <int>     <dbl>  <dbl>     <dbl> <dbl>
#> 1 S001        9     0.111  0.105     0.340 0.167
```

The result is the same. In a wide table, supply either a shared `n_jt`
or a matching `n_jt_<indicator>` for each count, never both. We left out
the column `c_jt_frpm_snap`. Its name could describe a joint count or a
third indicator, and the function stops when it cannot tell. A single
suppression flag in a wide row applies to all its indicators. Use long
form if the flags differ.

### What if the table gives percentages?

The numerator must be a whole number. If the source gives a percentage
and the number of students, compute the count first. Make sure that
`n_jt` counts the students behind the percentage. It can be smaller than
the enrollment.

``` r

tibble(site_id = "S001", year = 2024, percent = 11.1, n_jt = 9) |>
  mutate(c_jt = round(n_jt * percent / 100)) |>
  sm_estimate_from_aggregates(family = "binomial", indicator = "frpm") |>
  select(site_id, n, theta_raw, se_raw)
#> # A tibble: 1 × 4
#>   site_id     n theta_raw se_raw
#>   <chr>   <int>     <dbl>  <dbl>
#> 1 S001        9     0.111  0.105
```

A percentage rounded to one decimal place identifies the count at a
school with at most 1,000 students. A whole percentage does so for at
most 100 students. At a larger school, several counts can lead to the
same percentage, so the computed count is approximate. The proportion
can then be off by up to 1 percentage point for whole percentages, or
0.1 for one decimal place. The standard error does not include this
error. Look closely at 0% and 100%: one of 300 students is published as
0%.

## Can we estimate both proportions together?

For two or more outcomes (D1), use `family = "multivariate"`. We know
from the construction of `prek_sim` that the same students contributed
to both counts, and we say so with `sampling_relation = "same_units"`.
Two equal denominators alone would leave this question open. Use
`"different_units"` if the source establishes that the groups differ,
and `"unknown"` (the default) if the source does not say.

``` r

both <- sm_estimate_from_aggregates(
  published,
  family = "multivariate",
  sampling_relation = "same_units",
  vst = "none",
  vjt = TRUE
)
#> Warning: Working-independence default selected for D1 aggregate input.
#> ✖ Expected `identified within-site covariance off-diagonals`.
#> ℹ Actual: `off-diagonals structurally unidentified from marginal aggregates`.
#> ℹ Fix: Use `sm_frechet_envelope()` for dependence sensitivity under an eligible design.
```

``` r

sm_plot_estimates(both, site_id = c("S001", "S028", "S031"))
```

![Dot plot of three sites with one row of panels for FRPM and one for
SNAP. At S001 the estimates are 11.1% and 22.2%, with standard errors of
10.5 and 13.9 percentage points. At S028 they are 69.2% and 65.4%, with
9.1 and 9.3. At S031 they are 58.3% and 8.3%, with 14.2 and
8.0.](a5-published-aggregates_files/figure-html/two-rates-plot-1.png)

Each outcome has its own panels. The two proportions at a site come from
the same students, and we may read them one at a time. What about their
difference? For its SE we need their covariance.

``` r

sm_plot_covariance(both, site_id = "S001")
```

![Covariance matrix for FRPM and SNAP at S001. The variances are 0.0110
and 0.0192. Both cells off the diagonal read 0
(assumed).](a5-published-aggregates_files/figure-html/assumed-zero-1.png)

The published counts leave open whether the one student eligible for
meals was among the two enrolled in SNAP. sitemix writes zeros off the
diagonal, and the first such call in an R session warns about it. The
zeros are an assumption of independence. They were not estimated.
[Variance smoothing and Fréchet sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
shows how far the covariance could be from zero, and [the Fréchet
derivation](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md)
gives the conditions for these ranges.

We set `vst = "none"` so that the matrix describes the proportions. With
the default, it would hold variances on the arcsine scale. Denominators
may differ across indicators, but each site and year must have the same
set of indicators. Use the plural `indicators` to select and order two
or more labels.

## Reading a publisher’s CSV

Check the publisher’s conventions for missing values before reading the
file. In the small file below, a missing numerator appears as `""` or as
`"NA"`, and an asterisk marks a suppressed count. The site IDs have
leading zeros.

``` r

csv_text <- 'site_id,year,indicator,c_jt,n_jt,suppression_flag
001,2024,frpm,"",9,*
002,2024,frpm,"NA",12,*
003,2024,frpm,3,14,'

from_csv <- read.csv(
  text = csv_text,
  colClasses = "character",
  na.strings = character()
) |>
  as_tibble() |>
  mutate(
    c_jt = c_jt |> na_if("") |> na_if("NA") |> as.numeric(),
    n_jt = as.numeric(n_jt),
    year = as.integer(year)
  )

from_csv
#> # A tibble: 3 × 6
#>   site_id  year indicator  c_jt  n_jt suppression_flag
#>   <chr>   <int> <chr>     <dbl> <dbl> <chr>           
#> 1 001      2024 frpm         NA     9 "*"             
#> 2 002      2024 frpm         NA    12 "*"             
#> 3 003      2024 frpm          3    14 ""
```

We read every column as text. This keeps `001` from becoming 1 and keeps
a blank flag different from a missing one. Then we convert the counts.
If a count contains any other text,
[`as.numeric()`](https://rdrr.io/r/base/numeric.html) turns it into `NA`
and warns. Do not ignore that warning.

``` r

from_csv |>
  sm_estimate_from_aggregates(
    family = "binomial",
    suppression_flag_value = "*"
  ) |>
  select(site_id, n, theta_raw, se_raw, flag_suppressed)
#> # A tibble: 3 × 5
#>   site_id     n theta_raw se_raw flag_suppressed
#>   <chr>   <int>     <dbl>  <dbl> <lgl>          
#> 1 001         9    NA     NA     TRUE           
#> 2 002        12    NA     NA     TRUE           
#> 3 003        14     0.214  0.110 FALSE
```

The two suppressed rows stay in the result without an estimate. We told
the function that `"*"` marks a suppressed count. Include `""` only if
the publisher says that a blank means suppressed. For a logical flag,
`TRUE` means suppressed, and you can leave `suppression_flag_value` out.
The function looks for a column called `suppression_flag`. Name a
different one in `suppression_col`.

If the counts have other column names, give them in `numerator_col`,
`denominator_col` and `indicator_col`. These refer to the original file.
If a publisher uses `n_jt` for the numerator, also name the column that
contains the denominator.

## Should the site identifier include the subgroup?

Now consider a separate simulated table for five schools. Each school
reports how many students took up a meal benefit in each of two groups,
English language learners (`ell`) and other students (`non_ell`).

``` r

subgroups <- tribble(
  ~site_id, ~subgroup, ~c_jt, ~n_jt,
  "S001", "ell",       8, 12,
  "S001", "non_ell",   3,  7,
  "S002", "ell",       4,  6,
  "S002", "non_ell",  10, 15,
  "S003", "ell",       7, 11,
  "S003", "non_ell",   6, 10,
  "S004", "ell",       5,  9,
  "S004", "non_ell",   5,  8,
  "S005", "ell",       9, 13,
  "S005", "non_ell",   8, 12
) |>
  mutate(year = 2024L)
```

At S001, 8 of 12 students in the first group took up the benefit, and 3
of 7 in the second. We can keep these rates in either of two
arrangements. The choice depends on what a site identifier should
represent in the analysis.

Before reshaping, separate schools, districts, and states if the file
mixes reporting levels. Check that each site, year, and subgroup appears
once.
[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
stops if a `subgroup` column remains. To analyze just one subgroup,
select its rows and remove the column.

### One rate for each school and subgroup (Framing X)

To follow each school and subgroup combination over time, give each pair
its own identifier.

``` r

as_sites <- sm_pivot_subgroups_to_sites(
  subgroups,
  subgroup_col = "subgroup",
  numerator_col = "c_jt",
  denominator_col = "n_jt",
  indicator = "take_up"
)

est_sites <- sm_estimate_from_aggregates(
  as_sites,
  family = "binomial",
  framing = "subgroup_as_site"
)

sm_plot_estimates(est_sites)
```

![Dot plot with ten rows, two for each of five schools. At S001 the
estimate is 66.7% for 12 English language learners and 42.9% for 7 other
students, with standard errors of 13.6 and 18.7 percentage points. At
the other four schools the two estimates differ by at most 7 percentage
points.](a5-published-aggregates_files/figure-html/framing-x-1.png)

The ten rows are ten combinations of school and subgroup. The file still
describes five schools. The gap at S001 is 23.8 percentage points, but
the two estimates come from 12 and 7 students and have SEs of 13.6 and
18.7.

Supply all years together so the function can check for ambiguous IDs.
For example, site `A_B` with subgroup `C` and site `A` with subgroup
`B_C` both yield `A_B_C`. The function stops if two pairs produce the
same ID. Choose `separator = "|"` if it makes the pairs unique. The
columns `source_site_id` and `source_subgroup` keep the original labels.

### Two rates at each school (Framing Y)

For a comparison within schools, keep the original site ID and make each
subgroup an indicator. The two groups contain different students, so we
set `sampling_relation = "different_units"`. Even if both groups had 12
students, they would still be different groups.

``` r

as_indicators <- sm_pivot_subgroups_to_indicators(
  subgroups,
  subgroup_col = "subgroup",
  numerator_col = "c_jt",
  denominator_col = "n_jt"
)

est_indicators <- sm_estimate_from_aggregates(
  as_indicators,
  family = "multivariate",
  indicators = c("ell", "non_ell"),
  framing = "subgroup_as_indicator",
  sampling_relation = "different_units"
)
```

``` r

sm_plot_estimates(est_indicators) +
  ggplot2::labs(
    subtitle = "Share of each subgroup that took up the benefit, 2024"
  )
```

![The same ten estimates in two groups of panels. The upper panels show
the five schools for English language learners and the lower panels show
them for other
students.](a5-published-aggregates_files/figure-html/framing-y-plot-1.png)

The ten estimates have not changed. We now have five sites, each with
two indicators, and the panels compare schools within a subgroup. The
indicators are named after the subgroups, so we wrote the outcome in the
heading ourselves. The argument `framing` only labels the result.

Both helpers return logical suppression flags. If the original file used
a text marker, specify it when reshaping and leave it out when
estimating.

### A missing subgroup can remove a school

By default
[`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md)
removes a whole site-year if any selected subgroup is missing or
suppressed. With `na_action = "keep_na"` we can inspect what was
missing. A subgroup absent from the source gets a new row with
`source_subgroup = NA` and `suppression_flag = TRUE`. This tells us that
the row was added. It cannot establish why the publisher omitted it or
how large the group was. A row already present with both counts missing
keeps its flag, which is `FALSE` if the file has none.

Exclude site-years with hidden denominators before you estimate. The
next article shows what [a sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
would need in order to keep them.

### When the denominator should be a site total

The first rate at S001 answers the question “Among 12 English language
learners, how many took up the benefit?” Suppose the publisher also
supplies an `ALL` row with 11 cases among 19 students. Two other
proportions then become relevant.

| Question about S001 | Proportion | `partition_target` |
|:---|:---|:---|
| What share of all students were English language learners? | 12/19 | `"denominator_composition"` |
| What share of students who took up the benefit were English language learners? | 8/11 | `"case_composition"` |

For either share,
[`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
returns wide category counts for
`sm_estimate_from_counts(family = "multinomial")`. The groups must cover
the relevant population exactly once. Each site-year needs the same
complete set of at least two categories and one total row. Report an
actual zero for an empty group. An absent group gives no evidence that
its size was zero.

The common `n_jt` is the sum of the selected category counts. Both the
sum and the corresponding published total must be positive and agree
within `partition_tolerance`. Agreement alone cannot rule out
overlapping groups. The share of all students uses the group sizes and
allows suppressed numerators. The share of students who took up the
benefit requires the count for every group and for the total.

Publishers name the row for all students in different ways, such as
`TOTAL` or `All Students`. Both functions call it `ALL`. If a site-year
has two rows for all students under different names, they stop.

## How many rows did the publisher withhold?

In an analysis of published data, run
[`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
on the original rows before filtering or reshaping. Otherwise a
site-year lost while reshaping would be absent from the report. We
return to the 100 published rows.

``` r

published |>
  sm_suppression_report(by = c("indicator", "year")) |>
  select(indicator, n_rows, n_tier1, n_tier2, n_tier3, pct_below_accountability)
#> # A tibble: 2 × 6
#>   indicator n_rows n_tier1 n_tier2 n_tier3 pct_below_accountability
#>   <chr>      <int>   <int>   <int>   <int>                    <dbl>
#> 1 frpm          50       0      33      17                     0.66
#> 2 snap          50       0      33      17                     0.66
```

For each outcome, none of the 50 rows was suppressed (Tier 1), 33 had
fewer than 30 students (Tier 2), and 17 had at least 30 (Tier 3). The
threshold is the default `accountability_n`. The last column is the
share in Tiers 1 and 2 combined, 33/50=0.66. Release decisions depend on
the publisher’s rules.

How uncertain could a suppressed rate be? With
`suppression = "upper_bound"` the estimate stays missing, and the
package reports the largest variance that a rate from that many students
could have. [The next
article](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
works through an example.

## Where to go next

[Checking estimates and handling suppressed
data](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
traces flagged estimates back to the source counts. [Sampling
uncertainty from published
aggregates](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md)
derives the variance of a comparison when the overlap is unknown.
[Variance smoothing and Fréchet sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
examines how assumptions about that overlap affect a joint analysis.
