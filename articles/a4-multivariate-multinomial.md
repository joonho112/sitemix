# Analyzing overlapping indicators and mutually exclusive categories

Abstract

Can one student contribute to both counts? We use a site’s program
indicators and a simulated language classification to show how that
question determines the covariance calculation. We also examine what
happens when a student has a missing value or a category has no members.

Suppose we want to compare the proportion of students eligible for free
or reduced-price meals (FRPM) with the proportion enrolled in SNAP. A
student may contribute to both counts. Now suppose we classify each
student by one primary language and compare two language groups. By
construction no student contributes to both counts. What difference does
this make to the precision of our comparisons?

We use the same 50 simulated sites in `prek_sim` for both analyses,
adding a simulated language variable for the second. These examples
illustrate the calculations without describing any real children or
programs. [Choosing an input
format](https://joonho112.github.io/sitemix/articles/a2-input-formats.md)
discusses student records, counts and published tables.

## Choose from the observed variables

| Data | Family and argument | Information used for covariance |
|:---|:---|:---|
| Several binary indicators that may apply to the same student | `family = "multivariate"`, `indicators = c(...)` (B) | Number of students in each group and in each pair of groups |
| One categorical variable with exactly one category per student | `family = "multinomial"`, `indicator = "..."` (C) | Number of students in each category, adding up to the number at the site |

A student’s FRPM eligibility and enrollment in SNAP, WIC and TANF give
us four binary indicators. In contrast, we will assign each student one
label for primary language, English, Spanish or Other. The distinction
rests on the recording rule. If families could list several languages,
we would need binary indicators for those responses as well.

When two indicators can overlap, we need to know how often they actually
do. Depending on the joint count, the estimated covariance can be
positive, negative or zero. For mutually exclusive categories we already
know the joint count is zero.

## Estimate overlapping binary indicators

We start with the four indicators for 2024. We give their names in
`indicators` and request a covariance matrix with `vjt = TRUE`.

``` r

library(sitemix)
library(dplyr)

students <- prek_sim |>
  filter(year == 2024)

benefits <- sm_estimate(
  students,
  family = "multivariate",
  indicators = c("frpm", "snap", "wic", "tanf"),
  vjt = TRUE
)

benefits |>
  filter(site_id == "S001") |>
  select(indicator, n, theta_raw, se_raw)
#> # A tibble: 4 × 4
#>   indicator     n theta_raw se_raw
#>   <chr>     <int>     <dbl>  <dbl>
#> 1 frpm          9     0.111 0.105 
#> 2 snap          9     0.222 0.139 
#> 3 wic           9     0.111 0.105 
#> 4 tanf          9     0     0.0763
```

The four rows describe the same nine students at S001. Together they
share one covariance matrix, which
[`sm_plot_covariance()`](https://joonho112.github.io/sitemix/reference/sm_plot_covariance.md)
draws.

``` r

sm_plot_covariance(benefits, site_id = "S001")
```

![Covariance matrix for FRPM, SNAP, WIC and TANF at S001. The variances
on the diagonal are 0.0110, 0.0192, 0.0110 and 0.00582. The covariance
is -0.00274 for FRPM and SNAP, -0.00137 for FRPM and WIC, and 0.00960
for SNAP and WIC. The covariances with TANF are
0.](a4-multivariate-multinomial_files/figure-html/overlapping-matrix-1.png)

These variances and covariances treat the nine students as independent
draws from the population that S001 serves. The four indicators for one
student may be related in any way. If we only wanted to describe these
nine, every entry would be zero.

One of the nine students was eligible for meals, and two were enrolled
in SNAP. None met both conditions. The estimated covariance of the two
proportions is therefore (0 - (1/9)(2/9))/9, about -0.0027. The one
student enrolled in WIC was also enrolled in SNAP, and that covariance
is positive. No student was enrolled in TANF, so its covariances are
zero.

On the diagonal are the variances, the squares of `se_raw`. For TANF the
usual formula would give a variance of zero. The value 0.0058 is the
square of the default Wilson SE, 0.076. [Estimating proportions for a
binary
indicator](https://joonho112.github.io/sitemix/articles/a3-scenario-binomial.md)
explains this adjustment. The matrix describes the proportions even
though `theta_hat` and `se` use the arcsine scale by default.

To calculate with the matrix, take it from the column `V`. The four rows
hold the same matrix, and we use the first.

``` r

s001 <- benefits |>
  filter(site_id == "S001")

as.matrix(s001$V[[1]])["frpm", "snap"]
#> [1] -0.002743484
```

### Check who enters the common denominator

What if we know a student’s meal eligibility but lack a SNAP record? By
default, sitemix omits that student from both calculations. To see the
effect, we remove all nine FRPM values at S001 and three SNAP values at
S002. The call warns that it drops records with missing values. Use
`na_action = "error"` to stop instead.

``` r

incomplete <- students |>
  mutate(
    frpm = if_else(site_id == "S001", NA, frpm),
    snap = if_else(site_id == "S002" & row_number() <= 3, NA, snap),
    .by = site_id
  )

retained <- sm_estimate(
  incomplete,
  family = "multivariate",
  indicators = c("frpm", "snap")
)
#> Warning: Rows with missing indicator values will be dropped.
#> ℹ Actual: `12 missing in frpm, snap`.
#> ℹ Fix: Inspect attr(sm_diagnose(x, verbose = FALSE), "student_counts") for complete rows by site and year.

check <- sm_diagnose(retained, verbose = FALSE)

attr(check, "student_counts") |>
  filter(site_id %in% c("S001", "S002")) |>
  select(site_id, year, n_input, n_complete, dropped)
#> # A tibble: 2 × 5
#>   site_id  year n_input n_complete dropped
#>   <chr>   <int>   <int>      <int> <lgl>  
#> 1 S001     2024       9          0 TRUE   
#> 2 S002     2024      10          7 FALSE
```

S001 has no estimate. At S002, all ten students still have an FRPM
record, yet both estimates now use seven students. They describe
students with complete records, who may differ from those with a missing
value. Adding `n` across the two rows would count those students twice.
If you change the set of indicators, check who remains before comparing
estimates.

## Estimate mutually exclusive categories

The original records contain no language variable. We add a single label
for each student. The probabilities 0.70, 0.25 and 0.05 are choices for
this example, and the seed makes it repeatable.

``` r

set.seed(1)

languages <- prek_sim |>
  mutate(
    primary_language = sample(
      c("english", "spanish", "other"),
      size = n(),
      replace = TRUE,
      prob = c(0.70, 0.25, 0.05)
    )
  ) |>
  filter(year == 2024)

language <- sm_estimate(
  languages,
  family = "multinomial",
  indicator = "primary_language",
  vjt = TRUE
)

language |>
  filter(site_id == "S001") |>
  select(indicator, n, theta_raw, se_raw)
#> # A tibble: 3 × 4
#>   indicator     n theta_raw se_raw
#>   <chr>     <int>     <dbl>  <dbl>
#> 1 english       9     0.778 0.139 
#> 2 other         9     0     0.0763
#> 3 spanish       9     0.222 0.139
```

At S001 seven students have the label English and two have Spanish. Why
do we also see a row for Other? That category occurs at other sites, so
it enters every site’s result.

``` r

sm_plot_covariance(language, site_id = "S001")
```

![Covariance matrix for English, Other and Spanish at S001. The
variances of English and Spanish are both 0.0192, and their covariance
is -0.0192. The row and the column for Other contain only
zeros.](a4-multivariate-multinomial_files/figure-html/language-matrix-1.png)

The English and Spanish proportions both have a variance of about
0.0192, and their covariance is -0.0192. All nine students belong to one
of these two categories. If one more student had been in the first, one
fewer would have been in the second.

For categories that cover every student the proportions sum to one. This
**simplex** constraint makes each row of the matrix sum to zero. The
matrix is therefore singular, and we cannot invert it. That is the
expected result.

Compare Other with TANF in the first figure. No student belongs to
either group, and `se_raw` is 0.076 for both. But Other has zeros in its
entire row and column. A positive variance there would break the zero
sum. The SE in the table and the diagonal of the matrix therefore
disagree for an empty category. Use `se_raw` to report the proportion by
itself and the matrix to calculate with several categories. An empty
category at a site can still occur in the population. [Covariance for
multinomial
proportions](https://joonho112.github.io/sitemix/articles/m4-multinomial-simplex.md)
gives the derivation and discusses a census.

Categories appear in the order of their labels, sorted by UTF-8 bytes.
For a factor, sitemix follows the order of its levels and omits levels
that do not occur. To keep a category that is absent from the entire
sample, provide a column of zeros in a table of counts.

## What does this mean for a comparison?

The variance of a difference is the sum of the two variances minus twice
their covariance. We read all three numbers from the figures.

| Difference at S001 | Estimate | SE with the covariance | SE if we ignored it |
|:---|---:|---:|---:|
| FRPM - SNAP | -11.1 | 100\sqrt{0.0110+0.0192+2(0.0027)}=18.9 | 17.4 |
| English - Spanish | 55.6 | 100\sqrt{0.0192+0.0192+2(0.0192)}=27.7 | 19.6 |

All values are in percentage points. Both covariances at S001 are
negative, and so both differences are less precise than separate SEs
would suggest. For mutually exclusive categories, the covariance is
never positive. For overlapping indicators we need the joint count. SNAP
and WIC at S001 have a positive covariance, which would make their
difference more precise.

This calculation needs no inverse, so it also works for the singular
matrix. [Using estimates and covariance matrices in further
analyses](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md)
repeats it for all 50 sites.

If we plan to fit a separate model for each indicator, we do not need
the matrix. Choose the columns first and then the rows. sitemix stops if
we keep the matrix with only some of its indicators.

``` r

benefits |>
  select(site_id, year, indicator, theta_hat, se, estimate_scale) |>
  filter(indicator == "frpm") |>
  head(3)
#> # A tibble: 3 × 6
#>   site_id  year indicator theta_hat    se estimate_scale
#>   <chr>   <int> <chr>         <dbl> <dbl> <chr>         
#> 1 S001     2024 frpm          0.340 0.167 arcsine       
#> 2 S002     2024 frpm          1.11  0.158 arcsine       
#> 3 S003     2024 frpm          0.785 0.177 arcsine
```

## If your data are counts

With
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md),
supply the number of students in each group and in every pair for B, all
from the same students. The function can estimate this matrix from
counts for two or three indicators. For four or more, use student
records to request `vjt = TRUE`. For C, supply the counts for all
categories, including zeros. They must sum to `n_jt` for each site and
year.

If a published table gives only separate totals, the covariance is
unknown. The matrix from
[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
then contains zeros that assume independence. Even equal denominators
can refer to different students. See [Estimating proportions from
published
aggregates](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md).

## Examine the uncertainty in more detail

- [Checking estimates and handling suppressed
  data](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
  for checks of the covariance matrices.
- [Using estimates and covariance matrices in further
  analyses](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md)
  for using estimates and joint covariance in another analysis.
- [Covariance for overlapping binary
  indicators](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md)
  for the calculation from joint counts and its relation to seemingly
  unrelated regressions, the `"sur"` in `vcov_method`.
- [Covariance for multinomial
  proportions](https://joonho112.github.io/sitemix/articles/m4-multinomial-simplex.md)
  for the formal derivation for categories.
