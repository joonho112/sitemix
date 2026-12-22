# Using estimates and covariance matrices in further analyses

Abstract

Two proportions at the same site come from the same students. Use their
covariance matrix to find the standard error of the difference. Then
prepare inverse-variance weights for one indicator, and save or share
the results.

At a simulated pre-kindergarten site, one of nine students was eligible
for free or reduced-price meals (FRPM) and two were enrolled in the
Supplemental Nutrition Assistance Program (SNAP). The proportion
eligible is 11.1 percentage points lower. How precisely do we know this
difference?

The answer depends on whether the same students were in both groups. We
use the student records for 2024 in `prek_sim`, which do not describe
actual children. After the difference we turn to the weights that a
meta-analysis of a single indicator would need. Fitting such a model
takes further assumptions about the sites, which we leave to the
analyst.

## What is the standard error of a difference?

We treat the students at a site as independent draws from the population
it serves. The two indicators for one student may be related, and the
covariance measures how. With `vjt = TRUE`,
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
stores a covariance matrix `V` for each site and year.

``` r

library(sitemix)
library(dplyr)

students <- prek_sim |>
  filter(year == 2024)

est <- sm_estimate(
  students,
  family = "multivariate",
  indicators = c("frpm", "snap"),
  vjt = TRUE
)

sm_plot_covariance(est, site_id = "S001")
```

![Covariance matrix for S001 in 2024. The variance of FRPM is 0.0110,
the variance of SNAP is 0.0192, and their covariance is
-0.00274.](a8-downstream-workflows_files/figure-html/covariance-1.png)

The covariance is negative. We can see why in the records.

``` r

students |>
  filter(site_id == "S001") |>
  count(frpm, snap)
#> # A tibble: 3 × 3
#>    frpm  snap     n
#>   <int> <int> <int>
#> 1     0     0     6
#> 2     0     1     2
#> 3     1     0     1
```

No student is in both groups. The covariance is therefore
\[0-(1/9)(2/9)\]/9=-2/729, or -0.00274 as in the figure. Write \hat p_F
and \hat p_S for the two proportions. The variance of their difference
is

\widehat{\operatorname{Var}}(\hat p_F-\hat p_S) =
V\_{F,F}+V\_{S,S}-2V\_{F,S} = \frac{8+14+4}{729}=\frac{26}{729}.

The SE is the square root, **18.9 percentage points**. Had we ignored
the covariance, we would have reported 17.4. With a difference of 11.1
and an SE of 18.9, these nine students tell us little about which
proportion is higher in the population they came from.

The two proportions describe the same nine students. SNAP enrollment
among the eligible students is a different question with a different
denominator.

### All 50 sites

Before we use 50 matrices, we look at what they describe.
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
gives one row for each matrix. It stops if a matrix disagrees with the
site, the year, the indicators or the SEs beside it. It cannot tell
whether the overlap in a matrix is the right one, so do not replace a
matrix by hand.

``` r

sm_diagnose(est, level = "vcov", verbose = FALSE) |>
  count(vcov_scale, vcov_method, v_valid, name = "matrices")
#> # A tibble: 1 × 4
#>   vcov_scale vcov_method v_valid matrices
#>   <chr>      <chr>       <lgl>      <int>
#> 1 raw        sur         TRUE          50
```

All 50 are valid and describe the proportions themselves (`"raw"`). They
use the number of students in both groups (`"sur"`). We therefore
subtract `theta_raw`. The other column of estimates, `theta_hat`, is on
the arcsine scale by default and does not go with these matrices.

We write the formula as a function of one matrix. It refuses a matrix on
another scale. It also refuses one from [published counts without the
overlap](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md),
where the package only assumes that the covariance is zero
(`"working_independence"`).

``` r

difference_se <- function(v) {
  if (v$vcov_scale != "raw" || v$vcov_method == "working_independence") {
    stop(
      "Supply an estimated covariance matrix of the proportions.",
      call. = FALSE
    )
  }
  v <- as.matrix(v)
  sqrt(max(0, v["frpm", "frpm"] + v["snap", "snap"] - 2 * v["frpm", "snap"]))
}

differences <- est |>
  summarise(
    difference = theta_raw[indicator == "frpm"] -
      theta_raw[indicator == "snap"],
    se = difference_se(V[[1]]),
    .by = c(site_id, year)
  ) |>
  mutate(difference = 100 * difference, se = 100 * se)

head(differences, 5)
#> # A tibble: 5 × 4
#>   site_id  year difference    se
#>   <chr>   <int>      <dbl> <dbl>
#> 1 S001     2024      -11.1  18.9
#> 2 S002     2024       10.0  17.0
#> 3 S003     2024       37.5  17.1
#> 4 S004     2024       14.3  13.8
#> 5 S005     2024       12.5  11.7
```

Both rows of a site hold the same matrix, so `V[[1]]` takes the first.
We ask for `"frpm"` and `"snap"` by name, and the order of the rows does
not matter. The call to [`max()`](https://rdrr.io/r/base/Extremes.html)
removes a tiny negative number that rounding can leave where the
variance is zero. The results are in percentage points.

The table is an ordinary data frame, and so we can draw it with ggplot2.

``` r

library(ggplot2)

ggplot(differences, aes(x = difference, y = reorder(site_id, difference))) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(
    aes(xmin = difference - se, xmax = difference + se),
    size = 0.2
  ) +
  labs(
    x = "FRPM minus SNAP (percentage points), with one SE on each side",
    y = NULL
  ) +
  theme_minimal(base_size = 9)
```

![Dot plot of the difference between FRPM and SNAP at 50 sites, sorted
from 50 percentage points at the top to -35 at the bottom, with bars of
one standard error on each side and a dashed line at zero. Forty
differences are positive, one is zero and nine are
negative.](a8-downstream-workflows_files/figure-html/difference-plot-1.png)

FRPM is higher at 40 sites. At 20 of the 50 the difference, in absolute
value, is smaller than its own SE.

At S001 the covariance made the SE larger. At 44 of the sites it makes
the SE smaller, because students who are eligible for meals are more
often enrolled in SNAP. At S005, for example, we would report an SE of
19.3 percentage points for two independent proportions. With the
covariance it is 11.7.

The formula needs no inverse of V. It works for a singular matrix from
mutually exclusive categories, and for a matrix of zeros after a census.
A model that inverts V has to deal with such cases separately.

## Weights for one indicator

A meta-analysis of FRPM needs one estimate and one SE for each site. We
use the arcsine scale, the default, and give each site the inverse of
its variance as a weight.

``` r

frpm <- sm_estimate(students, family = "binomial", indicator = "frpm")

inverse_variance <- function(se) {
  weight <- 1 / se^2
  if_else(is.finite(weight) & weight > 0, weight, NA)
}

frpm |>
  mutate(weight = inverse_variance(se)) |>
  select(site_id, year, n, theta_hat, se, weight) |>
  head(5)
#> # A tibble: 5 × 6
#>   site_id  year     n theta_hat    se weight
#>   <chr>   <int> <int>     <dbl> <dbl>  <dbl>
#> 1 S001     2024     9     0.340 0.167     36
#> 2 S002     2024    10     1.11  0.158     40
#> 3 S003     2024     8     0.785 0.177     32
#> 4 S004     2024    14     0.714 0.134     56
#> 5 S005     2024     8     1.21  0.177     32
```

On this scale the SE is 1/(2\sqrt n), and the weight is 4n. S001 has
nine students and a weight of 36. The weights belong to `theta_hat`. For
an analysis of the proportions themselves, use `theta_raw` and calculate
the weights from `se_raw`. Each site has one row here. With several
years it would have several, and the model would have to say how they
are related.

A small `n` sets a flag but does not remove the site. Whether S001 can
appear in a published table is a separate matter of reporting rules.

### When is there no weight?

Suppose the nine students at S001 were everyone in the population of
interest. Or suppose that the publisher reported nine students but
withheld the number eligible.

``` r

s001 <- students |>
  filter(site_id == "S001")

census <- sm_estimate(s001, family = "binomial", indicator = "frpm", fpc = 9L)

published <- tibble(
  site_id = "S001", year = 2024L, indicator = "frpm",
  c_jt = NA_integer_, n_jt = 9L
)
withheld <- sm_estimate_from_aggregates(published, family = "binomial")

bind_rows(
  sample = filter(frpm, site_id == "S001"),
  census = census,
  withheld = withheld,
  .id = "input"
) |>
  mutate(weight = inverse_variance(se)) |>
  select(input, n, theta_hat, se, weight)
#> # A tibble: 3 × 5
#>   input        n theta_hat     se weight
#>   <chr>    <int>     <dbl>  <dbl>  <dbl>
#> 1 sample       9     0.340  0.167     36
#> 2 census       9     0.340  0         NA
#> 3 withheld     9    NA     NA         NA
```

After a census the SE is zero, and the inverse of the variance would be
infinite. For the withheld count we have neither an estimate nor an SE.
Both rows get a missing weight. A count of zero would be a different
observation, with a weight. [A sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
can report the variance under the worst case, in `sensitivity_var`. That
number belongs to no estimate, and we should not turn it into a weight.

## Keep the original, share a table

The estimates object holds more than we see when we print it. Save it
before choosing rows or columns.

``` r

file <- tempfile(fileext = ".rds")
saveRDS(est, file)
identical(readRDS(file), est)
#> [1] TRUE
```

An RDS file keeps the matrices, the order of the indicators and the
sampling design. A CSV file does not, and a class label added later
cannot bring them back. If you have a file saved by version 0.3.1,
`attr(sm_diagnose(old, verbose = FALSE), "design_status")` may read
`"unverified"`. Estimate again from the original data before you smooth
the SEs or use
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md).

The extra information is also a reason not to send anyone part of an
estimates object, even a single row.

``` r

one_site <- frpm |>
  filter(site_id == "S001")

nrow(attr(one_site, "student_counts"))
#> [1] 50

report <- one_site |>
  as.data.frame() |>
  select(school = site_id, year, n, theta_raw, se_raw)

report
#>   school year n theta_raw    se_raw
#> 1   S001 2024 9 0.1111111 0.1047566
```

The single row still carries the student counts of all 50 sites.
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) leaves
them behind, and it lets us rename columns. The report still names a
site with nine students, so check it against the release rules that
apply.

To work with one indicator from `est`, drop the matrices first. A matrix
for two indicators has no meaning beside a single row.

``` r

est |>
  select(-V, -K) |>
  filter(indicator == "snap") |>
  nrow()
#> [1] 50
```

If you add sites later, combine the records and estimate again.

## What if the overlap was not published?

Suppose we knew only that one of nine students was eligible and two were
enrolled. Either no student or one student is in both groups. The SE of
the difference is 18.9 percentage points in the first case and 10.5 in
the second. The records told us which case applies. A publisher’s table
may not. [Variance smoothing and Fréchet sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
finds this range for every site with
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md).
It also states what the calculation assumes about the students and their
counts.

With more than two indicators, that function also returns full matrices
for sensitivity analysis. Repeat the analysis with each and report the
results separately. They do not bound a multivariate result, and their
average has no interpretation.

## Which columns go together?

| If you use | take | and check |
|:---|:---|:---|
| a proportion | `theta_raw` with `se_raw` | `flag_small_n` and your reporting rules |
| a transformed estimate | `theta_hat` with `se` | `estimate_scale` and `var_method` |
| two or more estimates from one site | `V`, for the scale in `vcov_scale` | `v_valid` and `estimate_vcov_scale_compatible` in [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md) |
| smoothed SEs | `se_smoothed` or `se_raw_smoothed` | `var_method_smoothed`, and `v_stale` in [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md) |

Smoothing changes no matrix. If you put smoothed variances on the
diagonal of `V`, the covariances no longer fit them.

## Where to go next

- [A complete analysis with simulated pre-kindergarten
  data](https://joonho112.github.io/sitemix/articles/a9-case-study-end-to-end.md)
  for an example of reporting.
- [Understanding returned estimates and
  uncertainty](https://joonho112.github.io/sitemix/articles/m8-output-contract.md)
  for all returned columns and the conditions they satisfy.
