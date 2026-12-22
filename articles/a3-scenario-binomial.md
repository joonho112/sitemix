# Estimating proportions for a binary indicator

Abstract

At a site with no observed TANF enrollment, three choices give three
different standard errors. We compare those calculations, then ask how
the answer changes if we observe every student on the roster.

In 2021 none of the eight students at site S001 was enrolled in
Temporary Assistance for Needy Families (TANF). How precisely have we
estimated the enrollment rate? If these eight students are a sample,
others at the site could be enrolled. If the eight are the entire group
we want to describe, we already know the rate.

We will use this distinction to interpret the standard errors (SEs) that
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
returns. The examples use `prek_sim`, a panel of 50 simulated
pre-kindergarten sites. The records describe no actual students or
programs. For a first introduction to the returned columns, see [Getting
started with site-level
proportions](https://joonho112.github.io/sitemix/articles/a1-getting-started.md).

``` r

library(sitemix)
library(dplyr)

students_2021 <- prek_sim |>
  filter(year == 2021)

students_2024 <- prek_sim |>
  filter(year == 2024)
```

## What if no student has the outcome?

To estimate a proportion for each site, set `family = "binomial"` and
name the column in `indicator`. The usual formula for the SE of a
proportion is \sqrt{\hat p(1-\hat p)/n}. We first ask for this formula
at every site with `boundary_method = "none"`. The argument
`vst = "none"` keeps the estimates on the proportion scale.

``` r

plug_in <- sm_estimate(
  students_2021,
  family = "binomial",
  indicator = "tanf",
  vst = "none",
  boundary_method = "none"
)

sm_plot_se(plug_in, label_sites = c("S001", "S005"))
```

![Scatterplot of standard errors against the number of students for TANF
in 2021. The sites with an estimate of 0% are open symbols and lie on a
standard error of zero, whether they have 7 or 89 students. S001 with 8
students is one of them. S005 with 11 students has a standard error of
8.7 percentage
points.](a3-scenario-binomial_files/figure-html/plug-in-1.png)

No student was enrolled at 31 of the 50 sites, and all 31 have an SE of
zero. This follows from putting \hat p = 0 into the formula. It says
that we are as certain about S001, with eight students, as about a site
with 89. The label “S001 (+1)” means that one more site has eight
students and an SE of zero.

By default,
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
replaces the SE at these sites (`boundary_method = "wilson_floor"`). It
takes the Wilson score interval and divides half its width by the
corresponding normal quantile (Wilson, 1927).

``` r

wilson <- sm_estimate(
  students_2021,
  family = "binomial",
  indicator = "tanf",
  vst = "none"
)

sm_plot_se(wilson, label_sites = c("S001", "S005"))
```

![The same scatterplot with the default boundary method. The open
symbols, for sites with an estimate of 0%, now follow a curve that falls
from 9.0 percentage points at 7 students to 1.1 at 89 students. S001 is
at 8.3 and S005 is still at
8.7.](a3-scenario-binomial_files/figure-html/wilson-1.png)

The SE at S001 is now 8.3 percentage points, and the open symbols follow
a curve. With fewer students, an observed rate of zero tells us less.
The sites with at least one enrolled student have not moved.

A second alternative, `"agresti_coull"`, uses an adjusted binomial SE
based on the construction discussed by Agresti & Coull (1998). We put
the three calculations side by side for S001, with no enrolled student,
and S005, with one.

``` r

agresti <- sm_estimate(
  students_2021,
  family = "binomial",
  indicator = "tanf",
  vst = "none",
  boundary_method = "agresti_coull"
)

bind_rows(
  none = plug_in,
  wilson_floor = wilson,
  agresti_coull = agresti,
  .id = "boundary_method"
) |>
  filter(site_id %in% c("S001", "S005")) |>
  arrange(site_id) |>
  select(site_id, n, theta_raw, boundary_method, se_raw)
#> # A tibble: 6 × 5
#>   site_id     n theta_raw boundary_method se_raw
#>   <chr>   <int>     <dbl> <chr>            <dbl>
#> 1 S001        8    0      none            0     
#> 2 S001        8    0      wilson_floor    0.0828
#> 3 S001        8    0      agresti_coull   0.107 
#> 4 S005       11    0.0909 none            0.0867
#> 5 S005       11    0.0909 wilson_floor    0.0867
#> 6 S005       11    0.0909 agresti_coull   0.0867
```

At S001 the estimate is zero in each row, and the SE is 0, 0.083 or
0.107. At S005 the observed rate is 1/11, and all three calls give
0.087. The package uses the substitutes only at zero and one. The column
`var_method` in each result records which rows received one. Neither
substitute guarantees the coverage of an interval in such a small
sample.

## Which estimate and standard error go together?

In 2024 one of nine students at S001 was eligible for free or
reduced-price meals (FRPM). How would we use these data in an analysis
of log odds? We keep the same students and vary only `vst`, which sets
the scale of `theta_hat` and `se`.

``` r

estimate_on <- function(scale) {
  sm_estimate(
    students_2024, family = "binomial", indicator = "frpm", vst = scale
  )
}
raw <- estimate_on("none")
arcsine <- estimate_on("arcsine")
logit <- estimate_on("logit")

bind_rows(none = raw, arcsine = arcsine, logit = logit, .id = "vst") |>
  filter(site_id == "S001") |>
  select(vst, n, theta_raw, se_raw, theta_hat, se)
#> # A tibble: 3 × 6
#>   vst         n theta_raw se_raw theta_hat    se
#>   <chr>   <int>     <dbl>  <dbl>     <dbl> <dbl>
#> 1 none        9     0.111  0.105     0.111 0.105
#> 2 arcsine     9     0.111  0.105     0.340 0.167
#> 3 logit       9     0.111  0.105    -2.08  1.06
```

The columns `theta_raw` and `se_raw` do not change. For a percentage,
multiply both by 100. The columns `theta_hat` and `se` belong together
too, and `estimate_scale` names their scale. The last row gives the log
odds, \log(1/8)=-2.079, with an SE of 1.061. A logit requires a
proportion strictly between zero and one. Even one site at either
endpoint would cause the logit call to stop.

The middle row is the default, `asin(sqrt(theta_raw))`. On this scale
the estimate is 0.340 and its SE is 0.167. Why use the arcsine square
root? Under independent binomial sampling its first-order SE,
`1 / (2 * sqrt(n))`, depends only on the denominator. A plot shows what
this means.

``` r

sm_plot_se(arcsine, scale = "estimate_scale")
```

![Scatterplot of standard errors on the arcsine scale against the number
of students for FRPM in 2024. All points lie on one falling curve, from
0.18 at 8 students to 0.05 at 103
students.](a3-scenario-binomial_files/figure-html/arcsine-se-1.png)

All 50 sites lie on one curve. The approximation can differ from the
exact standard deviation of the transformed proportion. At zero and one
the argument for it does not apply, but `se` keeps this value. Only
`se_raw` then shows the choice of `boundary_method`. See [Binomial
standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
for the calculation and for the bias and Anscombe corrections, which we
have not used here.

## Flag small denominators

Should we include S001 in a published table? In either year its
denominator falls below both default thresholds. The first flag,
`flag_small_n`, is set when `n < min_n` (default 10). The second,
`flag_below_accountability`, is set when `n < accountability_n` (default
30). Neither changes the estimates or their SEs. The colors in the
figures above show both flags.

For illustration, suppose a study releases rates only for sites with at
least 50 students. We apply that rule to the 2024 meal eligibility data.

``` r

strict <- sm_estimate(
  students_2024,
  family = "binomial",
  indicator = "frpm",
  accountability_n = 50L
)

strict |>
  count(flag_below_accountability)
#> # A tibble: 2 × 2
#>   flag_below_accountability     n
#>   <lgl>                     <int>
#> 1 FALSE                         7
#> 2 TRUE                         43
```

Only seven sites meet this threshold. The other 43 have a flag, and
their estimates are still in the result. Before releasing a table, apply
the study’s reporting rules. Whether the SE approximation is adequate
for a particular analysis is a separate question.

## What if we observed the whole roster?

So far we have treated the students as a sample from a large population.
If we drew a simple random sample without replacement from a roster of
known size `N`, supply that size in `fpc`. Each roster must have at
least as many students as the sample. If the sizes vary, give one value
per input row, repeating the same size within each site and year.

Suppose we observe zero cases among ten students. At one site they are a
sample from a roster of 20. At the other they are the whole roster.

``` r

rosters <- tibble(
  site_id = c("sample", "census"),
  year = 2024L,
  n_jt = 10L,
  c_jt_case = 0L,
  roster_size = c(20L, 10L)
)

finite <- sm_estimate_from_counts(
  rosters,
  family = "binomial",
  indicator = "case",
  vst = "none",
  fpc = rosters$roster_size
)

finite |>
  select(site_id, n, population_size, theta_raw, se_raw)
#> # A tibble: 2 × 5
#>   site_id     n population_size theta_raw se_raw
#>   <chr>   <int>           <dbl>     <dbl>  <dbl>
#> 1 census     10              10         0 0     
#> 2 sample     10              20         0 0.0514
```

Both estimates are zero. At the sampled site, we observed half the
roster, which reduces the Wilson variance by the factor (20-10)/(20-1).
The SE is 0.051. At the census site we know the rate for this roster,
and the sampling SE is zero. This is the zero that would be right for
the eight students at S001 if we wanted to describe only them. A census
can still be affected by measurement error.

With `anscombe = TRUE` on the arcsine scale, the reported point uses
`(C + 3/8) / (n + 3/4)` inside the transformation even at a census. A
zero sampling SE around that shifted point does not give an interval for
the unshifted proportion. Use `theta_raw` to report the census
proportion. [Using estimates and covariance matrices in further
analyses](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md)
discusses rows with an SE of zero.

## Continue with counts or several indicators

If you have counts in place of student records,
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
gives the same estimates and SEs for the same students. [Choosing an
input
format](https://joonho112.github.io/sitemix/articles/a2-input-formats.md)
compares the two.

For several indicators at each site, continue to [Analyzing overlapping
indicators and mutually exclusive
categories](https://joonho112.github.io/sitemix/articles/a4-multivariate-multinomial.md).
[Checking estimates and handling suppressed
data](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
explains how to inspect flagged rows, and [Binomial standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
gives the sampling assumptions and calculations used here.

## References

Agresti, A., & Coull, B. A. (1998). Approximate is better than “exact”
for interval estimation of binomial proportions. *The American
Statistician*, *52*(2), 119–126.
<https://doi.org/10.1080/00031305.1998.10480550>

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, *22*(158), 209–212.
<https://doi.org/10.1080/01621459.1927.10502953>
