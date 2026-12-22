# Covariance for multinomial proportions

Abstract

Explains the covariance of proportions in mutually exclusive, exhaustive
categories. Derives the simplex constraint and support rank, then
distinguishes the returned raw-scale matrix from scalar boundary
uncertainty and from a zero-variance census matrix.

## Category proportions that sum to one

A school reports six students in group `r` and four in group `s` among
ten students. Do these counts tell us enough to estimate the covariance
of the two proportions? The answer depends on how the school assigned
students to groups. The counts add to ten even if two students belong to
both groups and two belong to neither.

Suppose the school records one primary language for each student, using
the categories English, Spanish and Other. Each student contributes to
exactly one count, and the counts cover all the students. We now know
how many students appear in any two categories together. That number is
zero. The counts for this one categorical variable suffice to estimate
the covariance of its proportions (Lee & Hooper, 2026). In sitemix this
is Scenario C.

Use `sm_estimate(family = "multinomial", vjt = TRUE)` and name the
categorical column in `indicator`. The result has a row for each
category at each site in each year. All rows for the same site and year
share one covariance object in `V`. If you have counts, use
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
with the same family and `vjt = TRUE`. Supply `n_jt` and one
`c_jt_<category>` column per category. The counts must sum to `n_jt`,
and the categories must describe a mutually exclusive and exhaustive
division of those same students.

### Which categories appear?

Suppose site S reports six students in `r` and four in `s`. Site T
reports nine in `r` and one in `t`. From student records for S alone, we
obtain two rows. Include T in the same call and S has a third row, with
zero students in `t`. The estimated raw covariances for `r` and `s` at S
are unchanged. The extra zero matters if you request a logit or an
Agresti–Coull boundary correction with a matrix.

For student records, the package uses every category observed anywhere
in the call after removing rows with missing data. At least two
categories must occur across the sites and years taken together.
Character labels follow UTF-8 byte order. A factor retains the order of
its used levels and drops unused levels.

To keep the same categories across separate calls, supply counts and
include a column of zeros for a category known to be absent. An unknown
or suppressed count makes the table incomplete. Entering a zero would
claim the category was observed to be empty. The default order follows
the `c_jt_*` columns. To specify an order with `indicators`, list each
category exactly once.

## 1. The multinomial sampling model

Consider site j in year t. Suppose the n\_{jt} students are independent
draws from a population in which each student has the same probabilities
\pi\_{jt,1},\ldots,\pi\_{jt,K} of falling in the K categories. Write
\pi\_{jt} for the column vector of these probabilities and C\_{jt,k} for
the observed count in category k. Conditional on the sample size, the
counts follow

(C\_{jt,1}, \ldots, C\_{jt,K}) \mid n\_{jt}, \pi\_{jt} \\\sim\\
\mathrm{Multinomial}(n\_{jt}, \pi\_{jt}).

The probabilities are nonnegative and sum to one. The set of all such
vectors is the *simplex*. The sample proportions
\hat\pi\_{jt,k}=C\_{jt,k}/n\_{jt} also lie on this simplex. They are the
estimates returned in `theta_raw`. We use them to estimate the unknown
population probabilities.

## 2. From the probability model to an estimated covariance

For the moment, drop the site and year subscripts. Let Y\_{i,k} be one
if student i belongs to category k and zero otherwise. For two distinct
categories r and s, the product Y\_{i,r}Y\_{i,s} is always zero. Thus

\operatorname{Cov}(Y\_{i,r},Y\_{i,s}) = E(Y\_{i,r}Y\_{i,s}) -
E(Y\_{i,r})E(Y\_{i,s}) = -\pi_r\pi_s.

For a single category the variance is \pi_k(1-\pi_k). Each proportion
averages n indicators. Independence across students leaves only the n
terms for which the two indicators refer to the same student. Summing
these terms gives the multinomial count covariances (Agresti, 2013,
Section 1.2.2, equation (1.3), p. 6). To obtain the covariance of the
proportions, divide by n^2.

\boxed{ \operatorname{Cov}(\hat\pi\_{jt})=\Sigma\_{jt} \\=\\
\frac{1}{n\_{jt}}\bigl(\mathrm{diag}(\pi\_{jt}) -
\pi\_{jt}\pi\_{jt}^{\top}\bigr). } \tag{M4.1}

The covariance of two distinct proportions is negative if both
population probabilities are positive. If either probability is zero,
the covariance is zero. An observed count of zero alone cannot establish
that a population probability is zero.

To estimate M4.1, replace \pi with \hat\pi and write
M=\mathrm{diag}(\hat\pi)-\hat\pi\hat\pi^\top. The default estimate is
M/n. For the binary indicators of these categories the centered
cross-product matrix Q in [Covariance for overlapping binary
indicators](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md)
equals n M. Dividing Q by n-1 estimates the covariance of a single
student’s indicator vector without bias under independent sampling.
Dividing once more by n gives M/(n-1) for the sample proportions. Use
`bias_correction = "binomial_bc"` for this estimate when n\>1.

## 3. Sampling from a fixed population

Now suppose the school has a fixed roster of N students and we select n
of them by simple random sampling without replacement. Our target is the
vector of proportions among the N students on that roster. Supply the
population size as `fpc = N`, with N\ge n. The usual finite-population
correction for the variance of a sample proportion (Cochran, 1977, pp.
51–52) is

q=\begin{cases} 0, & N=n,\\ (N-n)/(N-1), & N\>n. \end{cases}

The same factor applies to the covariances of the proportions. For the
default plug-in estimate, multiply M/n by q. For
`bias_correction = "binomial_bc"`, multiply the sample covariance of the
indicator vectors by (1-n/N)/n. Substituting Q=n M gives

\widehat V\_{\mathrm{plugin}}=qM/n,\qquad \widehat V\_{\mathrm{design}}=
\begin{cases} 0\_{K\times K}, & N=n,\\ (N-n)M/\[N(n-1)\], & N\>n\text{
and }n\>1. \end{cases} \tag{M4.2}

For example, sampling ten students from twenty gives q=10/19. The
corrected estimate uses 1-10/20=1/2 on M/9. The covariance object
records the conventional q in `fpc_variance_multiplier` and the
multiplier it actually used in `variance_multiplier_applied`. Neither
choice changes `n_eff`.

Observing the entire roster removes sampling uncertainty for this
target, including when n=N=1. Outside a census the corrected matrix
requires n\>1. See [Sampling uncertainty in site-level
proportions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md)
for the choice of population, [Binomial standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
for the scalar multipliers and [Covariance for overlapping binary
indicators](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md)
for its extension to a vector of indicators.

## 4. Why the matrix is singular

Across repeated samples, the sum of the category proportions is always
one. Its covariance with any one proportion is therefore zero. Writing
\mathbf{1} for a vector of ones, we have M\mathbf{1}=0. This explains
why the rows sum to zero even when every category appears. A category
with zero observations also contributes an entire row and column of
zeros to M.

How much does each empty category reduce the rank? Let S count the
categories with positive counts. For any vector of coefficients a, put
\bar a=\sum_k\hat\pi_k a_k. Then

a^\top M a=\sum_k\hat\pi_k(a_k-\bar a)^2.

This weighted variance is nonnegative, so M is positive semidefinite. It
is zero precisely when all S categories present in the sample receive
the same coefficient. Each of the K-S absent categories can have any
coefficient. The null space thus has dimension 1+(K-S) and the rank is
S-1. When all categories appear the rank is K-1. When only one appears
it is zero.

A positive multiplier in M4.2 preserves this rank and the zero row sums.
At a census, however, the multiplier is zero and the sampling covariance
matrix has rank zero. In both cases `positive_support` records S and
`matrix_rank` records S-1. Thus at a census the recorded rank exceeds
the numerical rank if at least two categories have positive counts. With
just one such category both ranks are zero. Check `sampling_design` and
`sampling_fraction` to identify a census. For overlapping indicators in
Scenario B, `matrix_rank` instead gives the numerical rank of the
returned matrix.

The constructor checks positive semidefiniteness, zero row sums and the
relation between the two recorded fields. Scenario C uses no matrix
repair (`psd_repair = "none"`). Singularity poses no problem for a
contrast such as \hat\pi_r-\hat\pi_s. Its estimated variance is
a^\top\widehat V a with coefficients 1 and -1 for those categories and
zero elsewhere. This calculation needs no matrix inverse.

## 5. Matrix scale and category-specific standard errors

For a contrast of proportions, read the rows and columns of
`as.matrix(est$V[[i]])` in the order given by
`est$V[[i]]$indicator_order`. In Scenario C the object records
`vcov_method = "multinomial"` and `vcov_scale = "raw"`. The matrix
describes the proportions in `theta_raw`. The reported estimates
`theta_hat` and their standard errors `se` are on the scale named by
`estimate_scale`, by default the arcsine square-root scale (Lee, 2026).

For a category with 0\<C_k\<n, the corresponding diagonal entry equals
`se_raw^2`. Why can they differ for an empty category? Consider the two
calculations a researcher might make for that category.

- **Its share taken alone.** We can count each student as belonging to
  the category or to its complement. At C_k=0 or C_k=n, the default
  Wilson calculation can give a positive `se_raw`. We have observed only
  one of the two outcomes in this sample.
- **Its share as part of the composition.** The plug-in covariance has a
  zero row and column at either boundary. Replacing just that diagonal
  with a positive variance would imply that the sum of the proportions
  varies across samples.

Without a boundary substitute the covariance object records
`diag_contract = "row_se_raw_squared"`. For a Wilson boundary SE it
records `"row_se_raw_squared_except_boundary_surrogates"` and
`matrix_boundary_rule = "simplex_preserve"`. If you want an
Agresti–Coull boundary SE when a category is empty or contains all
students, request separate estimates with `vjt = FALSE`. A logit is
undefined at either boundary.

With `binomial_bc`, the matrix uses the same `variance_rule` and applied
multiplier for every category. The separate calculation for a boundary
proportion can still use the plug-in rule or the Wilson substitute.
Under finite-population sampling, the Wilson variance uses q, even when
the matrix uses 1-n/N. The package allows the rules to differ only where
the entire matrix row and column are zero. At a census the Wilson SE
also falls to zero.

## 6. An example with simulated categories

We add a simulated primary language to each student record in
`prek_sim`, then select 2024. The panel contains 50 simulated
pre-kindergarten sites. The three language probabilities below are
choices for this illustration. We set the seed before assigning
languages so the example can be repeated. Here is the matrix for S001
and its row sums.

``` r

library(sitemix)
library(dplyr)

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

est <- languages |>
  sm_estimate(
    family = "multinomial", indicator = "primary_language", vjt = TRUE
  )

est |>
  filter(site_id == "S001") |>
  select(site_id, indicator, n, theta_raw)
#> # A tibble: 3 × 4
#>   site_id indicator     n theta_raw
#>   <chr>   <chr>     <int>     <dbl>
#> 1 S001    english       9     0.778
#> 2 S001    other         9     0    
#> 3 S001    spanish       9     0.222

s001_matrix <- as.matrix(est$V[[1]])
s001_matrix
#>             english other     spanish
#> english  0.01920439     0 -0.01920439
#> other    0.00000000     0  0.00000000
#> spanish -0.01920439     0  0.01920439
rowSums(s001_matrix)
#> english   other spanish 
#>       0       0       0
```

At S001 the nine simulated records include seven labeled `english`, none
labeled `other` and two labeled `spanish`. The matrix follows this
alphabetical order even though `other` came last in the call to
[`sample()`](https://rdrr.io/r/base/sample.html). Its second row and
column are zero. The two proportions that vary have equal estimated
variances and a covariance of the same magnitude with the opposite sign.
One more student in one of the two groups means one fewer in the other,
and so each row sums to zero.

### A zero-count category and a census

Return to the ten students. We can hold the counts of `r`, `s` and `t`
at six, four and zero and change one fact about how students were
counted.

- In [Scenario
  B](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md),
  two students have both `r` and `s`. The estimated covariance of the
  proportions is (2/10-0.6\times0.4)/10=-0.004.
- Here each student contributes to exactly one category. The joint count
  is necessarily zero, giving (0-0.6\times0.4)/10=-0.024. Both diagonal
  entries for `r` and `s` are 0.024. For their difference the estimated
  variance is 0.024+0.024-2(-0.024)=0.096.

Both examples use the default plug-in calculation without a
finite-population correction. For the empty category `t`, the raw Wilson
SE is about 0.07080. In B its square enters the diagonal for the
constant indicator. In C the diagonal stays zero.

``` r

counts <- tibble(
  site_id = "S", year = 2024, n_jt = 10,
  c_jt_r = 6, c_jt_s = 4, c_jt_t = 0
)

sampled <- counts |>
  sm_estimate_from_counts(
    family = "multinomial", indicators = c("r", "s", "t"), vjt = TRUE
  )
sm_plot_covariance(sampled)
```

![Covariance matrix for r, s and t as categories. The variances of r and
s are 0.024, their covariance is -0.024, and the row and column of t are
zero.](m4-multinomial-simplex_files/figure-html/empty-category-1.png)

The covariance of `r` and `s` is as large in magnitude as their
variances, which means a correlation of -1. The zeros for `t` follow
from the count of zero.

What changes if our target is just the ten students whose records we
have? We declare a census with `fpc = 10` and compare the two matrices.

``` r

census <- counts |>
  sm_estimate_from_counts(
    family = "multinomial", indicators = c("r", "s", "t"),
    fpc = 10, vjt = TRUE
  )

bind_rows("sample" = sampled, "census" = census, .id = "design") |>
  filter(indicator == "t") |>
  mutate(
    categories_present = V[[1]]$positive_support,
    recorded_rank = V[[1]]$matrix_rank,
    actual_rank = qr(as.matrix(V[[1]]))$rank,
    .by = design
  ) |>
  select(design, categories_present, recorded_rank, actual_rank, se_raw)
#> # A tibble: 2 × 5
#>   design categories_present recorded_rank actual_rank se_raw
#>   <chr>               <int>         <int>       <int>  <dbl>
#> 1 sample                  2             1           1 0.0708
#> 2 census                  2             1           0 0
```

The same two categories appear under either sampling assumption, so
`recorded_rank` is 1 in both rows. If the ten students are independent
draws, the matrix has rank 1 and the separate SE for `t` is 0.0708. If
they are the entire target population, the same proportions have no
sampling variance. The matrix is zero, with rank 0, and so is the SE for
`t`.

### A corrected matrix and a boundary SE

Finally suppose the ten students are a simple random sample drawn
without replacement from a roster of twenty. We keep the same counts and
request `bias_correction = "binomial_bc"`. Equation M4.2 gives
(1-10/20)M/9. The estimated covariance between the first two proportions
is now -0.6\times0.4/(2\times9), about -0.01333. The matrix uses a
multiplier of 1/2 throughout. For `t` the separate Wilson variance uses
q=10/19, giving a raw SE of about 0.07080\sqrt{10/19}\approx 0.05136.

``` r

half_sampled <- counts |>
  sm_estimate_from_counts(
    family = "multinomial", indicators = c("r", "s", "t"),
    fpc = 20, bias_correction = "binomial_bc", vjt = TRUE
  )

half_sampled |>
  mutate(
    raw_variance = se_raw^2,
    matrix_diagonal = diag(as.matrix(V[[1]]))
  ) |>
  select(indicator, raw_variance, matrix_diagonal, variance_multiplier_applied)
#> # A tibble: 3 × 4
#>   indicator raw_variance matrix_diagonal variance_multiplier_applied
#>   <chr>            <dbl>           <dbl>                       <dbl>
#> 1 r              0.0133           0.0133                       0.5  
#> 2 s              0.0133           0.0133                       0.5  
#> 3 t              0.00264          0                            0.526
```

For `r` and `s`, `raw_variance` and `matrix_diagonal` agree. For `t`
they are about 0.00264 and zero. Adding 0.00264 to that diagonal would
give the sum of the three shares an estimated variance of 0.00264. We
know the sum is one for every sample.

## 7. Where to go next

If the school supplies only the two totals and says nothing about
overlap, we cannot choose between the two covariances above. [Sampling
uncertainty from published
aggregates](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md)
explains the working independence assumption used in D1. Its
off-diagonal zero represents an assumption about covariance. In Scenario
C the categories imply a *joint count* of zero. The resulting estimated
covariance here is negative.

With joint counts, see [Covariance for overlapping binary
indicators](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md).
For an analysis using both types of data, see [Analyzing overlapping
indicators and mutually exclusive
categories](https://joonho112.github.io/sitemix/articles/a4-multivariate-multinomial.md).

## References

Agresti, A. (2013). *Categorical data analysis* (3rd ed.). Wiley.

Cochran, W. G. (1977). *Sampling techniques* (3rd ed.). John Wiley &
Sons.

Lee, J. (2026). *sitemix: Proportions and sampling uncertainty for sites
and groups* (Version 1.0.0). <https://joonho112.github.io/sitemix/>

Lee, J., & Hooper, A. (2026). sitemix: An R package for site- and
group-level proportions and uncertainty from individual records and
aggregate counts. *SoftwareX*, *36*, 103131.
<https://doi.org/10.1016/j.softx.2026.103131>
