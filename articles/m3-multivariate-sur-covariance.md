# Covariance for overlapping binary indicators

Abstract

Six of ten students meet one criterion and four meet another. How
precisely can we estimate the difference between the two proportions? We
show why the answer depends on how many students meet both criteria,
derive the covariance under two sampling designs, and check the
calculations against student records and counts.

## Joint uncertainty for binary proportions

Suppose six of ten students at a site are eligible for free or
reduced-price meals and four are enrolled in SNAP. The difference is 20
percentage points. What is its standard error?

Consider two possibilities. If two students meet both criteria, two
others meet neither. If no one meets both, every student meets exactly
one. The two proportions are the same in either case. Yet in the second
case, knowing a student’s eligibility tells us exactly how that student
is classified on the other indicator in this sample.

We will see that under independent sampling the estimated standard error
of the difference is 23.7 percentage points in the first case and 31.0
in the second. To understand why, we need the covariance of the two
sample proportions.

## 1. The observations and assumptions

Consider the n=n\_{jt} students observed at site j in year t. Let
X\_{i,k} equal one if student i meets criterion k and zero otherwise.
For example, X\_{i,1} might record meal eligibility and X\_{i,2}
enrollment in SNAP. We can also include enrollment in WIC or TANF. For K
indicators, write y_i=(X\_{i,1},\ldots,X\_{i,K})^\top.

We first assume the n student vectors are independent and identically
distributed. The outcomes for a given student may be dependent. Later we
consider a simple random sample drawn without replacement.

We need both the number of students meeting each criterion and the
number meeting each pair of criteria. All counts must describe the same
students. Two published totals can have equal denominators even when
they refer to different students. If only marginal counts are available,
see [Sampling uncertainty from published
aggregates](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md).

## 2. Covariance of the sample proportions

Within a site and year, let \pi_k be the probability that a student
meets criterion k and \pi\_{kk'} the probability that the student meets
both k and k'. Denote the corresponding counts by C_k and C\_{kk'}. The
sample proportions are \hat\pi_k=C_k/n and \hat\pi\_{kk'}=C\_{kk'}/n.

The product X\_{i,k}X\_{i,k'} is one precisely when the student meets
both criteria. Its expectation is \pi\_{kk'}. Thus the covariance
between the two indicators for one student is \pi\_{kk'}-\pi_k\pi\_{k'}.
For the sample proportions, we sum over all pairs of students and divide
by n^2. Independence across students leaves only the n terms for which
i=i',

\begin{aligned} \operatorname{Cov}(\hat\pi_k,\hat\pi\_{k'})
&=\frac{1}{n^2}\sum\_{i=1}^n\sum\_{i'=1}^n
\operatorname{Cov}(X\_{i,k},X\_{i',k'})\\
&=\frac{\pi\_{kk'}-\pi_k\pi\_{k'}}{n}. \end{aligned} \tag{M3.1}

The covariance is positive when the joint probability exceeds the
product of the two marginal probabilities and negative when it falls
below that product. Overlap alone does not establish the sign. For
example, \pi_k=\pi\_{k'}=1/2 and \pi\_{kk'}=1/4 give zero covariance.
Taking k=k' recovers the binomial variance \pi_k(1-\pi_k)/n.

For the difference in the opening example, subtract twice the covariance
from the sum of the variances,

\operatorname{Var}(\hat\pi_1-\hat\pi_2)=
\operatorname{Var}(\hat\pi_1)+\operatorname{Var}(\hat\pi_2)-
2\operatorname{Cov}(\hat\pi_1,\hat\pi_2).

At fixed marginal probabilities, more overlap increases the covariance
and reduces the variance of the difference.

## 3. Estimating the matrix and its relation to SUR

Substitute the observed proportions in (M3.1). For our ten students the
two estimated variances are both 0.6(0.4)/10=0.024. With two students in
both groups the estimated covariance is (0.2-0.6\times0.4)/10=-0.004.
With no overlap it is (0-0.6\times0.4)/10=-0.024. The variance of the
difference is then 0.024+0.024-2(-0.004)=0.056 with two students in both
groups and 0.024+0.024-2(-0.024)=0.096 with none. With six and four
students in the two groups, the overlap can be any whole number from
zero to four. We repeat the calculation for each.

``` r

library(sitemix)
library(dplyr)
library(ggplot2)

overlap <- tibble(both = 0:4) |>
  mutate(
    covariance = (both / 10 - 0.6 * 0.4) / 10,
    se_difference = 100 * sqrt(0.024 + 0.024 - 2 * covariance)
  )
overlap
#> # A tibble: 5 × 3
#>    both covariance se_difference
#>   <int>      <dbl>         <dbl>
#> 1     0     -0.024          31.0
#> 2     1     -0.014          27.6
#> 3     2     -0.004          23.7
#> 4     3      0.006          19.0
#> 5     4      0.016          12.6

ggplot(overlap, aes(x = both, y = se_difference)) +
  geom_hline(yintercept = 100 * sqrt(0.024 + 0.024), linetype = "dashed") +
  geom_point(size = 3, colour = "#0072B2") +
  geom_text(aes(label = sprintf("%.1f", se_difference)), nudge_x = 0.2) +
  expand_limits(y = 0) +
  labs(
    x = "Students in both groups",
    y = "SE of the difference\n(percentage points)"
  ) +
  theme_minimal()
```

![Standard error of the difference against the number of students in
both groups. It falls from 31.0 points with no overlap to 27.6, 23.7,
19.0 and 12.6 points with four. A dashed line at 21.9 marks a covariance
of
zero.](m3-multivariate-sur-covariance_files/figure-html/overlap-1.png)

The two proportions stay at 60% and 40% throughout, yet the SE of their
difference falls from 31.0 to 12.6 percentage points. The dashed line,
at 21.9, is the answer we would get by treating the two proportions as
uncorrelated. It is too small if the overlap is zero, one or two
students and too large if it is three or four.

These are plug-in estimates under the independent sampling model. A zero
joint count in a sample of ten need not imply that the two events are
mutually exclusive in the population.

For all K indicators together, let \bar y be the vector of sample
proportions and Q the sum of centered cross-products,

Q=\sum\_{i=1}^{n}(y_i-\bar y)(y_i-\bar y)^\top.

Let \widehat V denote the estimated covariance matrix of \bar y. Before
adjustments for sampling without replacement or constant indicators, the
default in `sitemix` is

\widehat V\_{\mathrm{plugin},kk'}
=\frac{\hat\pi\_{kk'}-\hat\pi_k\hat\pi\_{k'}}{n}, \qquad \widehat
V\_{\mathrm{plugin}}=\frac{Q}{n^2}.

The first division by n estimates the covariance matrix for one student.
The second gives the covariance matrix for the sample means. Since we
center the observations at their sample means, the expectation of this
matrix is (n-1)/n times the covariance matrix in (M3.1).

For n\>1 we can use Q/(n-1) to estimate the individual covariance matrix
without bias. Dividing by n gives \widehat V\_{\mathrm{bc}}=Q/\[n(n-1)\]
for the sample means. Set `bias_correction = "binomial_bc"` to use this
calculation.

Why does the output say `vcov_method = "sur"`? In seemingly unrelated
regressions (SUR), disturbances in different equations may be correlated
for the same observational unit. Zellner used generalized least squares
to estimate the equations jointly (Zellner, 1962, pp. 349–350). Here we
can write one equation per indicator, each with an intercept alone. The
estimated intercepts are the sample proportions and the residuals for
student i are y_i-\bar y. This explains the connection to SUR.

With the same students and only an intercept in each equation, a
within-student covariance matrix with an inverse gives the same
intercepts under generalized and ordinary least squares. Multiplying the
joint normal equations by that covariance matrix leaves the mean
residual in each equation equal to zero. The package computes the
covariance directly from the counts, so it can also handle a singular
matrix. The choice between n and n-1 for the residual covariance is
specific to the estimators above. In a general SUR model the regressors
can differ across equations.

## 4. Sampling without replacement

Suppose instead that we want to describe a fixed roster of N students at
a given site in a given year. We select the same n students for all
indicators by simple random sampling without replacement. Supply the
size of that roster in `fpc = N`, with N\ge n.

For one binary indicator the count has a hypergeometric distribution.
The variance of its sample proportion equals the binomial variance
evaluated at the population proportion times

q=\begin{cases} 0, & N=n,\\ (N-n)/(N-1), & N\>n. \end{cases}

See Cochran (1977, pp. 51–52) and the Details section of [R’s
hypergeometric
documentation](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/Hypergeometric.html).
To see why the same factor applies to covariances, let \Sigma_N denote
the covariance of the indicator vector for one student drawn uniformly
from the roster, with denominator N. For N\>1, knowing the first draw
removes that student’s vector from the total available for the second.
The covariance between two distinct draws is therefore -\Sigma_N/(N-1).
In the covariance of the sample means we have n terms for the same draw
and n(n-1) for distinct draws. Dividing their sum by n^2 gives
q\Sigma_N/n.

To estimate this quantity, we can substitute Q/n for \Sigma_N.
Alternatively, Q/(n-1) estimates the finite population covariance
defined with denominator N-1, which is N\Sigma_N/(N-1). Changing the
denominator changes the finite population correction. Before any
adjustment for constant indicators, the two estimates are

\widehat V\_{\mathrm{plugin}}=qQ/n^2,\qquad \widehat
V\_{\mathrm{design}}= \begin{cases} 0\_{K\times K}, & N=n,\\
(N-n)Q/\[Nn(n-1)\], & N\>n\text{ and }n\>1. \end{cases} \tag{M3.2}

The first uses q times the uncorrected plug-in estimate. The second uses
1-n/N times Q/\[n(n-1)\]. For n\>1 this second estimate is unbiased
under the sampling design. It is the calculation selected by
`bias_correction = "binomial_bc"`. For the choice of population, see
[Sampling uncertainty in site-level
proportions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md).
For the two scalar multipliers, see [Binomial standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md).

Each factor multiplies the entire empirical matrix. A positive factor
leaves correlations unchanged wherever both variances are positive. At a
census (N=n), the sampling variances, covariances and standard errors
are zero and correlations are undefined. The census rule includes N=n=1.
Otherwise, the corrected matrix requires n\>1.

A constant indicator has zero empirical variance and zero covariance
with every other indicator. By default,
`boundary_method = "wilson_floor"` replaces its diagonal entry with the
square of a Wilson-based standard error. With a finite population
correction that variance is multiplied by q even when `binomial_bc`
applies to the interior entries. It too vanishes at a census. All
cross-covariances for the constant indicator remain zero. The second
estimator in (M3.2) is unbiased under the sampling design before this
change. After the substitution, that property need no longer hold. Use
`boundary_method = "none"` to keep the empirical zero or `vjt = FALSE`
for Agresti–Coull uncertainty when a constant indicator is present.

## 5. Joint information and feasible matrices

The calculation for overlapping binary indicators is called Scenario B
in `sitemix`. With student records, request at least two indicators and
set `family = "multivariate"`. Each student contributes one row. By
default, `na_action = "drop_rows"` excludes a student from all the
proportions in the call if any requested indicator is missing. Thus
adding a third indicator can change the first two estimates. The
original and complete counts for each site and year are in
`attr(sm_diagnose(est, verbose = FALSE), "student_counts")`.

With counts, the question is whether a single set of student records
could have produced all the reported totals. For two indicators, the
overlap cannot exceed the smaller group. It must also be large enough
that the number in either group is at most n. Thus

\max(0,C_k+C\_{k'}-n)\le C\_{kk'}\le\min(C_k,C\_{k'}).

For six and four out of ten, any integer from zero through four is
possible. The two counts we considered at the outset, zero and two, both
satisfy this condition.

With three indicators, checking each pair separately is insufficient.
Suppose five of the ten students meet each criterion and all three joint
counts are zero. Any two groups could be disjoint, but three disjoint
groups of five would require fifteen students. When we request a matrix
with `vjt = TRUE`, the package checks whether some integer number of
students could meet all three criteria while preserving every reported
count. With `vjt = FALSE` it checks the bounds for each pair and skips
this last check. A successful calculation of the individual proportions
therefore tells us little about whether all three joint counts can hold
simultaneously.

| Data available | When can we request a covariance matrix? |
|:---|:---|
| Outcomes recorded together for each student | For any K\ge2 |
| Marginal and joint counts for two indicators | When the overlap satisfies the pairwise bounds |
| Marginal and joint counts for three indicators | When a common table also exists for all three |
| Marginal and joint counts for four or more indicators | Supply the student records for a matrix. Counts alone allow `vjt = FALSE`. |

For four or more indicators the package does not check whether the
supplied counts admit a common table. Requesting a matrix from such
counts raises `sitemix_error_input_indicator_count` even if a common
table happens to exist.

### Naming the count columns

For
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md),
supply `n_jt`, one `c_jt_<indicator>` for each marginal count and one
`c_jt_<first>_<second>` for each pair. Use the order in `indicators`.
For example, `indicators = c("r", "s")` requires `c_jt_r_s` even when
`vjt = FALSE`. If `c_jt_s_r` is also present, the two columns must agree
in every row.

Two different counts can have the same column name. For example,
`c_jt_a_b` can denote the marginal for `a_b` or the joint count for `a`
and `b`. The pairs (`a`, `b_c`) and (`a_b`, `c`) both give `c_jt_a_b_c`.
Such ambiguities raise `sitemix_error_input_columns`. Rename the
indicators and regenerate the counts from the original records, or use
the student records directly. Version 0.3.1 could silently confuse these
counts. If a previous analysis used ambiguous names, recompute both the
proportions and the matrix from the source.

### Why a singular matrix can be valid

For any vector of weights a the quantity a^\top Q
a=\sum_i\[a^\top(y_i-\bar y)\]^2 is nonnegative. Thus Q is positive
semidefinite (PSD) and may have a zero eigenvalue. For instance, if
every student meets exactly one of two criteria, the sum of the two
indicators is constant. The estimated variance of that sum is zero when
both groups are represented, even though the estimated variance of each
proportion is positive.

Feasible counts give the same Q as the underlying records.
Multiplication by a nonnegative constant and the addition of nonnegative
Wilson variances to zero diagonal entries preserve positive
semidefiniteness. The package allows for roundoff using a tolerance
proportional to the size of the eigenvalues plus a small term for the
limits of machine arithmetic. It records `psd_repair = "none"` because
it leaves the resulting matrix as calculated.

## 6. Reading and checking the returned covariance

We now use `prek_sim`, a simulated panel of 50 pre-kindergarten sites
included in the package (see
[`?prek_sim`](https://joonho112.github.io/sitemix/reference/prek_sim.md)).
We can run these examples offline. The first comparison uses meal
eligibility and SNAP enrollment in 2024, two of the indicators in the
example of Lee & Hooper (2026). That article used `sitemix` 0.3.1. The
calculations here use the current package (Lee, 2026).

With `vjt = TRUE`, each row for the same site and year carries the same
K\times K covariance matrix in an `sm_vcov` object. For row `i`, extract
the matrix with `as.matrix(est$V[[i]])`. Its rows and columns follow
`est$V[[i]]$indicator_order`. We estimate it for S001 and then apply
(M3.1) to the records ourselves.

``` r

s001 <- prek_sim |>
  filter(year == 2024, site_id == "S001")

est <- s001 |>
  sm_estimate(
    family = "multivariate", indicators = c("frpm", "snap"), vjt = TRUE
  )
as.matrix(est$V[[1]])
#>              frpm         snap
#> frpm  0.010973937 -0.002743484
#> snap -0.002743484  0.019204390

s001 |>
  summarise(
    n = n(),
    in_both = sum(frpm * snap),
    covariance = (mean(frpm * snap) - mean(frpm) * mean(snap)) / n
  )
#> # A tibble: 1 × 3
#>       n in_both covariance
#>   <int>   <int>      <dbl>
#> 1     9       0   -0.00274
```

At S001 one of nine students was eligible for meals and two were
enrolled in SNAP. No student met both criteria. The estimated covariance
is therefore (0-(1/9)(2/9))/9=-2/729, or about -0.00274, as in the
matrix.

The entry `est$V[[1]]$vcov_scale` is `"raw"`, which tells us to pair
this matrix with `theta_raw`. In contrast, `theta_hat` and `se` use the
scale given in `estimate_scale`, here `"arcsine"`. Which of the two SEs
matches the diagonal?

``` r

est |>
  mutate(
    matrix_diagonal = diag(as.matrix(V[[1]])),
    raw_variance = se_raw^2,
    arcsine_variance = se^2
  ) |>
  select(indicator, matrix_diagonal, raw_variance, arcsine_variance)
#> # A tibble: 2 × 4
#>   indicator matrix_diagonal raw_variance arcsine_variance
#>   <chr>               <dbl>        <dbl>            <dbl>
#> 1 frpm               0.0110       0.0110           0.0278
#> 2 snap               0.0192       0.0192           0.0278
```

The diagonal entries are about 0.01097 and 0.01920. They equal
`se_raw^2`, the relation recorded as
`diag_contract = "row_se_raw_squared"`. The two arcsine variances are
both 1/(4\times9)=1/36 because the denominator is the same. Substituting
either arcsine variance into the raw matrix would mix scales.

The package checks that the matrix agrees with the denominator,
indicator order, corrections and boundary rules for all the estimates at
the site in that year. For overlapping indicators, `matrix_rank` is the
numerical rank, zero at a census. For mutually exclusive categories this
field records the rank implied by the observed categories before the
census correction. See
[`?sm_vcov`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
for the remaining fields.

### Two finite-population rules

Suppose we drew the nine students at S001 without replacement from a
roster of 18. We chose this population size for illustration. Both
observed proportions are strictly between zero and one, so (M3.2)
applies to every entry of the matrix.

``` r

plug_in <- s001 |>
  sm_estimate(
    family = "multivariate", indicators = c("frpm", "snap"),
    fpc = 18, vjt = TRUE
  )
corrected <- s001 |>
  sm_estimate(
    family = "multivariate", indicators = c("frpm", "snap"),
    fpc = 18, bias_correction = "binomial_bc", vjt = TRUE
  )

bind_rows("plug-in" = plug_in, "n - 1" = corrected, .id = "variance") |>
  mutate(
    covariance = as.matrix(V[[1]])["frpm", "snap"],
    .by = variance
  ) |>
  distinct(
    variance, covariance, fpc_variance_multiplier, variance_multiplier_applied
  )
#> # A tibble: 2 × 4
#>   variance covariance fpc_variance_multiplier variance_multiplier_applied
#>   <chr>         <dbl>                   <dbl>                       <dbl>
#> 1 plug-in    -0.00145                   0.529                       0.529
#> 2 n - 1      -0.00154                   0.529                       0.5
```

Both rows show the same conventional factor q=9/17 in
`fpc_variance_multiplier`. The factor in `variance_multiplier_applied`
is 9/17 for the plug-in estimate and 1/2 for the corrected estimate.
Starting with the first matrix in this section, the plug-in rule
multiplies every entry by 9/17. The other rule multiplies by 9/8 to
account for estimating the means and then by 1/2 for sampling without
replacement. The covariance moves with the variances, from -0.00274 to
-0.00145 and -0.00154.

The fields `population_size`, `sampling_fraction` and `sampling_design`
describe the assumed design. Neither multiplier changes `n_eff`. If the
nine students themselves constitute the entire population of interest,
`fpc = 9` gives a zero matrix and zero standard errors on both scales.

### Joint counts with a constant indicator

Return to the ten students in the opening example. Label the two
criteria `r` and `s`, with six students meeting the first, four meeting
the second and two meeting both. Add a third criterion `t` that no
student meets. For this sample both joint counts involving `t` must be
zero.

``` r

joint <- tibble(
  site_id = "S", year = 2024, n_jt = 10,
  c_jt_r = 6, c_jt_s = 4, c_jt_t = 0,
  c_jt_r_s = 2, c_jt_r_t = 0, c_jt_s_t = 0
)

overlapping <- joint |>
  sm_estimate_from_counts(
    family = "multivariate", indicators = c("r", "s", "t"), vjt = TRUE
  )
sm_plot_covariance(overlapping)
```

![Covariance matrix for r, s and t. The variances of r and s are 0.024
and their covariance is -0.004. The covariances of t are zero and its
variance is
0.005.](m3-multivariate-sur-covariance_files/figure-html/joint-counts-1.png)

The first two diagonal entries are 0.024 and the covariance is -0.004,
as we found above for two students in both groups. For `t` the two
off-diagonal entries are zero. Its diagonal entry is about 0.00501, the
square of the Wilson-based raw SE of 0.07080. The raw estimate for `t`
is still zero.

Now suppose that these ten students were sampled without replacement
from twenty. With `binomial_bc`, the first two variances and their
covariance all acquire the factor (10/9)(1-10/20). The variance for `t`
instead receives just the factor q=10/19.

``` r

half_sampled <- joint |>
  sm_estimate_from_counts(
    family = "multivariate", indicators = c("r", "s", "t"),
    fpc = 20, bias_correction = "binomial_bc", vjt = TRUE
  )
as.matrix(half_sampled$V[[1]])
#>              r            s           t
#> r  0.013333333 -0.002222222 0.000000000
#> s -0.002222222  0.013333333 0.000000000
#> t  0.000000000  0.000000000 0.002638268
```

The first two variances are now about 0.01333, their covariance is about
-0.00222 and the last variance is about 0.00264. The distinction between
the two multipliers matters even within a single matrix.

For comparison, [Scenario
C](https://joonho112.github.io/sitemix/articles/m4-multinomial-simplex.md)
takes the counts six, four and zero to describe mutually exclusive,
exhaustive categories. The joint count for `r` and `s` must then be zero
by definition. Under independent sampling the estimated covariance is
-0.024, as we found above for no overlap. The empty category retains a
zero row and column in that matrix, even when the separately reported
Wilson SE is 0.07080.

## 7. Where to go next

The [applied
comparison](https://joonho112.github.io/sitemix/articles/a4-multivariate-multinomial.md)
uses student records for several indicators and a categorical outcome.
[Covariance for multinomial
proportions](https://joonho112.github.io/sitemix/articles/m4-multinomial-simplex.md)
derives the consequences of requiring category shares to sum to one. If
the joint counts are missing, [Sampling uncertainty from published
aggregates](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md)
explains what we assume by setting the covariances to zero.

## References

Cochran, W. G. (1977). *Sampling techniques* (3rd ed.). John Wiley &
Sons.

Lee, J. (2026). *sitemix: Proportions and sampling uncertainty for sites
and groups* (Version 1.0.0). <https://joonho112.github.io/sitemix/>

Lee, J., & Hooper, A. (2026). sitemix: An R package for site- and
group-level proportions and uncertainty from individual records and
aggregate counts. *SoftwareX*, *36*, 103131.
<https://doi.org/10.1016/j.softx.2026.103131>

Zellner, A. (1962). An efficient method of estimating seemingly
unrelated regressions and tests for aggregation bias. *Journal of the
American Statistical Association*, *57*(298), 348–368.
<https://doi.org/10.1080/01621459.1962.10480664>
