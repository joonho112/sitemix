# Pairwise Fréchet bounds and projected dependence scenarios

Abstract

A school reports two proportions but omits the number of students
counted in both. How precisely can we compare the proportions? We derive
the range of covariances compatible with the two margins under
independent sampling, then examine what changes when the counts describe
different students or we consider several pairs at once.

## 1. What the marginals identify

Suppose a school reports that five of 20 students were eligible for free
or reduced-price meals and ten of the same 20 were enrolled in SNAP. How
many of the five were enrolled in SNAP? The answer could be any number
from zero through five.

The observed SNAP enrollment rate exceeds the meal eligibility rate by
25 percentage points. The estimated standard error of this difference
depends on how much the two groups overlap.

Now change one feature of the report. Suppose the two counts came from
different groups of 20 students. Both proportions and their difference
remain the same, but we no longer have two measurements on the same
children. We have lost the pairing that links the amount of overlap to
the sampling covariance.

[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
distinguishes these cases. When the same students contribute to both
proportions, we can derive bounds on the covariance under an independent
sampling model (D1a). When the groups differ or we cannot tell who
contributed to each proportion, we can examine sensitivity to
hypothetical correlations (D1b).

## 2. The pairwise joint-probability interval

Let X indicate meal eligibility and Y indicate SNAP enrollment for a
student. Write p=P(X=1), q=P(Y=1) and r=P(X=1,Y=1). Once we specify r,
the two marginal probabilities determine the remaining entries in the
table.

|       | Y=1 |     Y=0 | Total |
|:------|----:|--------:|------:|
| X=1   |   r |     p-r |     p |
| X=0   | q-r | 1-p-q+r |   1-p |
| Total |   q |     1-q |     1 |

The number in both groups cannot exceed the size of the smaller group.
At the other extreme, the two groups must overlap if their sizes add to
more than the total number of students. Requiring each of the four
probabilities to be nonnegative gives

\max(0,p+q-1) \\\le\\ r \\\le\\ \min(p,q). \tag{M7.1}

Every value of r in this interval yields a probability table with the
stated margins. Both endpoints are therefore attainable for a pair of
binary indicators. These are the Fréchet–Hoeffding bounds (Fréchet,
1951; Hoeffding, 1994). For the general results on copulas and joint
distributions, see Nelsen (2006), Theorem 2.2.3 (p. 11) and Section 2.5,
equation (2.5.1) (p. 30).

For our school, substituting the observed proportions p=0.25 and q=0.50
gives 0\le r\le0.25. In a table of 20 students, the observed joint
proportion can change only in steps of 1/20. Both endpoints are possible
in that table. If either marginal proportion were zero or one, the
interval would collapse to a single value and we could recover the joint
proportion exactly.

The function uses `theta_raw` for each margin. The bounds hold at these
supplied values. They do not account for sampling error in the margins
and give no confidence level for the unknown joint probability in the
population.

## 3. From a joint probability to sampling covariance

For one student, XY equals one exactly when the student meets both
criteria. Thus \operatorname{Cov}(X,Y)=r-p q. At our two endpoints this
covariance ranges from -0.125 to 0.125.

We want the covariance of the two sample proportions \bar X and \bar Y.
Suppose the n pairs (X_i,Y_i) are independent and identically
distributed across students. The outcomes for a given student can be
dependent. In summing over pairs of students, independence removes all
terms involving two different students. The remaining n terms give

\operatorname{Cov}(\bar X,\bar Y)
=\frac{1}{n^2}\sum\_{i=1}^n\operatorname{Cov}(X_i,Y_i) =\frac{r-p q}{n}.

For our 20 students, substituting the endpoints of (M7.1) gives the
plug-in covariance interval \[-0.00625,0.00625\]. To see the consequence
for our comparison, consider

\operatorname{Var}(\bar Y-\bar X) =\frac{q(1-q)+p(1-p)-2(r-p q)}{n}.

The interval contains six values that these 20 students could produce,
one for each possible overlap.

``` r

library(sitemix)
library(dplyr)
library(ggplot2)

overlap <- tibble(both = 0:5) |>
  mutate(
    covariance = (both / 20 - 0.25 * 0.50) / 20,
    variances = (0.25 * 0.75 + 0.50 * 0.50) / 20,
    se_difference = 100 * sqrt(variances - 2 * covariance)
  )

ggplot(overlap, aes(x = covariance, y = se_difference)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_point(size = 3, colour = "#0072B2") +
  geom_text(aes(label = both), nudge_y = 1.8) +
  expand_limits(y = 0) +
  labs(
    subtitle = "Labels give the number of students in both groups",
    x = "Covariance of the two proportions",
    y = "SE of the difference\n(percentage points)"
  ) +
  theme_minimal()
```

![Six points show the standard error of the difference against the
covariance, one for each number of students in both groups. With none
the covariance is -0.00625 and the standard error 18.5 points. With five
they are 0.00625 and 9.7 points. The points for two and three students
lie on either side of a covariance of
zero.](m7-frechet-envelope-theory_files/figure-html/overlap-1.png)

With no overlap the estimated standard error of the difference is 18.5
percentage points. With all five eligible students enrolled in SNAP it
is 9.7 percentage points. Greater overlap reduces the variance of this
difference because the covariance enters with a negative sign. A
covariance of zero would need 2.5 students in both groups, so no table
for these 20 students gives the answer we would get by assuming
independence.

The correlation, when 0\<p,q\<1, is

\rho=\frac{r-p q}{\sqrt{p(1-p)q(1-q)}}.

The factor 1/n cancels in the correlation of the means. If either
indicator is constant, the correlation is undefined. The function
records `NA` for the correlation endpoints when the denominator falls
below machine epsilon. The covariance calculation above still applies.
It gives zero at both endpoints when either margin is exactly zero or
one.

## 4. Choosing D1a or D1b

Start with estimates from
[`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
using `family = "multivariate"` (D1). Both `vjt = FALSE` and
`vjt = TRUE` are supported. When requesting the intervals, specify
`population_regime = "d1a"` or `"d1b"`. Omitting this choice raises
`sitemix_error_population_regime_required`.

The function checks the full set of estimates before selecting any
indicators. A suppressed row prevents either calculation, including a
row retained under `suppression = "drop"` or one with separate
sensitivity values. Exclude the affected site-years or indicators from
the source table and re-estimate with at least two fully observed
indicators per site and year. Re-estimate older saved objects from the
source counts if they lack the sampling information needed for these
checks.

### D1a for common units and an IID plug-in calculation

The first report describes the same 20 students. If the publisher
establishes that the same students contributed to each count, record
`sampling_relation = "same_units"` when estimating the rates. For D1a
the following conditions must hold in the original estimates.

- Each site and year has a common, positive, finite denominator across
  all indicators and is recorded as D1a. Sample sizes may differ across
  sites and years.
- The analysis assumes independent and identically distributed (IID)
  student vectors and uses the plug-in variance. The original call used
  `fpc = NULL`, `bias_correction = NULL` and `anscombe = FALSE`, so
  `n_eff = n`. Any stored `V` must agree with this design.

A request for `"binomial_bc"` rules out this calculation even when all
proportions are zero or one and no interior estimate received the
correction. A finite population correction, including one for a census,
also rules it out. Removing design columns or selecting just two
indicators with matching denominators cannot change the original
sampling conditions.

For each pair, `raw_pairwise_intervals` gives the proportions `p_1` and
`p_2`, the denominator `n_common`, and the joint probability,
correlation and covariance endpoints. The D1a covariance uses
`theta_raw` and `n` even if `theta_hat`, `se` and the original `V` are
on the arcsine scale. The diagonal of `V_independence` has entries
p_k(1-p_k)/n for the observed proportions p_k. A positive Wilson
standard error for reporting a zero proportion leaves the corresponding
diagonal entry and covariance endpoints at zero.

### D1b for subgroup-conditional rates

Consider the second report, with two groups of 20. Another example would
be a school reporting the proportion eligible for meals separately for
English learners and for other students. In that case we have one
outcome measured in two subgroups. No student belongs to both subgroups.
The common-student probability table in Section 2 has no direct
interpretation for this comparison.

Record `sampling_relation = "different_units"` for known differences in
membership or `"unknown"` when membership is unclear. Both allow
`population_regime = "d1b"`. An estimate recorded as `"same_units"`
cannot be relabeled as D1b in this call.

The D1b calculation asks how the comparison would change under
hypothetical correlations. It uses the two marginal proportions to
construct the correlation endpoints in Section 3, then scales each
endpoint by the current raw standard errors s_k and s\_{k'},

V\_{kk'}^{\mathrm{corner}} =\rho\_{kk'}^{\mathrm{corner}}s_k s\_{k'}.

Here s_k is `se_raw` and the corresponding diagonal of `V_independence`
is s_k^2. If the correlation is undefined, the function sets the
off-diagonal entry to zero by convention. These scenarios establish no
bounds on the actual overlap or sampling covariance between subgroup
rates. Even when both groups have 20 students, `n_common` is `NA`.

By default, the function warns that these scenarios are heuristic. Set
`subgroup_conditional_action = "allow"` to omit the warning, or
`"error"` to stop instead. This choice has no effect on the D1a
calculation.

### Which results change after smoothing?

Replacing only `se` with
[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
leaves both calculations unchanged. If we overwrite `se_raw`, the D1b
diagonal and covariance endpoints can change. D1a still uses the
observed proportions and common denominator. To reproduce the original
D1b calculation, retain the original estimates.

In `raw_pairwise_intervals`, the `interval_scope` column distinguishes
`"formal_raw_pairwise_interval"` (D1a) from
`"heuristic_pairwise_stress_range"` (D1b). The corresponding entries in
`covariance_construction` are `"formal_iid_pairwise_covariance_over_n"`
and `"heuristic_se_scaled_pairwise_correlation"`.

## 5. From pairwise intervals to matrices

Suppose we add enrollment in WIC to the school report. We now have three
pairs of indicators. Can all three pairs have as little overlap as their
individual margins permit?

For a given site and year,
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
places all the lower covariance endpoints in one matrix and all the
upper endpoints in another. It calls these matrices
`unprojected_negative_dependence_corner` and
`unprojected_positive_dependence_corner`. Both have the diagonal of
`V_independence`. Whether the entries are jointly possible is a separate
question.

Consider three indicators, each with probability one half, observed on
the same students. For any one pair, the two groups could be disjoint.
If every pair were disjoint, the three groups would together contain one
and a half times as many students as we sampled. We can also see the
problem in the lower covariance matrix for the sample means. Under D1a
it has the form

C_L=\frac{1}{4n} \left(\begin{matrix} 1 & -1 & -1\\ -1 & 1 & -1\\ -1 &
-1 & 1 \end{matrix}\right).

Its smallest eigenvalue is -1/(4n). In particular, the implied variance
of the sum of the three proportions is -3/(4n). A valid covariance
matrix must be positive semidefinite (PSD), meaning that every linear
combination has nonnegative variance.

The upper endpoints have a useful property in D1a. Let U be uniform on
\[0,1\] and define X_k=1\\U\le p_k\\ for each indicator k. The same draw
of U determines all the indicators for a student. Consequently,
P(X_k=1,X_l=1)=\min(p_k,p_l) for every pair at once. Taking n
independent draws gives a joint distribution for the means whose
covariance matrix attains all the upper endpoints. This matrix is PSD in
exact arithmetic. Still, in the difference of two means the covariance
enters with a negative sign. Maximizing that covariance minimizes the
variance of the difference.

### PSD is necessary but not sufficient

Could we establish that the three indicators are jointly possible by
finding a PSD matrix with each entry inside its pairwise interval?
Consider a correlation matrix with diagonal entries one and all three
off-diagonal correlations equal to -0.4 (Huber & Marić, 2019). With
Bernoulli margins of one half, each pair can attain this correlation.
The matrix has eigenvalues 0.2, 1.4 and 1.4, so it is even positive
definite.

Let S=X_1+X_2+X_3. Each indicator has variance 1/4 and each covariance
would have to be -0.4/4=-0.1. Thus

\mathrm{E}(S)=1.5,\qquad \operatorname{Var}(S)=3(0.25)+2(3)(-0.1)=0.15.

But S takes only integer values. Every possible value is at least 0.5
away from its mean, so \mathrm{E}\[(S-1.5)^2\]\ge0.25. The proposed
variance is too small. The contradiction arises even though each pair is
possible and the matrix passes the eigenvalue check.

What about other correlations? Give all three pairs the same correlation
\rho. Then \operatorname{Var}(S)=0.75+1.5\rho.

``` r

tibble(correlation = seq(-1, 1, by = 0.005)) |>
  mutate(
    variance = 0.75 + 1.5 * correlation,
    answer = cut(
      variance,
      breaks = c(-Inf, 0, 0.25, Inf), right = FALSE,
      labels = c(
        "Negative variance", "Valid matrix, no such students", "Possible"
      )
    )
  ) |>
  ggplot(aes(x = correlation, y = variance, colour = answer)) +
  geom_hline(yintercept = c(0, 0.25), linetype = "dashed", colour = "grey60") +
  geom_line(aes(group = 1), linewidth = 1.2) +
  annotate("point", x = -0.4, y = 0.15, size = 3) +
  annotate("text", x = -0.4, y = 0.15, label = "Our example", hjust = 1.15) +
  scale_colour_manual(values = c("grey55", "#D55E00", "#0072B2")) +
  labs(
    x = "Correlation of every pair",
    y = "Variance of the number\nof criteria met",
    colour = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
```

![The variance of the number of criteria a student meets rises in a
straight line with the common correlation, from -0.75 at -1 to 2.25
at 1. Below -1/2 it is negative. Between -1/2 and -1/3 it is positive
but below the 0.25 that a whole number with mean 1.5 needs, and the
example at -0.4 lies there. From -1/3 to 1 every correlation is
possible.](m7-frechet-envelope-theory_files/figure-html/three-halves-1.png)

Each pair on its own allows any correlation from -1 to 1. The matrix is
PSD from -1/2 upward. The outcomes themselves need at least -1/3, which
occurs when half of the students meet one criterion and half meet two,
with each combination equally likely.

This is why we interpret `projected_negative_dependence_stress` and
`projected_positive_dependence_stress` as two scenarios for sensitivity
analysis. For bounds on a particular pair in D1a, use
`raw_pairwise_intervals`. The projected matrices provide no general
multivariate bounds.

## 6. Projection methods and diagnostics

Let K denote the number of selected indicators. When K=2 there is one
pair. The function returns both matrices unchanged, even if a shrinkage
weight was supplied. In D1a the off-diagonal entries then equal the two
formal covariance endpoints.

For K\>2, the function checks each matrix separately. It keeps a matrix
that is already PSD unless we specify a fixed `shrink_alpha`. Both
adjustment methods preserve the variances on the diagonal, p_k(1-p_k)/n
in D1a and `se_raw^2` in D1b.

### Higham method

Higham’s algorithm alternates projections to find a nearest correlation
matrix subject to positive semidefiniteness and a unit diagonal (Higham,
2002, Algorithm 3.3). Our diagonal entries are estimated variances and
need not equal one. The default `psd_method = "higham"` calls
[`Matrix::nearPD()`](https://stat.ethz.ch/R-manual/R-devel/library/Matrix/html/nearPD.html)
on the covariance matrix with `corr = FALSE` and `keepDiag = TRUE`.

The default `doDykstra = TRUE` includes a correction in the iteration.
The package fixes `do2eigen = TRUE` for the final eigenvalue adjustment.
The convergence norm is the infinity norm (`"I"`). Both the eigenvalue
and convergence tolerances, and by default `posd.tol`, equal `psd_tol`.
These choices matter if we want to reproduce the numerical adjustment.

After `nearPD()` returns, `sitemix` restores the original diagonal,
makes the matrix symmetric and checks its smallest eigenvalue. If the
iteration fails to converge, the call stops with
`sitemix_error_vcov_projection_nonconvergence`. For the final check,
write t for `psd_tol`, d for `.Machine$double.xmin`, the smallest
positive normalized double, and \lambda_i(V) for the eigenvalues of the
adjusted matrix V. The criterion is

\lambda\_{\min}(V)\ge -\left(t\max_i\|\lambda_i(V)\|+K\\d\right).

The first term scales the allowance for numerical error to the matrix.
The second supplies a small absolute tolerance when all eigenvalues are
close to zero. The default `psd_tol` is `1e-8`, with
`0 < psd_tol <= sqrt(.Machine$double.eps)`. An appreciably negative
eigenvalue fails this check.

Use `psd_tol` and `psd_max_iter` (default `100L`) to control the
tolerance and iteration limit. The additional arguments accepted through
`...` are `base.matrix`, `doSym`, `doDykstra`, `posd.tol` and
`conv.norm.type`. For example, `doDykstra = FALSE` changes the iteration
by omitting that correction. The result keeps these settings in
`projection_config`. You cannot change `keepDiag`, `corr`, `eig.tol`,
`conv.tol` or `maxit`, because the function sets them itself.

### Shrinkage toward the diagonal

With `psd_method = "shrink"`, let C be a matrix of pairwise endpoints
and D the diagonal matrix with the same variances. The adjusted matrix
is

C\_\alpha=\alpha C+(1-\alpha)D.

Every off-diagonal entry is multiplied by \alpha. In the example with
three indicators each having probability 1/2, the smallest eigenvalue of
the adjusted lower matrix is (1-2\alpha)/(4n). In exact arithmetic we
could retain at most half of each original covariance.

With `shrink_alpha = NULL`, the function searches by bisection for the
largest weight that passes the numerical PSD check. It stops when the
interval for \alpha has width at most `psd_tol` and uses the largest
weight found so far that passes the check. If it cannot narrow the
interval within `psd_max_iter` iterations, the call stops with
`sitemix_error_vcov_projection_nonconvergence`.

Alternatively, choose a fixed `shrink_alpha` in (0,1\]. For K\>2 the
function applies this weight exactly, even to a matrix that was already
PSD. A weight that fails the PSD check raises an error. Supplying a
weight requires `psd_method = "shrink"` even when K=2, in which case it
has no effect. This choice determines the strength of the assumed
dependence. It cannot recover missing joint counts.

### Reading the diagnostics

The table `projection_diagnostics` gives one row per site, year and
scenario. The first question is whether an adjustment took place. Read
`projection_status` alongside `projection_attempted`, `converged` and
`iterations`.

| `projection_status` | What happened |
|:---|:---|
| `"identity_k_le_2"` | Two indicators were selected. Neither method ran. |
| `"already_psd"` | The original matrix passed the PSD check and was retained. |
| `"fixed_alpha_applied"` | The specified weight was applied without a search. |
| `"projected"` | The iterative adjustment converged. |

For the first two statuses `converged = NA` is expected. Compare
`min_eigen_before` and `min_eigen_after` with the negatives of
`absolute_tolerance_before` and `absolute_tolerance_after`. The field
`projection_distance_absolute` gives the Frobenius norm of the
difference between the matrices. The fields `diagonal_preserved`,
`symmetry_preserved` and `psd_preserved` report the numerical checks.

If a particular contrast motivates the analysis, we also need to know
how its covariance changed. A matrix adjustment can change an entry’s
sign (`sign_changes`), move it outside the pairwise range
(`raw_interval_violations`), or reverse the order of the two scenarios
for a pair (`projected_order_reversals`). The last count compares
scenarios and appears on both rows. Sum it over one scenario only to
count each pair once per site and year. The older `psd_diagnostics`
summary is deprecated.

## 7. Two indicators at one site

The bundled `prek_sim` panel contains fully simulated data for 50
pre-kindergarten sites. We use the 2024 counts for meal eligibility and
SNAP enrollment. Both come from the same students, but we withhold the
joint counts to illustrate what a reader of a published table could
infer.

The first estimate of several published proportions (D1) in a session
gives a warning about working independence, even without `vjt = TRUE`.
Here the absence of a joint count is precisely why we want to calculate
a range.

``` r

published <- system.file(
  "extdata", "prek_sim_counts.rds", package = "sitemix"
) |>
  readRDS() |>
  filter(year == 2024) |>
  select(site_id, year, n_jt, c_jt_frpm, c_jt_snap, c_jt_wic)

est_two <- published |>
  select(-c_jt_wic) |>
  sm_estimate_from_aggregates(
    family = "multivariate", indicators = c("frpm", "snap"),
    sampling_relation = "same_units", vjt = TRUE
  )
#> Warning: Working-independence default selected for D1 aggregate input.
#> ✖ Expected `identified within-site covariance off-diagonals`.
#> ℹ Actual: `off-diagonals structurally unidentified from marginal aggregates`.
#> ℹ Fix: Use `sm_frechet_envelope()` for dependence sensitivity under an eligible design.
two <- sm_frechet_envelope(est_two, population_regime = "d1a")

two$raw_pairwise_intervals |>
  filter(site_id == "S001") |>
  select(
    site_id, n_common, p_1, p_2,
    lower = pairwise_covariance_lower, upper = pairwise_covariance_upper
  )
#> # A tibble: 1 × 6
#>   site_id n_common   p_1   p_2    lower   upper
#>   <chr>      <dbl> <dbl> <dbl>    <dbl>   <dbl>
#> 1 S001           9 0.111 0.222 -0.00274 0.00960
```

At S001 one of nine students was eligible for meals and two were
enrolled in SNAP. The one eligible student could be among the two
enrolled or among the other seven. Consequently the joint proportion is
either zero or 1/9. We can take the two limits from (M7.1) and apply the
formula for the covariance to the counts ourselves.

``` r

published |>
  filter(site_id == "S001") |>
  mutate(
    p = c_jt_frpm / n_jt,
    q = c_jt_snap / n_jt,
    lower = (pmax(0, p + q - 1) - p * q) / n_jt,
    upper = (pmin(p, q) - p * q) / n_jt
  ) |>
  select(site_id, n_jt, p, q, lower, upper)
#> # A tibble: 1 × 6
#>   site_id  n_jt     p     q    lower   upper
#>   <chr>   <int> <dbl> <dbl>    <dbl>   <dbl>
#> 1 S001        9 0.111 0.222 -0.00274 0.00960
```

The limits are -2/729 and 7/729, as above. The two scenario matrices
hold these covariances.

``` r

two$projected_negative_dependence_stress[["S001::2024"]]
#>              frpm         snap
#> frpm  0.010973937 -0.002743484
#> snap -0.002743484  0.019204390
two$projected_positive_dependence_stress[["S001::2024"]]
#>             frpm        snap
#> frpm 0.010973937 0.009602195
#> snap 0.009602195 0.019204390
```

They describe the raw proportions and share the variances 8/729 and
14/729. The matrix `V` in `est_two` describes the arcsine estimates, so
it cannot be compared with them. With two indicators neither matrix
needs an adjustment.

## 8. Three indicators at one site

The file also counts enrollment in WIC. With all three indicators we
have three pairs at each site.

``` r

est_three <- published |>
  sm_estimate_from_aggregates(
    family = "multivariate", indicators = c("frpm", "snap", "wic"),
    sampling_relation = "same_units", vjt = TRUE
  )
three <- sm_frechet_envelope(est_three, population_regime = "d1a")

sm_plot_frechet(three, site_id = c("S001", "S029"))
```

![Possible covariances for three pairs of indicators at S001 with nine
students and S029 with 29. All lines cross zero. At S001 they run from
about -0.003 to 0.010 or 0.011, and at S029 from about -0.008 to
0.008.](m7-frechet-envelope-theory_files/figure-html/three-indicators-1.png)

At S029, 14 of 29 students are eligible for meals, 13 are enrolled in
SNAP and 16 in WIC. Any one pair can lie at the left end of its line.
Can all three? If nobody were in both SNAP and WIC, those two groups
would contain all 29 students. Each of the 14 eligible students would
then be in one of them, and the other two pairs could not both have
their smallest overlap.

``` r

smallest <- three$unprojected_negative_dependence_corner[["S029::2024"]]
adjusted <- three$projected_negative_dependence_stress[["S029::2024"]]

round(10000 * smallest, 1)
#>       frpm  snap   wic
#> frpm  86.1 -74.6 -80.0
#> snap -74.6  85.3 -85.3
#> wic  -80.0 -85.3  85.3
round(10000 * adjusted, 1)
#>       frpm  snap   wic
#> frpm  86.1 -38.6 -42.9
#> snap -38.6  85.3 -46.7
#> wic  -42.9 -46.7  85.3

# The variance of the sum of the three proportions, times 10,000
round(10000 * c(smallest = sum(smallest), adjusted = sum(adjusted)), 1)
#> smallest adjusted 
#>   -223.1      0.3
```

The first matrix has the three smallest covariances. It gives the sum of
the three proportions a negative variance, so it cannot be a covariance
matrix. The adjustment brings the covariances closer to zero until the
matrix is PSD, and the variance of the sum is then close to zero. That
would require every student to meet the same number of criteria. But the
counts add to 43 for 29 students. They come nearest to this if 15
students meet one criterion and 14 meet two, which gives a variance of
86.1. The adjusted matrix is valid and still describes no possible set
of 29 records. We use it to see how far a result could move and not as a
bound.

### Select a pair from a larger group

To compare one pair, give the full estimates to
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
and name the two indicators in the order you want.

``` r

snap_first <- sm_frechet_envelope(
  est_three, population_regime = "d1a", indicator = c("snap", "frpm")
)

snap_first$raw_pairwise_intervals |>
  filter(site_id == "S001") |>
  select(
    site_id, indicator_1, indicator_2,
    lower = pairwise_covariance_lower, upper = pairwise_covariance_upper
  )
#> # A tibble: 1 × 5
#>   site_id indicator_1 indicator_2    lower   upper
#>   <chr>   <chr>       <chr>          <dbl>   <dbl>
#> 1 S001    snap        frpm        -0.00274 0.00960
```

The first row and column of each matrix now refer to SNAP and the second
to meals. The order of the pair leaves both covariance endpoints
unchanged. The labels must be distinct, and each must appear exactly
once in every site and year. If you filtered the estimates instead, the
stored matrices would no longer match their rows.

[Sampling uncertainty from published
aggregates](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md)
explains the original working-independence calculation. [Variance
smoothing and Fréchet sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
compares the two analyses using simulated data. [Understanding returned
estimates and
uncertainty](https://joonho112.github.io/sitemix/articles/m8-output-contract.md)
describes how to distinguish the sensitivity results from the covariance
objects returned with the estimates.

## References

Fréchet, M. (1951). Sur les tableaux de corrélation dont les marges sont
données. *Annales de l’Université de Lyon, 3e série, Section A: Sciences
Mathématiques Et Astronomie*, *14*, 53–77.

Higham, N. J. (2002). Computing the nearest correlation matrix—a problem
from finance. *IMA Journal of Numerical Analysis*, *22*(3), 329–343.
<https://doi.org/10.1093/imanum/22.3.329>

Hoeffding, W. (1994). Scale-invariant correlation theory. In N. I.
Fisher & P. K. Sen (Eds.), *The collected works of wassily hoeffding*
(pp. 57–107). Springer. <https://doi.org/10.1007/978-1-4612-0865-5_4>

Huber, M., & Marić, N. (2019). Admissible Bernoulli correlations.
*Journal of Statistical Distributions and Applications*, *6*(1), 2.
<https://doi.org/10.1186/s40488-019-0091-5>

Nelsen, R. B. (2006). *An introduction to copulas* (2nd ed.). Springer.
<https://doi.org/10.1007/0-387-28678-0>
