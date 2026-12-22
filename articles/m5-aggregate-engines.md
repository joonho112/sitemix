# Sampling uncertainty from published aggregates

Abstract

A school reports two proportions. How precisely can we estimate their
difference if the school gives us only the two counts and their
denominators? We consider what the totals tell us about each proportion,
their covariance, and the effect of withholding one count.

At site S001 in 2024, one of nine students was eligible for free or
reduced-price meals and two were enrolled in SNAP. Suppose the site
publishes just these totals. We know the difference between the observed
proportions, 2/9-1/9=1/9. What would we need to estimate the standard
error (SE) of that difference?

Even if we know that the same nine students contributed to both counts,
we do not know whether the student eligible for meals was also enrolled
in SNAP. Two tables have these totals. In the first, no student meets
both criteria.

| Overlap of zero    | In SNAP | Not in SNAP | Total |
|:-------------------|--------:|------------:|------:|
| Eligible for meals |       0 |           1 |     1 |
| Not eligible       |       2 |           6 |     8 |
| Total              |       2 |           7 |     9 |

In the second, the eligible student is also enrolled in SNAP.

| Overlap of one     | In SNAP | Not in SNAP | Total |
|:-------------------|--------:|------------:|------:|
| Eligible for meals |       1 |           0 |     1 |
| Not eligible       |       1 |           7 |     8 |
| Total              |       2 |           7 |     9 |

The site publishes the last row and the last column, which are the same
in both. We will find that the SE of the difference is 18.9 percentage
points for the first table and 10.5 for the second. The example uses the
fully simulated `prek_sim` data. We set aside the joint counts to see
what we can learn from the published totals alone.

## One observed proportion (D0)

For site j in year t, let C\_{jt}^{\mathrm{agg}} count the students with
the outcome among n\_{jt}^{\mathrm{agg}} students in the published
table. Both counts must be whole numbers, with n\>0 and 0\le C\le n. For
one indicator (D0), these counts suffice for the same binomial
calculation we would make from individual records or sufficient counts
(Scenario A). If the counts agree, no value is suppressed, and we use
the same estimation options, then

\hat\pi\_{jt}^{D0}=C\_{jt}^{\mathrm{agg}}/n\_{jt}^{\mathrm{agg}}, \qquad
s\_{jt}^{D0}=s\_{jt}^{A}. \tag{M5.1}

Here \hat\pi is the observed proportion and s is its estimated SE on the
chosen reporting scale. The two calls agree up to rounding on
`theta_raw`, `theta_hat`, `se_raw`, `se`, and `n`. The `input_mode`
column distinguishes them. They can also differ in how they record the
aggregate case, suppression, and object attributes. Each function checks
its own inputs, so invalid counts can produce different errors.

Which SE is appropriate depends on how the publisher obtained the
counts. Under independent Bernoulli sampling with a common probability
within the site and year, the raw SE for meal eligibility at S001 is
\sqrt{(1/9)(8/9)/9}, about 0.105. If the nine records cover the entire
population of interest, the sampling SE for that population is zero. The
counts look the same in either case. See [Sampling uncertainty in
site-level
proportions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md)
for the choice of population and [Binomial standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
for transformations, corrections, and boundary cases.

## Several proportions from marginal counts (D1)

Let C\_{jt,k} and n\_{jt,k} be the numerator and denominator for
indicator k, with k=1,\ldots,K and K\ge 2. We can apply the preceding
calculation separately to each observed proportion. Each indicator can
have its own denominator. For example, a site might report meal
eligibility for nine students but have information on SNAP enrollment
for only eight. The two estimates would then describe the students with
records for each respective indicator.

### The missing term in a comparison

Write \hat\theta_1 and \hat\theta_2 for two estimates on the same scale,
omitting the site and year subscripts. The variance of their difference
is

\operatorname{Var}(\hat\theta_2-\hat\theta_1) =
\operatorname{Var}(\hat\theta_2)+\operatorname{Var}(\hat\theta_1)
-2\operatorname{Cov}(\hat\theta_1,\hat\theta_2).

We can estimate the first two terms under a sampling model for each
indicator. We generally cannot estimate the last term from the marginal
counts. For D1 with `vjt = TRUE`, sitemix sets the off-diagonal entries
to zero and uses the estimated SEs s\_{jt,k} on the scale in
`estimate_scale`,

\Sigma\_{jt}^{D1}=\mathrm{diag}\bigl(s\_{jt,1}^2,\ldots,s\_{jt,K}^2\bigr).
\tag{M5.2}

This is the working covariance matrix in `V[[i]]$matrix`.
`vcov_method = "working_independence"` records the assumption and
`diag_contract = "row_se_squared"` states that the diagonal equals the
corresponding values of `se^2`. For a difference, using this matrix
overstates the variance if the omitted covariance is positive and
understates it if the covariance is negative, holding the two marginal
variances fixed.

### How much can the covariance vary?

Suppose the two binary outcomes Y_1 and Y_2 are measured on the same
students. Write p and q for their marginal probabilities and r for the
probability of both outcomes. Subtraction gives the other three
probabilities.

|       | Y_2=1 | Y_2=0   |
|:------|:------|:--------|
| Y_1=1 | r     | p-r     |
| Y_1=0 | q-r   | 1-p-q+r |

All four must be nonnegative. This gives the pairwise Fréchet–Hoeffding
bounds (Fréchet, 1951; Hoeffding, 1994; Nelsen, 2006),

\max(0,p+q-1)\le r\le\min(p,q).

For a single student, \operatorname{Cov}(Y_1,Y_2)=r-p q. Now suppose the
n pairs of outcomes are independent and identically distributed (IID)
across students. In the covariance of the two sample proportions, cross
terms for different students vanish. The n terms for the same student
contribute n(r-p q)/n^2=(r-p q)/n.

Consider five students eligible for meals and ten enrolled in SNAP among
the same 20 students. Substituting the observed proportions p=0.25 and
q=0.50, the overlap can range from zero to five students. At the two
extremes r=0 and r=0.25, the individual covariances are -0.125 and
0.125. Dividing by 20 gives a range of -0.00625 to 0.00625 for the
plug-in covariance of the sample proportions. Both signs are consistent
with the same published counts.

This range holds the observed margins fixed. It carries no confidence
level for the population covariance. If one margin is 0 or 1, the
plug-in range collapses to zero, even if a boundary rule supplies a
positive `se_raw`. With more than two indicators, pairs that are
individually possible can be incompatible with one another. Even a
positive semidefinite matrix need not correspond to a joint binary
distribution. [Pairwise Fréchet bounds and projected dependence
scenarios](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md)
explains how to interpret the matrices used for sensitivity analysis.

### Who contributed to each count?

Two denominators of 20 could also describe two different groups of
students. In that case we have no common sample of 20 pairs over which
to sum the covariance terms. Use the publisher’s description of the
sample to set `sampling_relation`.

| What the source establishes | `sampling_relation` | Recorded `d1_regime` |
|:---|:---|:---|
| The same students contributed to all the counts. | `"same_units"` | `"D1a"` |
| The groups of students differ. | `"different_units"` | `"D1b"` |
| The source does not say. | `"unknown"` (default) | `"unknown"` |

The separate `denominator_pattern` attribute records `"common"` or
`"varying"` for observed denominators, and `"incomplete"` if any are
missing in a site-year. Patterns can differ across site-years. Use
`attr(fit, "d1_regime_by_group")` to see both the recorded relationship
and the denominators’ pattern for each site and year.

For formal pairwise bounds with
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md),
use `population_regime = "d1a"` with complete same-student data, one
positive denominator within each site-year, and the IID plug-in
calculation. This requires `fpc = NULL`, `bias_correction = NULL`,
`anscombe = FALSE`, and `n_eff = n`. The bounds are on the probability
scale even if the estimates in `theta_hat` are transformed. With
different or unknown groups, `population_regime = "d1b"` instead applies
hypothetical correlations to the two raw SEs and warns by default. These
calculations explore sensitivity to dependence. They cannot bound the
actual covariance between these samples.

### Sampling without replacement

Suppose each indicator describes a simple random sample without
replacement from a finite population of size N (Cochran, 1977). Use
`fpc = N` only if one population size is appropriate for every indicator
at that site and year. It must be at least as large as the largest
denominator. A subgroup label alone cannot establish this.

For indicator k with denominator n_k, the default variance multiplier is

q_k=\begin{cases} 0, & N=n_k,\\ (N-n_k)/(N-1), & N\>n_k. \end{cases}

This includes the one-person census N=n_k=1. For a roster of 20 students
and samples of nine and eight, the two multipliers are 11/19 and 12/19.
At an interior proportion, `bias_correction = "binomial_bc"` changes the
baseline variance and uses (N-n_k)/N. A boundary surrogate retains q_k.

The covariance object stores one population size and one sampling
fraction and multiplier per indicator, in the order of the matrix. When
denominators vary, the matrix has `NA` for `n_jt` and `n_eff`. The
individual rows still give each indicator’s `n` and `n_eff`. The
adjustment changes the diagonal without supplying the missing
information about overlap.

## When the publisher withholds a count

So far we have observed both marginal proportions. If the publisher
withholds the number eligible for meals at S001, we lose the observed
meal eligibility proportion itself. Knowing how many students enrolled
in SNAP cannot restore it.

Use
[`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
on the original rows. Tier 1 counts suppressed values. Among the
remaining rows, Tier 2 counts observed denominators below
`accountability_n` and Tier 3 counts those at or above it. The tiers
describe the table and threshold. Publication decisions still depend on
the applicable release rules. If both counts are absent and no flag
marks the row, the default report counts a missing denominator and
assigns no tier. An observed numerator, including zero, requires a
positive denominator.

With `suppression = "drop"`, the estimator keeps a suppressed row with
an observed denominator and leaves both estimates and both SEs missing.
If the denominator is also hidden, first exclude that row (the affected
site-year for D1) or consider a sensitivity analysis.

### A known denominator and a bound have different uses

Suppose a publisher withholds the numerator but reports n=4. Under
independent Bernoulli sampling the largest possible variance of the
sample proportion over 0\le p\le 1 is

\max_p\frac{p(1-p)}{n}=\frac{1}{4n}=0.0625.

The maximum occurs at p=0.5. The arcsine working variance also equals
1/(4n). With `suppression = "upper_bound"` these values go in
`sensitivity_var_raw` and `sensitivity_var`. The estimates and SEs
remain missing. This calculation requires
`suppression_sensitivity_acknowledge = TRUE`, `vst = "arcsine"`, and
`anscombe = FALSE`. Neither denominator strategy replaces a published
denominator in `sensitivity_n`.

Suppose instead the only information is n\le 9. Substituting 9 would
give the smallest value of 1/(4n) consistent with that bound. We cannot
determine which value applies. To keep the row, verify and mark
suppression explicitly, use
`suppressed_n_strategy = "worst_case_bound"`, and give a justified
positive integer `suppressed_n_bound` no greater than `min_n`. The bound
appears in `n` and `n_eff`. The columns `sensitivity_n` and both
sensitivity variances stay missing. The diagnostic minimum, median, and
maximum denominator exclude the bound.

If any retained count is suppressed, leave `vjt = FALSE` and
`fpc = NULL`. Neither Fréchet calculation accepts suppressed rows. See
[the applied suppression
example](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
for the input flags and the resulting estimates.

## Reproducing the S001 comparison

In a long table, `indicator` labels the rows and `c_jt` and `n_jt` give
their counts. In a wide table use `c_jt_<indicator>` with either one
`n_jt` or corresponding `n_jt_<indicator>` columns. Keep only the
marginal counts for this analysis. With `c_jt_a` and `c_jt_b` present,
`c_jt_a_b` could also be a joint count. The function rejects this
combination before selecting indicators. Use long form for a third
indicator called `a_b`. If the column really counts the overlap,
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
can use it directly.

For D1, every site-year must have the same ordered set of indicators.
Use `indicators` to specify the order or check the matrix names. In long
form, the default follows the used levels of a factor and sorts
character labels in UTF-8 byte order.

We begin with one indicator and compare the two sides of (M5.1) at S001.

``` r

library(sitemix)
library(dplyr)

counts <- system.file("extdata", "prek_sim_counts.rds", package = "sitemix") |>
  readRDS() |>
  filter(year == 2024)

meals <- counts |>
  transmute(site_id, year, indicator = "frpm", c_jt = c_jt_frpm, n_jt)

from_table <- meals |>
  sm_estimate_from_aggregates(family = "binomial", indicator = "frpm")

from_counts <- counts |>
  select(site_id, year, n_jt, c_jt_frpm) |>
  sm_estimate_from_counts(family = "binomial", indicator = "frpm")

bind_rows("table" = from_table, "counts" = from_counts, .id = "source") |>
  filter(site_id == "S001") |>
  select(source, n, theta_raw, se_raw, theta_hat, se, input_mode)
#> # A tibble: 2 × 7
#>   source     n theta_raw se_raw theta_hat    se input_mode      
#>   <chr>  <int>     <dbl>  <dbl>     <dbl> <dbl> <chr>           
#> 1 table      9     0.111  0.105     0.340 0.167 aggregate       
#> 2 counts     9     0.111  0.105     0.340 0.167 counts_full_suff
```

The estimates and SEs agree at S001 and at the other 49 sites. Only
`input_mode` differs.

For both indicators we stack the two marginal counts and leave the joint
count out. We ask for the proportion scale with `vst = "none"`, because
that is the scale of the difference we want.

``` r

snap <- counts |>
  transmute(site_id, year, indicator = "snap", c_jt = c_jt_snap, n_jt)

both <- bind_rows(meals, snap) |>
  sm_estimate_from_aggregates(
    family = "multivariate", indicator_col = "indicator",
    sampling_relation = "same_units", vst = "none", vjt = TRUE
  )
#> Warning: Working-independence default selected for D1 aggregate input.
#> ✖ Expected `identified within-site covariance off-diagonals`.
#> ℹ Actual: `off-diagonals structurally unidentified from marginal aggregates`.
#> ℹ Fix: Use `sm_frechet_envelope()` for dependence sensitivity under an eligible design.

v <- as.matrix(both$V[[1]])
v
#>            frpm       snap
#> frpm 0.01097394 0.00000000
#> snap 0.00000000 0.01920439
```

The first D1 call in a session gives a warning, because the zeros are an
assumption. What would the SE of the difference be under each of the two
tables, and under this assumption?

``` r

tibble(
  assumption = c("overlap of zero", "overlap of one", "zero covariance"),
  covariance = c((0 / 9 - 1 / 9 * 2 / 9) / 9, (1 / 9 - 1 / 9 * 2 / 9) / 9, 0)
) |>
  mutate(
    variance = v["frpm", "frpm"] + v["snap", "snap"] - 2 * covariance,
    se_difference = 100 * sqrt(variance)
  )
#> # A tibble: 3 × 4
#>   assumption      covariance variance se_difference
#>   <chr>                <dbl>    <dbl>         <dbl>
#> 1 overlap of zero   -0.00274   0.0357          18.9
#> 2 overlap of one     0.00960   0.0110          10.5
#> 3 zero covariance    0         0.0302          17.4
```

The published counts are the same in all three rows. The SE is 18.9 or
10.5 percentage points, depending on one student. The assumption of zero
covariance gives 17.4, which matches neither table. In the records for
S001 the overlap is zero.

On the default arcsine scale both diagonal entries would be
1/(4\times9), and the working variance 2/36 would describe the
difference between the two arcsine estimates. It would not describe the
difference of 11.1 percentage points.

[Estimating proportions from published
aggregates](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.md)
shows how to select indicators and reshape subgroup tables. [Binomial
standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
derives the SEs used for each observed proportion. For a joint analysis,
see [Pairwise Fréchet bounds and projected dependence
scenarios](https://joonho112.github.io/sitemix/articles/m7-frechet-envelope-theory.md).
[Experimental models for variance
smoothing](https://joonho112.github.io/sitemix/articles/m6-variance-smoothing-theory.md)
considers whether to smooth the individual variance estimates across
sites.

## References

Cochran, W. G. (1977). *Sampling techniques* (3rd ed.). John Wiley &
Sons.

Fréchet, M. (1951). Sur les tableaux de corrélation dont les marges sont
données. *Annales de l’Université de Lyon, 3e série, Section A: Sciences
Mathématiques Et Astronomie*, *14*, 53–77.

Hoeffding, W. (1994). Scale-invariant correlation theory. In N. I.
Fisher & P. K. Sen (Eds.), *The collected works of wassily hoeffding*
(pp. 57–107). Springer. <https://doi.org/10.1007/978-1-4612-0865-5_4>

Nelsen, R. B. (2006). *An introduction to copulas* (2nd ed.). Springer.
<https://doi.org/10.1007/0-387-28678-0>
