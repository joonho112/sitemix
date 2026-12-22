# Sampling uncertainty in site-level proportions

Abstract

One of nine students is eligible for free or reduced-price meals. How
much sampling uncertainty should we attach to this proportion? We
consider two targets for the same observations, derive the standard
error for each, and show how the choice of scale affects comparisons
involving more than one proportion.

In the [introductory
example](https://joonho112.github.io/sitemix/articles/a1-getting-started.md),
one of the nine students at site S001 in 2024 was eligible for free or
reduced-price meals. The observed proportion is 1/9. How uncertain is
it?

If we want to describe these nine students and have a complete, accurate
record for each, we know the answer. The fraction eligible is exactly
1/9, or about 11.1%. If we want to estimate the probability of
eligibility among students the site serves, we need to say how these
nine students came to be in our data. Under a model in which they have
the same probability of eligibility and their outcomes are independent,
the estimated standard error (SE) is 10.5 percentage points.

We use the simulated records in `prek_sim` to examine why the same
observations support such different statements about precision.

## A binomial working model

Consider site j in year t. Let n\_{jt} be the number of students with
observed eligibility and C\_{jt} the number eligible. Suppose that each
of these students is eligible with probability \pi\_{jt} and that
eligibility is independent across students within the site and year.
Conditional on the number of students, we have

C\_{jt} \mid n\_{jt}, \pi\_{jt} \\\sim\\ \mathrm{Binomial}(n\_{jt},
\pi\_{jt}). \tag{M1.1}

The maximum likelihood estimate is \hat\pi\_{jt}=C\_{jt}/n\_{jt}.
Independence lets us add the n\_{jt} individual variances. Dividing the
resulting variance of the count by n\_{jt}^2 gives
\operatorname{Var}(\hat\pi\_{jt})=\pi\_{jt}(1-\pi\_{jt})/n\_{jt}.

For S001 we substitute the observed proportion for the unknown
probability. Our estimated SE is

\sqrt{\frac{(1/9)(8/9)}{9}} = 0.1048 \quad\text{(approximately)}.

Thus the estimated SE is nearly as large as the estimate itself. It
describes how much the proportion would vary across repeated samples of
nine students. We can draw that variation. Suppose the probability were
exactly 1/9, and imagine many groups of nine students.

``` r

library(sitemix)
library(dplyr)
library(ggplot2)

tibble(eligible = 0:9, probability = dbinom(eligible, 9, prob = 1 / 9)) |>
  ggplot(aes(x = 100 * eligible / 9, y = probability)) +
  geom_col(width = 4, fill = "#0072B2") +
  labs(x = "Eligible among nine students (%)", y = "Probability") +
  theme_minimal()
```

![Bar chart of the probability of each possible percentage among nine
students. No eligible student has probability 0.35, one has 0.39, two
have 0.19, and higher counts are
rare.](m1-statistical-foundations_files/figure-html/repeated-samples-1.png)

About a third of these groups would have no eligible student, and about
one in five would have two, or 22%. The standard deviation of the
percentages is 10.5 points. That is the SE. The fraction eligible among
the nine students we observed is fixed.

## The same nine students in a finite population

Now suppose we have a list of N\_{jt} students and want the fraction
P\_{jt} of students on that list who are eligible. We select n\_{jt}
students by simple random sampling without replacement. Each draw
changes the composition of the remaining pool. The count of eligible
students in the sample has a hypergeometric distribution, and the
[sampling variance of the
count](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/Hypergeometric.html)
divided by n\_{jt}^2 gives

\operatorname{Var}(\hat\pi\_{jt}) = \frac{P\_{jt}(1-P\_{jt})}{n\_{jt}}
\frac{N\_{jt}-n\_{jt}}{N\_{jt}-1}, \qquad N\_{jt}\>1.

The last factor is the finite population correction to the variance
(Cochran, 1977, pp. 51–52). For S001, if the list consists of exactly
the nine students we observed, this factor is zero. We have a census.
There is no sampling uncertainty about the proportion eligible on that
list. At a census sitemix sets both `se_raw` and `se` to zero. There may
still be considerable uncertainty about the proportion eligible in a
future cohort.

Supply the population size N\_{jt} in `fpc`. For example, `fpc = 9`
would describe the census in a call restricted to S001 in 2024. The
number of records alone cannot tell us whether the list is complete.
When we observe only part of the list, P\_{jt} is generally unknown. The
default calculation substitutes the sample proportion for P\_{jt} in the
variance above. For an interior proportion,
`bias_correction = "binomial_bc"` instead uses the sample variance of
the binary outcomes and the factor 1-n\_{jt}/N\_{jt}, as described in
[Binomial standard errors and
transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md).

## Why the default arcsine SE depends only on sample size

Return to the independent draws in (M1.1). On the proportion scale, the
variance depends on the eligibility probability. Consider instead
\theta\_{jt}=g(\pi\_{jt}) with g(p)=\arcsin\sqrt p. For 0\<p\<1, the
derivative is g'(p)=1/(2\sqrt{p(1-p)}). The first-order delta method
(Agresti, 2013, Section 16.1) approximates the variance of
g(\hat\pi\_{jt}) by

\[g'(\pi\_{jt})\]^2\frac{\pi\_{jt}(1-\pi\_{jt})}{n\_{jt}}
=\frac{1}{4n\_{jt}}.

The probability cancels. This gives the default estimate and working SE
in `sitemix`,

\begin{aligned} \hat\theta\_{jt} &= \arcsin\sqrt{\hat\pi\_{jt}}, \\
s\_{jt} &= \frac{1}{2\sqrt{n\_{jt}}}. \end{aligned} \tag{M1.2}

For S001 the estimate is 0.340 and the SE is 1/6, or about 0.167. Both
numbers are on the arcsine square-root scale. Multiplying 0.167 by 100
would give the wrong SE in percentage points.

At finite n\_{jt} the exact variance of the transformed proportion still
depends on \pi\_{jt}. At zero and one the derivative is undefined, so
this argument cannot justify the calculation at either boundary.
Equation (M1.2) assumes no finite population correction, Anscombe
adjustment or `binomial_bc` correction. The [scalar
derivations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
discuss the boundary rules and the optional adjustment based on Anscombe
(1948).

## The estimates for S001

We calculate both versions for S001. The first call leaves `fpc` out.
The second declares that the nine students are the whole population.

``` r

s001 <- prek_sim |>
  filter(site_id == "S001", year == 2024)

sampled <- s001 |>
  sm_estimate(family = "binomial", indicator = "frpm", vjt = TRUE)
complete <- s001 |>
  sm_estimate(family = "binomial", indicator = "frpm", fpc = 9)

bind_rows(
  "independent draws" = sampled,
  "complete list" = complete,
  .id = "assumption"
) |>
  select(assumption, n, theta_raw, se_raw, theta_hat, se)
#> # A tibble: 2 × 6
#>   assumption            n theta_raw se_raw theta_hat    se
#>   <chr>             <int>     <dbl>  <dbl>     <dbl> <dbl>
#> 1 independent draws     9     0.111  0.105     0.340 0.167
#> 2 complete list         9     0.111  0         0.340 0
```

Both rows report one student in nine. In the first, `theta_raw` and
`se_raw` give 11.1% and 10.5 percentage points once we multiply by 100.
The next two columns give the estimate and SE in (M1.2). In the second
row both SEs are zero because nobody is left to sample. The data cannot
tell us which row we want. We have to say whether the question concerns
these nine children or the probability of eligibility at a site like
this one.

We also asked for a covariance matrix with `vjt = TRUE`. With just one
indicator it has a single entry, 1/36, the square of the arcsine SE.

The denominator matters for either calculation. Here all nine records
are complete. When some are missing, [Checking estimates and handling
suppressed
data](https://joonho112.github.io/sitemix/articles/a6-diagnostics-and-suppression.md)
shows how to count the students and sites that remain.

## Estimates and their sampling uncertainty

Suppose we also want to compare eligibility for meals with enrollment in
SNAP at S001. The same child may qualify for meals and be enrolled in
SNAP. The precision of the difference depends on how often these two
events occur together.

### Notation and returned fields

Write k for one of K indicators or categories. The table links the
quantities above to one row of the result. For several published
proportions the denominators can differ, so we write n\_{jt,k}.

| Quantity | Interpretation | Where to find it |
|:---|:---|:---|
| j,t,k | Site, year and indicator or category | `site_id`, `year`, `indicator` |
| C\_{jt,k} | Number with the outcome, between 0 and n\_{jt,k} | From the records or count input `c_jt` or `c_jt_<indicator>` |
| n\_{jt,k} | Students contributing to the proportion | `n` |
| N\_{jt} | Population size for sampling without replacement | `population_size` when `fpc` is supplied |
| \pi\_{jt,k} or P\_{jt,k} | Probability or finite population proportion | Target specified by the analysis |
| \hat\pi\_{jt,k} | Observed proportion and its raw SE | `theta_raw` and `se_raw` |
| \hat\theta\_{jt,k}, s\_{jt,k} | Estimate and SE on the selected scale | `theta_hat` and `se`, with `estimate_scale` |
| V\_{jt} | Positive semidefinite K\times K covariance matrix within a site and year | `V[[i]]` for row `i` when `vjt = TRUE` |

### Match each estimate to its uncertainty

For two proportions, the estimated variance of their difference is

V\_{jt,11}+V\_{jt,22}-2V\_{jt,12},

where V\_{jt,ab} denotes entry (a,b) of a matrix on the proportion
scale. Student records or a count of children with both outcomes allow
us to estimate the covariance V\_{jt,12}. Two marginal counts alone
leave it unknown. The distinction matters even if both denominators
equal nine.

The table describes the matrices before variance smoothing. The selected
scale is the scale of `theta_hat` and `se`, recorded in
`estimate_scale`.

| Input and calculation | Matrix scale | Interpretation |
|:---|:---|:---|
| A, one binary indicator, or D0, one published proportion | Selected (`estimate_scale`) | The single entry is `se^2`. |
| B, overlapping indicators | Raw | Joint counts give the covariances. Each diagonal entry is `se_raw^2`, including the Wilson substitute for a constant indicator. |
| C, mutually exclusive and exhaustive categories | Raw | Interior diagonal entries are `se_raw^2`. A boundary category has a zero row and column even when its scalar Wilson SE is positive. |
| D1, published marginal proportions | Selected (`estimate_scale`) | Diagonal entries are `se^2`. Setting covariances to zero assumes independence for this calculation. |

For the meal and SNAP comparison with student records (B), use
`theta_raw` in the order given by `V[[i]]$indicator_order`. The matrix
stays on the proportion scale even when `theta_hat` is on the arcsine
scale. The [output
guide](https://joonho112.github.io/sitemix/articles/m8-output-contract.md)
describes how to check `V[[i]]$vcov_scale` and the matrix dimensions.

With complete numerators and denominators, D0 and each D1 marginal give
the same scalar estimates and SEs as the corresponding binomial
calculation with matching options. We still need to know how the
publisher sampled the students. When a publisher suppresses a numerator,
the main estimate and SE remain missing. A sensitivity analysis can
supply values under additional assumptions. A bound on a hidden
denominator cannot serve as an observed sample size. Aggregate input
with suppressed rows requires `vjt = FALSE`.

## What a subsequent model adds

How much do eligibility rates vary across sites? The observed
proportions differ in part because we have sampled students within
sites. Under the binomial model, we would expect some variation even if
all sites shared the same eligibility probability.

Fay and Herriot relate direct estimates to underlying area means, taking
the sampling variances as given (Fay & Herriot, 1979, p. 271). On the
proportion scale, we might use `se_raw^2` as the sampling variance. At
S001 this estimate depends on a single eligible student. Treating it as
known ignores its sampling variability.

For a Bayesian analysis, suppose we specify a prior distribution G for
the site parameters and a likelihood for the direct estimates on the
same scale. We might then report the posterior mean

\tilde\theta\_{jt} \\=\\ \mathrm{E}\[\theta\_{jt} \mid \hat\theta\_{jt},
s\_{jt}; G\]. \tag{M1.3}

Fitting this model requires choices about the likelihood and prior
beyond the direct estimation in `sitemix`. The experimental [variance
smoother](https://joonho112.github.io/sitemix/articles/m6-variance-smoothing-theory.md)
models the logarithm of the estimated variance. It leaves the direct
point estimates in place.

### Which uncertainties remain?

If we compare S001 in two years, the within-year matrices tell us
nothing about covariance across years. The same limitation applies to
comparisons across sites. We need information about the sampling design
or additional assumptions to estimate those covariances.

Neither calculation for the nine students accounts for measurement
error, selective participation or a complex sampling design. If some
eligible children are systematically missing from the records, even a
precisely estimated rate for the children observed may describe the full
roster poorly.

## Further derivations

- [Binomial standard errors and
  transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
  for the delta-method calculation, corrections, and student/count
  equivalence.
- [Covariance for overlapping binary
  indicators](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md)
  for the Scenario B extension of V\_{jt}.
- [Understanding returned estimates and
  uncertainty](https://joonho112.github.io/sitemix/articles/m8-output-contract.md)
  for returned fields, scales, and diagnostic conditions.
- [Getting started with site-level
  proportions](https://joonho112.github.io/sitemix/articles/a1-getting-started.md)
  for the first worked estimation example.

## References

Agresti, A. (2013). *Categorical data analysis* (3rd ed.). Wiley.

Anscombe, F. J. (1948). The transformation of Poisson, binomial and
negative-binomial data. *Biometrika*, *35*(3/4), 246–254.
<https://doi.org/10.1093/biomet/35.3-4.246>

Cochran, W. G. (1977). *Sampling techniques* (3rd ed.). John Wiley &
Sons.

Fay, R. E., & Herriot, R. A. (1979). Estimates of income for small
places: An application of James-Stein procedures to census data.
*Journal of the American Statistical Association*, *74*(366), 269–277.
<https://doi.org/10.1080/01621459.1979.10482505>
