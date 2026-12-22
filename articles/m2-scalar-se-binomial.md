# Binomial standard errors and transformations

Abstract

Two sites enroll the same number of students. Why do their estimated
proportions have different standard errors on the probability scale but
the same standard error after the default arcsine transformation? We
derive both calculations and examine what changes at a boundary and
under sampling without replacement.

In 2024, nine students attended each of two sites in the simulated
`prek_sim` data. One student at S001 and two at S007 were eligible for
free or reduced-price meals. The estimated percentages were 11.1% and
22.2%, with standard errors (SEs) of 10.5 and 13.9 percentage points
under a binomial model. On the default arcsine scale, the estimates
still differ, but both SEs are 0.167. What accounts for the agreement?

## What varies across samples?

Fix a site j and a year t. Of n\_{jt}\>0 students with recorded
eligibility, let C\_{jt} be the number eligible. Suppose we could
repeatedly sample n\_{jt} students from the population the site serves.
Conditional on this sample size, assume that the eligibility indicators
are independent Bernoulli variables with the same probability \pi\_{jt}.
Under this independent and identically distributed (IID) model,

C\_{jt} \mid n\_{jt}, \pi\_{jt} \sim \mathrm{Binomial}(n\_{jt},
\pi\_{jt}), \qquad \hat\pi\_{jt}=C\_{jt}/n\_{jt}.

Each indicator contributes \pi\_{jt}(1-\pi\_{jt}) to the variance of the
count. Independence lets us add these variances. Dividing the count by
n\_{jt} divides its variance by n\_{jt}^2, so

\operatorname{Var}(\hat\pi\_{jt}\mid n\_{jt},\pi\_{jt})
=\frac{\pi\_{jt}(1-\pi\_{jt})}{n\_{jt}}.

This variance is exact under the model. The probability \pi\_{jt} is
unknown. For an observed proportion strictly between 0 and 1, the
default calculation substitutes \hat\pi\_{jt} for \pi\_{jt} and takes
the square root. Omitting the site and year subscripts, we have

s\_{\mathrm{raw}} = \sqrt{\frac{\hat\pi(1-\hat\pi)}{n}}.

At S001 this gives \sqrt{(1/9)(8/9)/9}\approx 0.1048 to four decimal
places. At S007 the factor \hat\pi(1-\hat\pi) is larger because 2/9 is
closer to 1/2. The estimated SE rises to 0.1386. If we only wanted to
describe the nine students on each complete roster, we would know both
proportions and have no sampling uncertainty.

### The two estimates in each row

Following [Sampling uncertainty in site-level
proportions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md),
write \theta=g(\pi) for the target on the chosen scale.
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
and
[`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
report the observed proportion and an estimate of \theta. Here are the
default results for our two sites, rounded to four decimal places.

| Returned column | Quantity                                 |   S001 |   S007 |
|:----------------|:-----------------------------------------|-------:|-------:|
| `n`             | Students with observed eligibility, n    |      9 |      9 |
| `theta_raw`     | Observed proportion, \hat\pi=C/n         | 0.1111 | 0.2222 |
| `se_raw`        | SE of the proportion, s\_{\mathrm{raw}}  | 0.1048 | 0.1386 |
| `theta_hat`     | Estimate on `estimate_scale`, \hat\theta | 0.3398 | 0.4909 |
| `se`            | SE on `estimate_scale`, s                | 0.1667 | 0.1667 |

Keep `theta_raw` with `se_raw`, or `theta_hat` with `se`. Here
`estimate_scale` is `"arcsine"`. For a percentage, multiply both
`theta_raw` and `se_raw` by 100. With `vst = "none"`, g(p)=p, so
`theta_hat = theta_raw` and `se = se_raw`. The SE on this scale depends
on the estimated proportion as well as the sample size. See [Estimating
proportions for a binary
indicator](https://joonho112.github.io/sitemix/articles/a3-scenario-binomial.md)
for the corresponding R calls.

## How the transformation changes the standard error

For now assume independent draws, `fpc = NULL`,
`bias_correction = NULL`, and `anscombe = FALSE`. If g is differentiable
at a fixed interior probability 0\<\pi\<1, the delta method approximates
the change in g by the slope at \pi times the change in the proportion,

g(\hat\pi)-g(\pi) \approx g'(\pi)(\hat\pi-\pi).

The variance of the linear approximation gives the first-order variance
on the transformed scale as n grows,

\[g'(\pi)\]^2\frac{\pi(1-\pi)}{n}.

For the working SE, we evaluate the absolute slope at the observed
proportion and multiply by s\_{\mathrm{raw}}. This step requires
0\<\hat\pi\<1. With few students or a rare outcome, the slope can change
appreciably over the likely range of \hat\pi. A finite SE alone tells us
little about the quality of the approximation.

### Why the arcsine SE agrees across sites

The default `vst = "arcsine"` uses g(p)=\arcsin\sqrt p. Its slope is

g'(p) = \frac{1}{2\sqrt{p(1-p)}}.

The slope is steeper at 1/9 than at 2/9. It offsets the smaller raw SE
at S001 exactly in the first-order calculation,

s = \frac{1}{2\sqrt{\hat\pi(1-\hat\pi)}}
\sqrt{\frac{\hat\pi(1-\hat\pi)}{n}} = \frac{1}{2\sqrt n}. \tag{M2.1}

Both sites thus have s=1/6. For the delta method, see Agresti (2013,
Section 16.1).

For finite n, the variance of \arcsin\sqrt{C/n} generally differs from
1/(4n). [Below](#how-good-is-the-approximation) we calculate by how
much. At \hat\pi=0 or 1 the derivative is undefined. By convention
sitemix still uses the right side of (M2.1) at those endpoints and
calculates `se_raw` separately.

### Why the logit SE differs

For `vst = "logit"`, g(p)=\log\\p/(1-p)\\ and g'(p)=1/\\p(1-p)\\. One
factor of \hat\pi(1-\hat\pi) remains in the denominator of the working
variance, giving

s=\frac{1}{\sqrt{n\hat\pi(1-\hat\pi)}}. \tag{M2.2}

At S001 the estimated log odds are \log(1/8)\approx -2.079 with SE
1.061. At S007 the SE falls to 0.802. Thus, for these sites the ordering
of the SEs reverses when we move from proportions to log odds.

To see the whole pattern, take nine students and let the number eligible
run from zero to nine.

``` r

library(sitemix)
library(dplyr)
library(ggplot2)

nine <- tibble(
  site_id = paste(0:9, "of 9"),
  year = 2024,
  n_jt = 9,
  c_jt_frpm = 0:9
)

se_for <- function(data, scale) {
  sm_estimate_from_counts(
    data, family = "binomial", indicator = "frpm", vst = scale
  )
}

scales <- bind_rows(
  "Proportion" = se_for(nine, "none"),
  "Arcsine square root" = se_for(nine, "arcsine"),
  "Log odds" = nine |> filter(between(c_jt_frpm, 1, 8)) |> se_for("logit"),
  .id = "scale"
) |>
  mutate(
    scale = factor(scale, c("Proportion", "Arcsine square root", "Log odds")),
    boundary = theta_raw %in% c(0, 1)
  )
```

With zero or nine eligible students the log odds are not defined, so we
leave those two rows out for that scale.

``` r

ggplot(scales, aes(x = 100 * theta_raw, y = se, shape = boundary)) +
  geom_point(size = 2, colour = "#0072B2") +
  facet_wrap(~scale, scales = "free_y") +
  expand_limits(y = 0) +
  scale_shape_manual(
    values = c(16, 1), labels = c("1 to 8 students", "0 or 9 students")
  ) +
  labs(x = "Observed proportion (%)", y = "Standard error", shape = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
```

![Three panels of standard errors for zero to nine eligible students
among nine. The proportion SE rises to 0.166 in the middle, the arcsine
SE is 0.167 throughout, and the logit SE is lowest in the middle at
0.67.](m2-scalar-se-binomial_files/figure-html/three-scales-1.png)

The three vertical axes have different units, so compare the shapes and
not the heights. S001 is the filled circle at 11% and S007 the next one
to the right. The SE of the proportion is largest near 50%, the SE of
the log odds is smallest there, and the arcsine SE stays at 1/6. The
open circles need a separate rule. At 0% and 100% the formula for the
proportion gives zero, and the package substitutes the value described
[below](#what-if-all-ten-students-have-the-same-outcome).

The logit does not stabilize the variance. Even when 0\<\pi\<1, an
all-zero or all-one sample has positive probability at finite n.
Equation (M2.2) describes a local approximation for interior
observations. A logit call requires both outcomes in every retained
site-year. If any observed proportion is 0 or 1, the point
transformation itself is undefined and the call raises
`sitemix_error_estimate_var_method`.

### How good is the approximation?

Under the binomial model we can check (M2.1) without simulation. For a
given \pi, the count takes the values 0,\ldots,n with known
probabilities, and so we can calculate the exact standard deviation of
\arcsin\sqrt{C/n}. We divide it by 1/(2\sqrt n).

``` r

exact <- tibble(n = c(9, 36, 144)) |>
  cross_join(tibble(prob = seq(0.01, 0.99, by = 0.01))) |>
  reframe(
    count = 0:n,
    weight = dbinom(count, n, prob),
    y = asin(sqrt(count / n)),
    .by = c(n, prob)
  ) |>
  summarise(
    exact_sd = sqrt(sum(weight * y^2) - sum(weight * y)^2),
    ratio = exact_sd * 2 * sqrt(first(n)),
    .by = c(n, prob)
  )

ggplot(exact, aes(x = 100 * prob, y = ratio, linetype = factor(n))) +
  geom_hline(yintercept = 1, colour = "grey60") +
  geom_line(colour = "#0072B2") +
  labs(
    x = "Probability of eligibility (%)",
    y = "Exact SD / working SE",
    linetype = "Students"
  ) +
  theme_minimal()
```

![Exact standard deviation divided by the working SE against the
probability, for 9, 36 and 144 students. The ratio is near 1 in the
middle, reaches 1.3 near 12 and 88 percent with nine students, and drops
below 1 at the
extremes.](m2-scalar-se-binomial_files/figure-html/exact-arcsine-1.png)

A ratio of one means that the working SE is right. With nine students
and a probability near 50% the exact standard deviation is about 8%
larger. Near 12% it is 30% larger, and it falls below the working SE
only when the outcome is very rare or nearly universal. With 144
students the ratio is within 5% of one unless the probability is within
about four points of 0% or 100%. If the probability at S001 is near the
observed 11%, the exact standard deviation is about 0.215, and the
reported SE of 0.167 is too small.

### Adjusting the arcsine transformation

With small counts, adding the same amount to both counts moves the
proportion toward 1/2. For `vst = "arcsine", anscombe = TRUE`, sitemix
adds 3/8 to the number with the outcome and 3/8 to the number without it
before taking the arcsine square root (Anscombe, 1948). The adjusted
calculation is

\tilde\pi=\frac{C+3/8}{n+3/4}, \qquad
\hat\theta=\arcsin\sqrt{\tilde\pi}.

The package records `estimate_scale = "arcsine_anscombe"` and retains
`theta_raw = C/n`. For the working SE without a finite-population
correction (FPC), it uses

n\_{\mathrm{eff}} = n+1/2, \qquad s =
\frac{1}{2\sqrt{n\_{\mathrm{eff}}}}.

Suppose none of ten students has the outcome. We observe 0/10. The point
calculation uses 0.375/10.75, giving `theta_hat` of 0.18788. The SE
calculation uses `n_eff = 10.5`, giving `se` of 0.15430. The adjustment
leaves the number of students at ten. This example illustrates the two
denominators. The large-sample argument gives no assurance of accuracy
for a zero count in a sample this small.

`anscombe = TRUE` requires the arcsine scale. It cannot be combined with
`bias_correction = "binomial_bc"` or
`boundary_method = "agresti_coull"`.

## Do we need the individual records?

For a single indicator, the calculations above depend on C and n. We can
therefore reproduce the estimates from the site counts if we retain the
same students, make the same exclusions for missing values, and use the
same indicator order and estimation options. We compare the two inputs
for all 50 sites in 2024.

``` r

from_records <- prek_sim |>
  filter(year == 2024) |>
  sm_estimate(family = "binomial", indicator = "frpm")

from_counts <- system.file(
  "extdata", "prek_sim_counts.rds", package = "sitemix"
) |>
  readRDS() |>
  filter(year == 2024) |>
  select(site_id, year, n_jt, c_jt_frpm) |>
  sm_estimate_from_counts(family = "binomial", indicator = "frpm")

inner_join(
  as_tibble(from_records), as_tibble(from_counts),
  by = c("site_id", "year", "indicator", "n"),
  suffix = c("", "_counts")
) |>
  summarise(
    sites = n(),
    estimate_gap = max(abs(theta_hat - theta_hat_counts)),
    se_gap = max(abs(se - se_counts))
  )
#> # A tibble: 1 × 3
#>   sites estimate_gap se_gap
#>   <int>        <dbl>  <dbl>
#> 1    50            0      0
```

The join keeps a site only if both inputs have it with the same
denominator. All 50 match, and the estimates and SEs are identical.
Every one of these sites had students in both eligibility groups. To
study what happens when a count is zero, we need a different example.

## What if all ten students have the same outcome?

Consider two more sites, each with ten students. At A all ten have the
outcome. At B five do. Under independent sampling, the observed
proportion at B gives a raw SE of \sqrt{0.5(1-0.5)/10}\approx 0.1581 to
four decimal places. At A the same calculation gives zero. Yet ten
successes are possible for any positive population probability.

The argument `boundary_method` determines how sitemix calculates
`se_raw` when C=0 or C=n.

``` r

ten <- tibble(site_id = c("A", "B"), year = 2024, n_jt = 10, c_jt_y = c(10, 5))

estimate_y <- function(method) {
  sm_estimate_from_counts(
    ten, family = "binomial", indicator = "y", boundary_method = method
  )
}

bind_rows(
  none = estimate_y("none"),
  wilson_floor = estimate_y("wilson_floor"),
  agresti_coull = estimate_y("agresti_coull"),
  .id = "boundary_method"
) |>
  select(boundary_method, site_id, theta_raw, se_raw, theta_hat, se) |>
  arrange(site_id)
#> # A tibble: 6 × 6
#>   boundary_method site_id theta_raw se_raw theta_hat    se
#>   <chr>           <chr>       <dbl>  <dbl>     <dbl> <dbl>
#> 1 none            A             1   0          1.57  0.158
#> 2 wilson_floor    A             1   0.0708     1.57  0.158
#> 3 agresti_coull   A             1   0.0929     1.57  0.158
#> 4 none            B             0.5 0.158      0.785 0.158
#> 5 wilson_floor    B             0.5 0.158      0.785 0.158
#> 6 agresti_coull   B             0.5 0.158      0.785 0.158
```

The estimate stays at C/n under all three rules, and the choice has no
effect on an interior observation such as B. At A the SE is 0, 0.071 or
0.093.

### What the Wilson calculation supplies

Let p=\hat\pi and let z=\Phi^{-1}(0.975) be the 97.5th percentile of the
standard normal distribution. Inverting the score inequality gives the
Wilson interval (Wilson, 1927, p. 209). We write z for the multiplier
Wilson denoted by \lambda. The interval center c_W and half-width z s_W
are given by

c_W=\frac{p+z^2/(2n)}{1+z^2/n}, \qquad s_W(p,n)=
\frac{\sqrt{p(1-p)/n+z^2/(4n^2)}}{1+z^2/n}.

At either endpoint, p(1-p)=0, so the interval half-width divided by z
simplifies to z/\\2(n+z^2)\\. With the default
`boundary_method = "wilson_floor"`, sitemix uses this quantity for the
raw SE at the endpoints only. At A, the result is 0.07080, labeled
`wilson_boundary_surrogate` on raw output.

The distinction between a surrogate SE and the interval matters here.
The Wilson center for A is about 0.861. The reported estimate is 1.
Centering a symmetric interval at 1 using the reported SE would take its
upper endpoint above 1. It would neither reproduce the Wilson interval
nor inherit its coverage properties.

### The adjusted Wald alternative

For an approximate 95% interval, Agresti & Coull (1998) discuss adding
two successes and two failures. The resulting proportion is (C+2)/(n+4),
and the Wald interval uses the adjusted counts. With
`boundary_method = "agresti_coull"`, sitemix uses a related calculation
that adds z^2 observations, about 3.84 in total. Writing u for the
adjusted proportion in this calculation gives

\tilde n=n+z^2,\qquad u=\frac{C+z^2/2}{\tilde n},\qquad
s\_{AC}=\sqrt{\frac{u(1-u)}{\tilde n}}.

The raw SE at A is now 0.09292, labeled
`agresti_coull_boundary_surrogate` on raw output. The estimate is
still 1. Here too the SE alone cannot recover the original interval.
When any retained proportion is 0 or 1, this option requires
`vjt = FALSE`, even for a single indicator. With only interior
proportions, the option leaves the variance unchanged and permits matrix
output.

### How the boundary affects the other scales

With `boundary_method = "none"`, A keeps its zero raw plug-in SE. In the
last column of the table, however, A and B both have `se` of
1/(2\sqrt{10}), about 0.1581, under all three boundary rules. At A the
package extends (M2.1) to the endpoint by convention.

No choice of raw SE can make the log odds at A finite. We can ask for
the logit at B alone.

``` r

ten |>
  filter(site_id == "B") |>
  sm_estimate_from_counts(
    family = "binomial", indicator = "y", vst = "logit"
  ) |>
  select(site_id, theta_raw, se_raw, theta_hat, se)
#> # A tibble: 1 × 5
#>   site_id theta_raw se_raw theta_hat    se
#>   <chr>       <dbl>  <dbl>     <dbl> <dbl>
#> 1 B             0.5  0.158         0 0.632
```

At B the odds are one, the log odds are zero, and (M2.2) gives an SE of
0.6325. If we include A, the call stops with an error. To keep both
sites, we can report proportions or use the arcsine transformation.

## Sampling from a fixed roster

Now suppose we select eight students by simple random sampling without
replacement from a roster of 20 at site F. Three of the eight have the
outcome. The estimate of the proportion on this roster is 3/8. What
changes when we account for the fact that we observed 40% of the roster?

Let N denote the number on the roster, n the number sampled, and \pi the
proportion with the outcome among all N students. The count now has a
hypergeometric distribution. For N\>1,

\operatorname{Var}(\hat\pi) = \frac{\pi(1-\pi)}{n}\frac{N-n}{N-1}.

Observing a student with the outcome reduces the proportion with the
outcome among those left to draw. This dependence reduces the variance
relative to independent sampling when n\>1 and 0\<\pi\<1. See Cochran
(1977), Section 3.2, and the [R documentation for the hypergeometric
distribution](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/Hypergeometric.html).

Supply the population size in `fpc`. At F we use `fpc = 20`. Each
site-year needs a known whole number N\ge n. If the population size
differs across sites or years, supply one value per input row, repeating
the same value within a site and year.

### Why there are two variance multipliers

The default calculation substitutes \hat\pi for \pi. Write the
finite-population variance multiplier as

q=\begin{cases} 0, & N=n,\\ (N-n)/(N-1), & N\>n. \end{cases}

For an interior proportion, the raw plug-in variance is
\hat\pi(1-\hat\pi)q/n. The corresponding arcsine and logit SEs are
(M2.1) and (M2.2) multiplied by \sqrt q. At F, q=12/19. The raw variance
estimate is 0.01850 and the arcsine SE is 0.14049.

Why might we change this calculation? Under independent sampling,
E\\\hat\pi(1-\hat\pi)\\=(1-1/n)\pi(1-\pi). This follows by subtracting
the variance of \hat\pi from \pi(1-\pi). The plug-in variance thus tends
to be too small. With `bias_correction = "binomial_bc"`, sitemix uses
n-1 in place of n for interior proportions. Without an FPC the resulting
SEs are

\begin{aligned} s\_{\mathrm{raw,bc}} &=
\sqrt{\frac{\hat\pi(1-\hat\pi)}{n-1}}, \\ s\_{\mathrm{asin,bc}} &=
\frac{1}{2\sqrt{n-1}}, \\ s\_{\mathrm{logit,bc}} &=
\frac{1}{\sqrt{(n-1)\hat\pi(1-\hat\pi)}}. \end{aligned}

For sampling without replacement, consider the sample variance of the
binary outcomes, s_Y^2=n\hat\pi(1-\hat\pi)/(n-1). Substituting it in the
usual design-based estimator gives

\widehat{\operatorname{Var}}\_{\mathrm{design}}(\hat\pi) =
\left(1-\frac{n}{N}\right)\frac{s_Y^2}{n} =
\frac{\hat\pi(1-\hat\pi)}{n-1}\frac{N-n}{N}.

Thus each corrected interior SE above takes the multiplier
\sqrt{(N-n)/N}. At F, the variance multiplier falls from 12/19 to 12/20,
but the denominator in the baseline variance also falls, from 8 to 7.
The estimated raw variance rises to 0.02009 and the arcsine SE rises to
0.14639.

``` r

roster <- tibble(site_id = "F", year = 2024, n_jt = 8, c_jt_y = 3)

plug_in <- sm_estimate_from_counts(
  roster, family = "binomial", indicator = "y", fpc = 20
)
corrected <- sm_estimate_from_counts(
  roster, family = "binomial", indicator = "y", fpc = 20,
  bias_correction = "binomial_bc"
)

bind_rows("plug-in" = plug_in, "n - 1" = corrected, .id = "variance") |>
  select(variance, theta_raw, se_raw, se, n_eff, variance_multiplier_applied)
#> # A tibble: 2 × 6
#>   variance theta_raw se_raw    se n_eff variance_multiplier_applied
#>   <chr>        <dbl>  <dbl> <dbl> <dbl>                       <dbl>
#> 1 plug-in      0.375  0.136 0.140     8                       0.632
#> 2 n - 1        0.375  0.142 0.146     8                       0.6
```

The proportion is the same and both SEs are a little larger in the
second row. Both rows have `n_eff = 8`. The column
`fpc_variance_multiplier` records q in both, while
`variance_multiplier_applied` gives the multiplier actually used with
the selected `variance_rule`. `fpc_se_multiplier` and
`se_multiplier_applied` give their respective square roots. The columns
`sampling_design`, `population_size`, and `sampling_fraction` describe
the sample. The FPC changes neither point estimate nor `n_eff`.

### Boundary counts under sampling without replacement

The corrected formulas require n\>1. At either boundary, sitemix retains
the selected raw SE rule and multiplies its result by \sqrt q, even when
`binomial_bc` is requested. The unadjusted arcsine SE is then \sqrt
q/(2\sqrt n). A single student necessarily gives a boundary count, so
the calculation for one indicator never divides by n-1 in that case. For
overlapping indicators (B) or mutually exclusive categories (C), a
separate correction applies to the whole covariance matrix and requires
n\>1 except at a census.

The usual design variance estimator is unbiased when averaged over all
possible samples under the design. Replacing the estimate at the
boundaries changes that procedure. Similarly, multiplying a Wilson or
adjusted Wald surrogate by \sqrt q gives no guarantee about interval
coverage under sampling without replacement.

### What changes at a census?

Return to the sample of ten students with no observed cases. Take N=20
first. Then q=10/19. The Wilson raw SE is 0.07080\sqrt{10/19}\approx
0.05136. For the Anscombe adjustment, the transformed variance is
q/\\4(n+1/2)\\. We use the actual sample size of ten in q and 10.5 in
the SE calculation.

``` r

none_of_ten <- tibble(
  site_id = c("half of the roster", "whole roster"),
  year = 2024, n_jt = 10, c_jt_y = 0
)

sm_estimate_from_counts(
  none_of_ten, family = "binomial", indicator = "y",
  anscombe = TRUE, fpc = c(20, 10)
) |>
  select(site_id, population_size, theta_raw, se_raw, theta_hat, se)
#> # A tibble: 2 × 6
#>   site_id            population_size theta_raw se_raw theta_hat    se
#>   <chr>                        <dbl>     <dbl>  <dbl>     <dbl> <dbl>
#> 1 half of the roster              20         0 0.0514     0.188 0.112
#> 2 whole roster                    10         0 0          0.188 0
```

Changing only N from 20 to 10 takes the transformed SE from 0.11194 to
zero. At a census we have observed everyone in the declared population.
This is why the sampling SE vanishes, even in a population of one, where
the explicit census rule avoids 0/0. A zero raw plug-in SE under
independent sampling gives us no such assurance. Neither calculation
accounts for measurement error.

In both rows `theta_raw` is zero and the adjusted `theta_hat` is
0.18788. The adjustment moves the point even at a census. A zero-width
interval around 0.18788 would exclude the ordinary arcsine transform of
the census proportion, which is zero. Use `theta_raw` for the proportion
itself or `anscombe = FALSE` for its ordinary arcsine transform. The
logit remains undefined at a boundary, even at a census.

## Which calculation does the output describe?

For each direct estimate, `var_method` describes `se` on
`estimate_scale`. For instance, site A can have an arcsine SE labeled
`arcsine_vst` and a Wilson surrogate in `se_raw`. Requesting a bias
correction need not change any boundary label. For published counts,
[Sampling uncertainty from published
aggregates](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md)
explains the last two entries in the table.

| `var_method` | Calculation |
|:---|:---|
| `arcsine_vst` | Unadjusted arcsine working SE |
| `arcsine_delta_binomial_bc` | Interior arcsine SE with `binomial_bc` |
| `arcsine_anscombe` | Anscombe-adjusted arcsine SE |
| `logit_delta` | Interior logit SE without `binomial_bc` |
| `logit_delta_binomial_bc` | Interior logit SE with `binomial_bc` |
| `binomial` | Raw plug-in SE, including a boundary with `boundary_method = "none"` |
| `binomial_bc` | Interior raw SE with `binomial_bc` |
| `wilson_boundary_surrogate` | Wilson-derived raw boundary SE |
| `agresti_coull_boundary_surrogate` | Agresti–Coull-derived raw boundary SE |
| `suppressed_drop` | Aggregate value retained as unavailable |
| `suppression_sensitivity` | Separate sensitivity result with missing main estimate and SE fields |

When `vjt = TRUE`, the associated `sm_vcov` records the raw correction
in `scalar_correction_rule`. See
[`?sm_vcov`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
for covariance scales and calculation labels. For one indicator the
single entry of the matrix is `se^2`.

A small sample can limit the accuracy of these approximations. The
sample-size flags leave the estimates and their SEs in place.
[Estimating proportions for a binary
indicator](https://joonho112.github.io/sitemix/articles/a3-scenario-binomial.md)
shows the flags alongside the estimates and compares the scales. For
several indicators recorded on the same students, see [Covariance for
overlapping binary
indicators](https://joonho112.github.io/sitemix/articles/m3-multivariate-sur-covariance.md).
If only marginal counts are available, see [Sampling uncertainty from
published
aggregates](https://joonho112.github.io/sitemix/articles/m5-aggregate-engines.md).

## References

Agresti, A. (2013). *Categorical data analysis* (3rd ed.). Wiley.

Agresti, A., & Coull, B. A. (1998). Approximate is better than “exact”
for interval estimation of binomial proportions. *The American
Statistician*, *52*(2), 119–126.
<https://doi.org/10.1080/00031305.1998.10480550>

Anscombe, F. J. (1948). The transformation of Poisson, binomial and
negative-binomial data. *Biometrika*, *35*(3/4), 246–254.
<https://doi.org/10.1093/biomet/35.3-4.246>

Cochran, W. G. (1977). *Sampling techniques* (3rd ed.). John Wiley &
Sons.

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, *22*(158), 209–212.
<https://doi.org/10.1080/01621459.1927.10502953>
