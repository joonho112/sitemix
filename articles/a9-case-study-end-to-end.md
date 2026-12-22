# A complete analysis with simulated pre-kindergarten data

Abstract

Two sites have the same proportion of students eligible for free or
reduced-price meals. One site has three times as many students as the
other. We examine how sampling uncertainty affects a comparison of these
sites, then prepare a table and a methods paragraph for reporting
results from 50 simulated sites.

At two pre-kindergarten sites in 2024, 58.3% of the students were
eligible for free or reduced-price meals (FRPM). At one site that meant
7 of 12 students. At the other it meant 21 of 36. How much precision do
we lose at the smaller site? And how might the two sites compare with
the other 48 if we take that loss into account?

The students and sites in `prek_sim` are simulated. The variable `frpm`
records eligibility, and we cannot tell from it who received meals.

## Which year are we describing?

We select 2024 to compare our estimates with the examples in Lee &
Hooper (2026).

``` r

library(sitemix)
library(dplyr)
library(ggplot2)

students <- prek_sim |>
  filter(year == 2024)

site_sizes <- prek_sim |>
  count(site_id, year)

site_sizes |>
  summarise(sites = n(), students = sum(n), median_n = median(n), .by = year)
#> # A tibble: 5 × 4
#>    year sites students median_n
#>   <int> <int>    <int>    <dbl>
#> 1  2021    50     1589     23.5
#> 2  2022    50     1581     23.5
#> 3  2023    50     1524     25.5
#> 4  2024    50     1544     23.5
#> 5  2025    50     1607     25

median(site_sizes$n)
#> [1] 24
```

In 2024 there are 1,544 students in 50 sites. The two middle site sizes
are 23 and 24, so the median is **23.5 students**. If we count each site
in each year, 2021 through 2025, the median of the 250 site sizes is
**24**. When we report a median we should say which of these it is.

## How precisely can we estimate eligibility at each site?

We assume that the outcomes of the students at a site are independent
and share one probability of eligibility. That is the binomial model. If
we wanted only the proportion among the students on a complete roster,
we could report that fraction with no sampling uncertainty.

``` r

est <- sm_estimate(students, family = "binomial", indicator = "frpm")

sm_plot_estimates(est, site_id = c("S031", "S037"), se_bars = TRUE)
```

![Dot plot for two sites. S031 with 12 students and S037 with 36 both
have an estimate of 58.3%. The standard errors are 14.2 and 8.2
percentage points, and bars of one standard error on each side are
shorter at
S037.](a9-case-study-end-to-end_files/figure-html/estimate-1.png)

The two sites are S031 and S037. The standard error (SE) is \sqrt{\hat
p(1-\hat p)/n}, which gives 14.2 percentage points for 12 students and
8.2 for 36. The proportion is the same, and with three times as many
students the SE is smaller by a factor of \sqrt 3.

### Is 2024 a typical year?

The same sites have records for the other years. We estimate each year
separately.

``` r

all_years <- sm_estimate(prek_sim, family = "binomial", indicator = "frpm")

sm_plot_trends(all_years, site_id = c("S031", "S037"))
```

![Estimates and standard errors for S031 and S037 by year from 2021 to
2025. The percentage at S031 is 60, 40, 36.4, 58.3 and 12.5. At S037 it
is 41.7, 51.4, 32.1, 58.3 and 46.9. Standard errors are 12 to 15
percentage points at S031 and 8 to 9 at
S037.](a9-case-study-end-to-end_files/figure-html/all-years-1.png)

The two sites had the same percentage in 2024 only. At S031 it falls
from 58.3% to 12.5% a year later, with 12 students and then 8. At S037
it stays between 32.1% and 58.3%. We expect larger swings at the smaller
site even if the two probabilities never change, because its SEs are
larger.

The SE at S031 is smallest in 2025, 11.7 percentage points, although the
site had its fewest students that year. The formula gives a small SE
when the observed proportion is near zero, and with one eligible student
among eight we should not put much trust in it. The rest of the analysis
uses 2024.

### Which records contributed?

``` r

check <- sm_diagnose(est, verbose = FALSE)

check |>
  select(n_original_input, n_original_complete,
         n_flag_small_n, n_flag_below_accountability) |>
  glimpse()
#> Rows: 1
#> Columns: 4
#> $ n_original_input            <int> 1544
#> $ n_original_complete         <int> 1544
#> $ n_flag_small_n              <int> 4
#> $ n_flag_below_accountability <int> 33
```

All 1,544 students have recorded eligibility. Four sites have fewer than
10 students and 33 have fewer than 30. The four are among the 33. We
retain all 50 sites. For real data we would first review the rules for
publishing such a table.

## Do we get the published values?

The article used sitemix 0.3.1. It reports the estimates for S001 and
the covariance of FRPM and SNAP enrollment at two sites. We calculate
the same quantities.

``` r

est |>
  filter(site_id == "S001") |>
  select(n, theta_raw, se_raw, theta_hat, se)
#> # A tibble: 1 × 5
#>       n theta_raw se_raw theta_hat    se
#>   <int>     <dbl>  <dbl>     <dbl> <dbl>
#> 1     9     0.111  0.105     0.340 0.167

joint <- sm_estimate(
  students,
  family = "multivariate",
  indicators = c("frpm", "snap", "wic", "tanf"),
  vjt = TRUE
)

joint |>
  filter(site_id %in% c("S001", "S028")) |>
  summarise(
    n = first(n),
    covariance = as.matrix(V[[1]])["frpm", "snap"],
    .by = site_id
  )
#> # A tibble: 2 × 3
#>   site_id     n covariance
#>   <chr>   <int>      <dbl>
#> 1 S001        9   -0.00274
#> 2 S028       26    0.00330
```

| Quantity | Article and archive (0.3.1) | This analysis (1.0.0) |
|:---|---:|---:|
| Median site size, 2024 | 23.5 | 23.5 |
| Median site size, 2021–2025 | 24 | 24 |
| S001 proportion (SE) | 0.111 (0.105) | 0.111 (0.105) |
| S001 arcsine estimate (SE) | 0.340 (0.167) | 0.340 (0.167) |
| S001 covariance | −0.002743 | −0.002743 |
| S028 covariance | 0.003300 | 0.003300 |

The median for five years comes from the reproduction materials and the
other values from the article. All agree.

The covariances have opposite signs. At S001 neither of the two students
enrolled in SNAP was eligible for meals. At S028, 14 of the 17 enrolled
students were. [Choosing an input
format](https://joonho112.github.io/sitemix/articles/a2-input-formats.md)
works through the calculation for S028.

## How much does the ordering change?

The article also illustrates an empirical Bayes analysis, which sitemix
does not provide. We repeat it here with the arcsine estimates and their
SEs. The true values at the sites are treated as independent draws from
a normal distribution. Given its true value, each estimate is
approximately normal with variance `se^2`. For small sites [this
approximation is
rough](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.html#how-good-is-the-approximation).

We estimate the variance between sites, `tau2`, by subtracting the
average sampling variance from the variance of the 50 estimates. The
common mean `mu` weights each site by its inverse total variance. Each
site’s estimate then moves toward `mu`. Of two sites with the same
estimate, the one with the larger SE moves farther.

``` r

ranks <- est |>
  arrange(site_id) |>
  mutate(
    tau2 = max(0, var(theta_hat) - mean(se^2)),
    mu = weighted.mean(theta_hat, 1 / (tau2 + se^2)),
    own_weight = tau2 / (tau2 + se^2),
    pooled = mu + own_weight * (theta_hat - mu),
    before = min_rank(desc(theta_raw)),
    after = min_rank(desc(pooled))
  )

two_sites <- ranks |>
  filter(site_id %in% c("S031", "S037"))

ggplot(ranks, aes(x = 100 * theta_raw, y = 100 * sin(pooled)^2)) +
  geom_abline(linetype = "dashed") +
  geom_point(aes(size = n), alpha = 0.4) +
  geom_point(
    aes(size = n), data = two_sites,
    colour = "#D55E00", show.legend = FALSE
  ) +
  geom_label(aes(label = site_id), data = two_sites, nudge_y = c(-3.5, 4)) +
  labs(
    subtitle = "Eligible for free or reduced-price meals, 2024",
    x = "Observed proportion (%)",
    y = "After partial pooling (%)",
    size = "Students"
  ) +
  theme_minimal()
```

![Scatterplot of 50 sites with the observed proportion across and the
partially pooled proportion up. A dashed line marks equal values. Points
with low proportions lie above the line and points with high proportions
below it. S031 and S037 share an observed 58.3%. S031 lies farther below
the
line.](a9-case-study-end-to-end_files/figure-html/illustrative-rank-1.png)

On the dashed line nothing changes. Sites above the common mean, about
43%, move down and sites below it move up. How far a site moves depends
on its distance from the mean and on its SE. S031 and S037 start at the
same 58.3%. The weight on the site’s own estimate is 0.50 at S031 and
0.75 at S037, so S031 moves farther.

``` r

ranks |>
  filter(site_id %in% c("S001", "S014", "S031", "S037")) |>
  select(site_id, n, own_weight, before, after)
#> # A tibble: 4 × 5
#>   site_id     n own_weight before after
#>   <chr>   <int>      <dbl>  <int> <int>
#> 1 S001        9      0.426     50    45
#> 2 S014       14      0.536     10    14
#> 3 S031       12      0.498      8    13
#> 4 S037       36      0.748      8     8
```

S031 and S037 are tied for eighth place before pooling. Afterwards S037
is still eighth and S031 is 13th. Eight of the ten highest sites stay in
the top ten. The other site to leave is S014. No site moves more than
five places, and S001 and S031 both do.

These are ranks of point estimates. They give neither the probability
that a site belongs in the top ten nor a test of a difference between
two sites. The inverse transformation \sin^2(x) of a posterior mean also
differs in general from the posterior mean of the proportion.

## Would smoothing the variances change the SEs?

No. On the arcsine scale the SE is 1/(2\sqrt n) at every site, so a line
fitted to the logarithms reproduces it exactly. This tells us nothing
about precision. [Variance smoothing and Fréchet sensitivity
analysis](https://joonho112.github.io/sitemix/articles/a7-variance-smoothing-and-frechet.md)
shows what happens to the SEs of the proportions themselves. A small
enrollment alone gives us little reason to replace an SE.

## Prepare a table for another analysis

A reader should be able to recover each percentage and its SE. An
analyst needs the transformed estimate and its SE. We keep both pairs,
with the scale and method that identify them, and the flags.

``` r

analysis_input <- est |>
  as.data.frame() |>
  select(
    unit_id = site_id, year, indicator, n,
    estimate = theta_hat, std_error = se, estimate_scale, var_method,
    proportion = theta_raw, se_raw,
    starts_with("flag_")
  )

glimpse(analysis_input)
#> Rows: 50
#> Columns: 14
#> $ unit_id                   <chr> "S001", "S002", "S003", "S004", "S005", "S00…
#> $ year                      <int> 2024, 2024, 2024, 2024, 2024, 2024, 2024, 20…
#> $ indicator                 <chr> "frpm", "frpm", "frpm", "frpm", "frpm", "frp…
#> $ n                         <int> 9, 10, 8, 14, 8, 11, 9, 10, 17, 23, 12, 12, …
#> $ estimate                  <dbl> 0.3398369, 1.1071487, 0.7853982, 0.7137244, …
#> $ std_error                 <dbl> 0.16666667, 0.15811388, 0.17677670, 0.133630…
#> $ estimate_scale            <chr> "arcsine", "arcsine", "arcsine", "arcsine", …
#> $ var_method                <chr> "arcsine_vst", "arcsine_vst", "arcsine_vst",…
#> $ proportion                <dbl> 0.1111111, 0.8000000, 0.5000000, 0.4285714, …
#> $ se_raw                    <dbl> 0.10475656, 0.12649111, 0.17677670, 0.132260…
#> $ flag_small_n              <lgl> TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE,…
#> $ flag_zero_cell            <lgl> FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FA…
#> $ flag_suppressed           <lgl> FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FA…
#> $ flag_below_accountability <lgl> TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TR…
```

For a report, multiply `proportion` and `se_raw` by 100. For a model on
the arcsine scale, use `estimate` with `std_error`. The table contains
no pooled estimates and no covariance matrices. Keep `joint` for
comparisons of two indicators, as in [Using estimates and covariance
matrices in further
analyses](https://joonho112.github.io/sitemix/articles/a8-downstream-workflows.md).

## Report the analysis

We would describe the estimates as follows.

> We estimated the proportion of students eligible for free or
> reduced-price meals at each of 50 simulated pre-kindergarten sites in
> 2024 using sitemix 1.0.0 (Lee, 2026). We used the simulated enrollment
> records described by Lee & Hooper (2026). Within each site we modeled
> eligibility as independent Bernoulli outcomes with a common
> probability, conditional on enrollment. We report the observed
> proportion and its binomial standard error (SE). We also retained the
> arcsine square root of the proportion and its approximate SE,
> 1/(2\sqrt n), where n is the number of students with observed
> eligibility. We applied no finite-population correction.
>
> All 1,544 students had recorded eligibility. Median site enrollment
> was 23.5. We flagged the 33 sites with fewer than 30 students and
> retained all 50. No site had a proportion of 0 or 1, so the default SE
> for those cases, based on the Wilson interval (Wilson, 1927), was
> never needed. At two sites the observed percentage was 58.3%. The SE
> was 14.2 percentage points for 7 of 12 students and 8.2 percentage
> points for 21 of 36. These figures describe simulated students and
> sites only.

If we also reported the ranks, we would add a paragraph on that model.

> We used a normal model for the sites and a normal approximation for
> the arcsine estimates. In this empirical Bayes analysis we treated the
> sampling variances and the fitted parameters as known. We ranked the
> sites by the original and the partially pooled estimates and gave tied
> sites the same rank. Eight of the ten sites with the largest observed
> proportions remained in the top ten. We did not estimate the
> uncertainty in these ranks.

## Cite the package and reproduce the article

Cite the version of the software you used (Lee, 2026) and the article
that describes the methods (Lee & Hooper, 2026). `citation("sitemix")`
prints both, and `toBibtex(citation("sitemix"))` gives the BibTeX
entries.

Version 1.0.0 checks the input and the sampling design more closely than
0.3.1. Agreement in this example does not show that every earlier
analysis will give the same result. To reproduce the article itself,
follow the [archived
instructions](https://github.com/joonho112/sitemix/tree/0c8c22ce92850de9bc889b4f3e5295e4ed163dd7/paper)
in a separate copy of the repository. The scripts install version 0.3.1
in their own library.

## Where to go next

- [Sampling uncertainty in site-level
  proportions](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md)
  on the choice of population.
- [Binomial standard errors and
  transformations](https://joonho112.github.io/sitemix/articles/m2-scalar-se-binomial.md)
  for the two SEs and the rules at 0% and 100%.
- [Understanding returned estimates and
  uncertainty](https://joonho112.github.io/sitemix/articles/m8-output-contract.md)
  for what a reporting table leaves out.

## References

Lee, J. (2026). *sitemix: Proportions and sampling uncertainty for sites
and groups* (Version 1.0.0). <https://joonho112.github.io/sitemix/>

Lee, J., & Hooper, A. (2026). sitemix: An R package for site- and
group-level proportions and uncertainty from individual records and
aggregate counts. *SoftwareX*, *36*, 103131.
<https://doi.org/10.1016/j.softx.2026.103131>

Wilson, E. B. (1927). Probable inference, the law of succession, and
statistical inference. *Journal of the American Statistical
Association*, *22*(158), 209–212.
<https://doi.org/10.1080/01621459.1927.10502953>
