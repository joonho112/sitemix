# Package index

## Package overview

Choose a function for your data and learn which standard error to report
with each estimate.

- [`sitemix`](https://joonho112.github.io/sitemix/reference/sitemix-package.md)
  [`sitemix-package`](https://joonho112.github.io/sitemix/reference/sitemix-package.md)
  : sitemix: Site- and group-level proportions and sampling uncertainty

## Estimate proportions

Start with individual records, counts, or a published table. For
overlapping indicators, check whether the counts include the number of
people who meet both conditions in each pair.

- [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  : Estimate site-year proportions and standard errors
- [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
  : Estimate proportions and standard errors from site counts
- [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  : Estimate site-year proportions from published aggregate rows

## Plot estimates and standard errors

Compare sites, see how the standard error depends on the number of
students, and follow a few sites over time. The other three functions
draw a covariance matrix, smoothed standard errors, and the range of
covariances that two published counts allow.

- [`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md)
  : Plot estimates beside their standard errors
- [`sm_plot_se()`](https://joonho112.github.io/sitemix/reference/sm_plot_se.md)
  : Plot standard errors against the number of students
- [`sm_plot_trends()`](https://joonho112.github.io/sitemix/reference/sm_plot_trends.md)
  : Plot estimates and standard errors by year
- [`sm_plot_covariance()`](https://joonho112.github.io/sitemix/reference/sm_plot_covariance.md)
  : Plot the covariance matrix for one site and year
- [`sm_plot_smoothing()`](https://joonho112.github.io/sitemix/reference/sm_plot_smoothing.md)
  : Plot smoothed against original standard errors
- [`sm_plot_frechet()`](https://joonho112.github.io/sitemix/reference/sm_plot_frechet.md)
  : Plot the range of covariances that published counts allow

## Check estimates and suppression

Check estimates, standard errors, and covariance matrices. For a
published table, count suppressed values and small denominators before
estimating proportions.

- [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
  : Check site estimates, standard errors, and covariance matrices
- [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  : Count suppressed values and small denominators in a published table

## Covariance and dependence

Read a covariance matrix for one site and year. With only marginal
counts, distinguish pairwise Fréchet bounds from the dependence
scenarios used in a sensitivity analysis.

- [`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
  : Read or construct a covariance matrix for one site and year
- [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
  : Explore dependence between published marginal proportions

## Experimental variance smoothing

Fit a model for the log variance. By default, the smoothed standard
errors appear alongside the originals. Smoothing need not improve their
accuracy.

- [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
  : Compare reported standard errors with a fitted variance model

## Reshape subgroup data

Give each subgroup its own site identifier to estimate subgroup rates or
shares of a site total. To keep the original sites, arrange subgroup
rates as separate indicators.

- [`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
  : Arrange published counts for subgroup rates or shares of a site
  total
- [`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md)
  : Arrange subgroup counts as separate indicators at the same site

## Simulated example data

The records cover the same 50 pre-kindergarten sites from 2021 through
2025. Each student appears once.

- [`prek_sim`](https://joonho112.github.io/sitemix/reference/prek_sim.md)
  : Simulated pre-kindergarten enrollment at 50 sites
