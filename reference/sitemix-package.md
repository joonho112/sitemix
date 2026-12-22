# sitemix: Site- and group-level proportions and sampling uncertainty

Estimate a proportion and its standard error for each site and year. For
example, what proportion of the students at a site are eligible for free
or reduced-price meals? Choose a function based on the records you have.

## Choosing a function

- One row per student:

  Use
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md).
  For a first analysis, try the simulated records for 50 sites in
  [prek_sim](https://joonho112.github.io/sitemix/reference/prek_sim.md).
  See
  [`vignette("a1-getting-started", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a1-getting-started.md).

- Counts for each site and year:

  Use
  [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
  if you have all the counts needed for the analysis. For overlapping
  indicators, these include the number of students who meet both
  conditions for each pair. The examples in
  [prek_sim](https://joonho112.github.io/sitemix/reference/prek_sim.md)
  show how to load the corresponding counts.

- A published table:

  Use
  [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  to count the rows the publisher suppressed. Use
  [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  for one numerator and denominator (D0) or several indicators with
  separate totals (D1).

## Reading the estimates

For a single binary indicator (A), report `theta_raw` with `se_raw` on
the proportion scale. To work on the analysis scale, use `theta_hat`
with `se`. Check `estimate_scale` to see which transformation was used.
[`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
summarizes the sample sizes and flags estimates that warrant a closer
look.

What would vary if we sampled again? A standard error depends on the
population we want to describe and how we sampled it. See
[`vignette("m1-statistical-foundations", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/m1-statistical-foundations.md).
The formulas in the installed vignettes need an internet connection.
Without one they appear as LaTeX code.

## Plotting the results

[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md)
shows each proportion beside its standard error.
[`sm_plot_trends()`](https://joonho112.github.io/sitemix/reference/sm_plot_trends.md)
follows a few sites over time, and
[`sm_plot_se()`](https://joonho112.github.io/sitemix/reference/sm_plot_se.md)
shows how the standard errors depend on the number of students. For a
covariance matrix, use
[`sm_plot_covariance()`](https://joonho112.github.io/sitemix/reference/sm_plot_covariance.md).
[`sm_plot_smoothing()`](https://joonho112.github.io/sitemix/reference/sm_plot_smoothing.md)
and
[`sm_plot_frechet()`](https://joonho112.github.io/sitemix/reference/sm_plot_frechet.md)
show the results of
[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
and
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md).
Each function returns a `ggplot` object that you can edit. These
functions need the ggplot2 package. The estimation functions work
without it.

## Several proportions at one site

With `vjt = TRUE`, the result includes a covariance matrix for each site
and year. A single indicator gives a one-by-one matrix. For overlapping
indicators (B), joint counts tell us how often two indicators occur
together. For mutually exclusive categories (C), the category counts
must sum to the denominator. Since the proportions sum to one, their
covariance matrix is singular. See
[`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
for the sampling assumptions and the effect of empty categories.

Published totals for each indicator alone (D1) do not tell us who meets
both conditions. The optional matrix sets these covariances to zero. Use
[`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
to examine how other assumptions about overlap would affect the
analysis.

## Citing sitemix

`citation("sitemix")` gives separate entries for the installed software
and for Lee and Hooper (2026), *SoftwareX* 36, 103131,
[doi:10.1016/j.softx.2026.103131](https://doi.org/10.1016/j.softx.2026.103131)
. The article used version 0.3.1.

## See also

[`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
describes the objects in `V`. Use
[`as.matrix()`](https://rdrr.io/r/base/matrix.html) to extract a matrix
and check `vcov_scale` before using it.
[`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
fits a model across sites to estimate standard errors. This feature is
experimental.

Repository: <https://github.com/joonho112/sitemix>

Issues: <https://github.com/joonho112/sitemix/issues>.

## Author

**Author and maintainer**: JoonHo Lee <jlee296@ua.edu> (ORCID:
[0009-0006-4019-8703](https://orcid.org/0009-0006-4019-8703)), Assistant
Professor, The University of Alabama.
