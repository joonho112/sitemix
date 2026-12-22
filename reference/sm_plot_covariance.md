# Plot the covariance matrix for one site and year

`sm_plot_covariance()` draws the covariance matrix stored in `V` for one
site and year, with the value printed in each cell. Blue cells are
positive and orange cells are negative.

## Usage

``` r
sm_plot_covariance(
  x,
  site_id = NULL,
  year = NULL,
  indicator = NULL,
  digits = 3L
)
```

## Arguments

- x:

  A `sitemix_estimates` tibble with a `V` column, from
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  or one of its wrappers with `vjt = TRUE`.

- site_id, year:

  One site and one year. You can leave out either argument if `x` has a
  single value for it.

- indicator:

  Two or more indicators, in the order you want them. With `NULL`
  (default), all indicators in the matrix are shown.

- digits:

  Number of significant digits to print, from 1 to 6.

## Value

A `ggplot` object, as for
[`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md).
It holds the matrix for the chosen site and year only.

## Details

**Why does the covariance matter?** Suppose we compare two proportions
at the same site. The variance of their difference is
\\V\_{11}+V\_{22}-2V\_{12}\\. In the example, one of nine students at
S001 is eligible for free or reduced-price meals (`frpm`), two others
are enrolled in SNAP (`snap`), and no student is in both groups. The
covariance is negative, -0.00274, and so the difference is less precise
than it would be with a covariance of zero.

**Units.** `V` usually describes proportions between 0 and 1, and so its
values are small. Multiply a value by 10,000 for squared percentage
points. The variance of `frpm` at S001 is 0.0110, or 110 squared
percentage points, and its square root is the standard error of 10.5
percentage points. If `V` describes transformed estimates instead, the
heading says so. On the arcsine scale, for example, each variance is
about \\1/(4n)\\, so two indicators with the same `n` have the same one.
The shading is relative to the largest value in the matrix shown.
Compare the numbers, not the colors, of two figures.

**Where the covariances come from.** A note under the figure gives the
source. With student records or complete counts for each pair, the
covariance uses the number of students in both groups. For mutually
exclusive categories, it follows from the proportions and cannot be
positive. Published counts without this overlap do not identify the
covariance. The package then stores zeros as an assumption, and the
cells read “0 (assumed)”. A cell that reads “0” was calculated.

## See also

[`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
for the matrix object, and
[`sm_plot_frechet()`](https://joonho112.github.io/sitemix/reference/sm_plot_frechet.md)
for the covariances that published counts allow.
[`vignette("a4-multivariate-multinomial", package = "sitemix")`](https://joonho112.github.io/sitemix/articles/a4-multivariate-multinomial.md)
uses the covariance to compare two proportions.

## Examples

``` r
library(sitemix)
students <- subset(prek_sim, year == 2024)
est <- sm_estimate(
  students,
  family = "multivariate",
  indicators = c("frpm", "snap", "wic"),
  vjt = TRUE
)
sm_plot_covariance(est, site_id = "S001")


# Two indicators, with more digits
sm_plot_covariance(
  est,
  site_id = "S001",
  indicator = c("frpm", "snap"),
  digits = 5
)
```
