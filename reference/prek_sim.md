# Simulated pre-kindergarten enrollment at 50 sites

Each row represents one simulated student at a pre-kindergarten site in
one school year. The same 50 sites appear each year from 2021 through
2025. Student identifiers are unique to each row, so the records cannot
be used to follow individual students over time.

## Usage

``` r
prek_sim
```

## Format

A tibble with 7,845 rows and 7 columns. The four indicators are integers
coded 1 for yes and 0 for no. A student can belong to more than one
group.

- student_id:

  Student identifier, `"ST00001"` through `"ST07845"`.

- site_id:

  Site identifier, `"S001"` through `"S050"`.

- year:

  School year, 2021 through 2025.

- frpm:

  Was the student eligible for free or reduced-price meals?

- snap:

  Was the student enrolled in SNAP?

- wic:

  Was the student enrolled in WIC?

- tanf:

  Was the student enrolled in TANF?

## Source

`inst/scripts/build-prek-sim.R` generates the records without external
data.

`inst/extdata/prek_sim_design.txt` describes the model and summarizes
the simulated panel.

## Details

In 2024, one of the nine students at site S001 was eligible for free or
reduced-price meals. The data do not tell us whether that student
received meals.

Enrollment ranges from 6 to 134 students per site and year. In 157 of
the 250 site-years, no student was enrolled in TANF. These examples
illustrate how site size and rare events affect estimation. All students
and sites are simulated. The proportions do not describe actual
caseloads.

The simulation assigns sites to three size groups and varies annual
enrollment around each site's typical size. Correlated site effects on
the logit scale and a Gaussian copula within each site and year generate
associations among the indicators. The `build_info` attribute records
the design targets, calibrated parameters, and a summary of the panel.

Two files in `inst/extdata` contain the same data at different levels.

- `prek_sim.csv` contains the individual student records.

- `prek_sim_counts.rds` has one row per site and year. Its 13 columns
  give the site, year, enrollment, four group counts, and the number of
  students in both groups for each of the six pairs.

Locate either file with
[`system.file()`](https://rdrr.io/r/base/system.file.html).

The article by Lee and Hooper (2026),
[doi:10.1016/j.softx.2026.103131](https://doi.org/10.1016/j.softx.2026.103131)
, uses the simulated panel with package version 0.3.1. For the article's
code and inputs, see the
[archive](https://github.com/joonho112/sitemix/tree/0c8c22ce92850de9bc889b4f3e5295e4ed163dd7/paper).
Use `citation("sitemix")` to identify the installed software.

## See also

- [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  for estimating site-level proportions from the student rows.

- [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
  for estimation from the bundled count table.

- [`vignette("a1-getting-started")`](https://joonho112.github.io/sitemix/articles/a1-getting-started.md)
  for the applied tutorial.

## Examples

``` r
library(sitemix)

# One row for each student. All students and sites are simulated.
head(prek_sim)
#> # A tibble: 6 × 7
#>   student_id site_id  year  frpm  snap   wic  tanf
#>   <chr>      <chr>   <int> <int> <int> <int> <int>
#> 1 ST00001    S001     2021     0     0     0     0
#> 2 ST00002    S001     2021     0     0     0     0
#> 3 ST00003    S001     2021     1     0     0     0
#> 4 ST00004    S001     2021     0     0     1     0
#> 5 ST00005    S001     2021     0     1     1     0
#> 6 ST00006    S001     2021     0     0     0     0

# How many students does each site have in each year?
head(table(prek_sim$site_id, prek_sim$year))
#>       
#>        2021 2022 2023 2024 2025
#>   S001    8   12    6    9    7
#>   S002    7    7    9   10    7
#>   S003    9   10    9    8    7
#>   S004    8    9    8   14    9
#>   S005   11   12   12    8   12
#>   S006   11   10    8   11   12

# The same data as counts. Nine students at S001 in 2024, one eligible for meals.
counts <- readRDS(
  system.file("extdata", "prek_sim_counts.rds", package = "sitemix")
)
subset(counts, site_id == "S001" & year == 2024)
#> # A tibble: 1 × 13
#>   site_id  year  n_jt c_jt_frpm c_jt_snap c_jt_wic c_jt_tanf c_jt_frpm_snap
#>   <chr>   <int> <int>     <int>     <int>    <int>     <int>          <int>
#> 1 S001     2024     9         1         2        1         0              0
#> # ℹ 5 more variables: c_jt_frpm_wic <int>, c_jt_frpm_tanf <int>,
#> #   c_jt_snap_wic <int>, c_jt_snap_tanf <int>, c_jt_wic_tanf <int>
```
