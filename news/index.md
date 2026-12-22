# Changelog

## sitemix 1.0.0

This version follows 0.3.1, the version used in the *SoftwareX* article.
The archived analysis still uses 0.3.1.

### Plots of estimates and standard errors

- Six new functions draw the results with ggplot2:

  - [`sm_plot_estimates()`](https://joonho112.github.io/sitemix/reference/sm_plot_estimates.md)
    puts each proportion beside its standard error.
  - [`sm_plot_trends()`](https://joonho112.github.io/sitemix/reference/sm_plot_trends.md)
    follows a few sites over several years.
  - [`sm_plot_se()`](https://joonho112.github.io/sitemix/reference/sm_plot_se.md)
    plots the standard error against the number of students and marks
    estimates from small samples.
  - [`sm_plot_covariance()`](https://joonho112.github.io/sitemix/reference/sm_plot_covariance.md)
    prints the covariance matrix for one site and year.
  - [`sm_plot_smoothing()`](https://joonho112.github.io/sitemix/reference/sm_plot_smoothing.md)
    compares the original and smoothed standard errors from
    [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md).
  - [`sm_plot_frechet()`](https://joonho112.github.io/sitemix/reference/sm_plot_frechet.md)
    shows the range of covariances that two published counts allow, from
    the result of
    [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md).

  Each returns a `ggplot` object, so you can change its labels or theme,
  add layers and save it with
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).
  A note under the figure says if some standard errors were smoothed or
  withheld, or if a covariance was set to zero by assumption.

- The plots need ggplot2, which is not installed with sitemix. Install
  it with `install.packages("ggplot2")`. The estimation and diagnostic
  functions work without it.

- The vignettes now use these plots, and their code uses dplyr verbs.
  The checks that the articles used to show with
  [`stopifnot()`](https://rdrr.io/r/base/stopifnot.html) run in the
  development tests instead.

### Analyses to revisit

Some calls in 0.3.1 could return an incorrect estimate without an error.
If your analysis used any of the inputs below, check the counts and
recompute affected estimates from the original records or counts.

| Input or operation | What could happen in 0.3.1 | What changes in 1.0.0 |
|:---|:---|:---|
| Overlapping indicators such as `a`, `b` and `a_b` | A single indicator and a pair could share a count name. The proportion or covariance could be wrong even when checks passed. | Student records now keep these counts separate. Count tables with ambiguous names or inconsistent reverse pairs are rejected. |
| Reassigned aggregate columns | Renaming one column could overwrite a value needed for another. | All column names refer to the original table, so you can swap two names in one call. |
| Subgroup rows and composite IDs | A subgroup could disappear, or two site and subgroup combinations could share an ID across years. | Check for suppressed counts before reshaping. Both subgroup pivots check for duplicate keys. Supply all years together to detect ambiguous IDs. |
| Selecting D1 indicators or removing design columns | A valid pair could be rejected or an ineligible pair accepted. | The Fréchet calculation checks the original sampling design and correction requests before using the selected indicators. |
| Large joint counts | Integer arithmetic could overflow even when each count was valid. | Intermediate sums use a wider numeric range. Counts outside R’s integer range are rejected before conversion. |
| Options with a name or [`I()`](https://rdrr.io/r/base/AsIs.html) | `vst = c(choice = "logit")` or `vst = I("logit")` could return estimates on another scale. The `scale` and `scope` of [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md) and the `psd_method` of [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md) could also be misread. | These forms now mean the same as `"logit"`. |
| Suppression and reporting | A blank flag could mark an observed count as suppressed. A bound on a missing denominator could be counted as an observed group size. | Specify the publisher’s text markers. Summaries exclude hidden bounds and use observed denominators. |

### Migration

- Check which proportion you estimated from a wide table. For a single
  binomial proportion, `indicator = "snap"` now selects `c_jt_snap` and
  gives an error if that column is absent. Earlier calls could silently
  return another indicator. Use only one of `indicator` and `indicators`
  to select a wide column. Filter long-format rows first. In a long
  table, `indicator` labels every remaining row. Remove unused
  `indicator` or `indicators` arguments from calls with student records
  or sufficient counts.

- In
  [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
  and
  [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md),
  omit both input switches, `from_counts` and `from_aggregates`, even
  when you would set them to `FALSE`. Spell additional argument names in
  full. Empty inputs, invalid thresholds and fractional counts now raise
  errors with specific classes.

- Use one layout for published counts. A long numerator named `c_jt`
  cannot appear alongside wide columns such as `c_jt_snap`, even if you
  assigned the name `c_jt` in the call. Recheck earlier analyses that
  mixed the two layouts. In wide tables, supply a label after `c_jt_` or
  `n_jt_`. Map the source columns explicitly when the file supplies
  labels separately.

- Check the publisher’s suppression flags. In
  [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md),
  [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md),
  [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  and both subgroup pivots, `suppression_flag_value` now defaults to
  `NULL`. To read a character or factor flag, give the exact marker, for
  example `sm_suppression_report(d, suppression_flag_value = "*")`. Use
  `""` only if a blank means suppressed.

- When you import a CSV, preserve blanks in flags and leading zeros in
  IDs. If a quoted `""` or `"NA"` stops
  [`read.csv()`](https://rdrr.io/r/utils/read.table.html) from reading a
  count as an integer, read the column as text. Check the missing values
  before you convert it. The article on [published
  counts](https://joonho112.github.io/sitemix/articles/a5-published-aggregates.html)
  has an example.

- For a logical flag, `TRUE` must mean suppressed. Omit the marker or
  set it to `TRUE`. If `TRUE` means observed, negate the column first. A
  conflicting marker now raises an error when the flag is read. Recheck
  earlier calls with conflicting markers. The subgroup pivots return
  logical flags for subgroup rates, so omit the original text marker
  when estimating from the reshaped table.

- Remove names from a vector of indicators. If
  `ids = c(a = "x", b = "y")`, use `indicators = unname(ids)`. Keep the
  names on matrix axes.

- A custom `suppression_when` function receives logical flags if it
  requests them. It must mark missing numerators with positive
  denominators. Earlier reports could count these rows as observed when
  the function returned `FALSE`.

- Recheck reports grouped by factors with an explicit missing level. The
  report distinguishes that level, missing factor codes and the literal
  text `"<NA>"`.

- To find site-years lost because no records were complete, inspect the
  `student_counts` attribute of the result of
  [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md).
  After subsetting, this table can still include the original site IDs.
  Check `in_current` to see which groups remain.

- Site IDs become character strings and sort by UTF-8 byte order. Years
  sort numerically. Factors used for categories or indicators retain the
  order of the levels present in the data. Align matrices by name. Empty
  site IDs and empty category labels are invalid.

- Estimate again from the source data before using a saved 0.3.1
  analysis for smoothing or dependence calculations.
  [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
  can report the older design as `"unverified"`. Keep the complete
  covariance matrices, all design columns and the record of which
  standard errors were smoothed and how.
  [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
  compares the estimates and the smoothing settings with that record. If
  it finds a disagreement, it stops or returns
  `smoothing_provenance_valid = FALSE`.

- To select two indicators from published marginal counts (D1), pass the
  complete estimates to
  `sm_frechet_envelope(x, indicator = c("a", "b"), population_regime = "d1a")`.
  Use formal D1a intervals only when all indicators cover the same
  sampled units within each site and year. They must have a common
  positive denominator, with `n_eff = n`. The calculation assumes
  independent, identically distributed draws. Set
  `sampling_relation = "same_units"` when estimating the proportions. A
  finite-population correction, `binomial_bc` or an Anscombe adjustment
  rules out this calculation. The zero covariances in the D1 matrix
  remain a working assumption.

- Keep raw and transformed uncertainty on their declared scales.
  Variance smoothing remains experimental. Keep the alternative SE with
  the method used to calculate it.

- Save the complete result with
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html). To analyze several
  files together, combine the inputs before estimating.

- Use `as.data.frame(x)` before renaming or combining columns for a
  report. A filtered result can still carry the IDs of all the original
  sites. [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  removes them. `x[, "n", drop = TRUE]` returns a vector. `x["n"]`
  returns a table. You can also print subsets of diagnostic tables.

### Documentation and verification

- `citation("sitemix")` gives separate entries for the installed
  software and the methods article by Lee and Hooper (2026),
  *SoftwareX*, 36, 103131,
  [doi:10.1016/j.softx.2026.103131](https://doi.org/10.1016/j.softx.2026.103131).
  The repository retains the article’s 0.3.1 code and simulated data.
- Regression tests check the article’s simulated examples. Documentation
  checks rebuild help with roxygen2 and run both the displayed examples
  and the R scripts supplied with the vignettes in fresh R sessions.
  Development checks remain outside the installed package. Tests restore
  the random number generator settings across R versions.

## sitemix 0.3.1 (2026-10-03)

### Correctness fixes

- Stabilize Frechet joint-probability lower endpoints at degenerate
  margins. A margin of one now gives an exactly collapsed interval, so
  valid objects can be printed and summarized without a rounding-induced
  ordering error.
- Apply the existing Anscombe/correction exclusions to D1 aggregate
  input, including all-boundary data; reject Agresti-Coull boundary
  adjustment with D1 covariance output consistently with the other
  estimation paths.
- Preserve published denominators in suppressed-row sensitivity
  calculations. `worst_case_bound` now records a bound only when the
  denominator is hidden; it no longer replaces an observed denominator
  with a potentially larger n.

### Documentation and verification

- Clarify proportions-only scope, boundary provenance and aggregate
  marker use.
- Add public-API regression tests for zero/one margins, D1 invalid
  combinations, and observed versus hidden suppression denominators.
- Include the paper reproducibility materials in the release
  preparation. Version 0.3.1 does not add continuous outcomes or joint
  categorical modeling.

## sitemix 0.3.0 (development)

### Documentation

- Reorganized help, examples, and method articles around inputs,
  returned estimates, and interpretation. Clarified scales, boundary
  calculations, finite-population corrections, suppression, smoothing,
  and Fréchet results.
- Updated article titles and navigation while preserving article URLs.
  Package calculations, public arguments, and example data are
  unchanged.

### Example data is now fully simulated

- **`alprek_subset` is replaced by `prek_sim`.** The example panel
  shipped with the package is now generated from design constants
  declared in `inst/scripts/build-prek-sim.R`. The builder reads no
  external file, so the panel describes no real children, sites, or
  program, and every shipped artifact can be regenerated from a plain R
  installation with no special data access.
- **Design targets are round numbers, not estimates.** Marginal rates,
  indicator correlations, between-site spread, and the three site-size
  strata are chosen to give the package a didactic example with the
  features its estimators are built for — site-year cells from a handful
  of children to more than a hundred, four overlapping means-tested
  indicators, one rare indicator that produces many zero cells, and
  enough between-site heterogeneity for a meaningful empirical-Bayes
  demonstration.
- **Provenance auditing simplified accordingly.** The data-fixture
  manifest drops its restricted-input row (13 rows to 12), and
  `audit-data-fixture-provenance.R` now verifies a full byte-exact
  rebuild of all four public artifacts instead of a conditional replay.
  Two disclosure guards were added: the shipped design record must not
  acquire administrative-source vocabulary, and no path in the built
  source package may look like a restricted input.
- **Breaking:** `alprek_subset`, `alprek_subset.csv`,
  `alprek_subset_counts.rds`, and `alprek_subset_provenance.txt` are
  removed. Use `prek_sim`, `prek_sim.csv`, `prek_sim_counts.rds`, and
  `prek_sim_design.txt`. Regression baselines and all printed vignette
  output were regenerated against the new panel.
- The A9 case study is no longer framed around a specific state program
  and is now
  [`vignette("a9-case-study-end-to-end")`](https://joonho112.github.io/sitemix/articles/a9-case-study-end-to-end.md).

## sitemix 0.2.0 (development)

This development version is the package-neutral v0.2.0 release
candidate.

### Highlights

- **Standalone and package-neutral.** `sitemix` no longer depends on any
  downstream consumer package; it returns estimates and sampling
  uncertainty through its own data-frame and covariance contracts.
- **One handoff, many consumers.** Select IDs with `theta_hat`/`se` (or
  `theta_raw`/`se_raw`) and a validated grouped `V`; downstream
  reporting, meta-analysis, small-area, or hierarchical models all
  consume the same output.
- **Explicit D1 dependence provenance.** Aggregate-marginal (D1) outputs
  now require `sampling_relation` (`"unknown"` by default); equal
  denominators no longer imply a common-population regime.
- **Formal vs. stress, clearly separated.**
  [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
  returns formal raw pairwise intervals and *separately labeled*
  projected stress scenarios — never treated as covariance bounds.
- **Smoothing stays experimental.**
  [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
  is opt-in and append-only; a fixed-seed audit found no evidence to
  promote it to a default, so canonical standard errors remain primary.
- **Documentation realigned and reproducible.** The 17 canonical
  vignettes and all roxygen were realigned to the v0.2.0 positioning
  with pinned dates and seeds; test coverage rose to about 91%.

### Migrating from v0.1.0

| v0.1 surface | v0.2.0 contract |
|:---|:---|
| Optional `ebrecipe` dependency | Removed; no replacement consumer package is required |
| `as_eb_input()` | Retired; use canonical IDs, estimates, SEs, provenance, and validated grouped `V` directly |
| `sitemix_role = "eb_handoff"` | Replaced by `sitemix_role = "summary_uncertainty"` |
| Adapter-readiness diagnostics | Replaced by intrinsic scalar, covariance, scale, suppression, and sensitivity facts |

### Documentation and reproducibility

- Renamed the installed A8 and M8 vignette topics to
  `a8-downstream-workflows` and `m8-output-contract`. The prior pkgdown
  HTML article URLs redirect to the new pages; the old installed
  [`vignette()`](https://rdrr.io/r/utils/vignette.html) topic names are
  not retained as extra canonical vignettes.
- Fixed all 17 canonical vignette dates, RNG algorithms, and seed; made
  code errors and unexpected warnings fatal; and explicitly capture only
  the six documented classed warnings expected in isolated fresh-session
  renders.

### Statistical, API, and data-contract hardening

*The remaining sections record the statistical, numerical, and
data-contract hardening in v0.2.0; applied readers can skim them.*

- Hardened subgroup pivots around publisher total labels and composition
  routing. A fixed, case/whitespace/punctuation-tolerant vocabulary now
  maps `ALL`, `ALL STUDENT(S)`, `TOTAL`, and `OVERALL` to canonical
  `ALL` in structural keys and Framing-Y indicators while retaining the
  publisher label in `source_subgroup`. Alias collisions, incomplete
  site-year category grids, suppressed case-composition counts, and
  partition mismatches fail closed; absent subgroup rows are never
  inferred to be structural zeros. The existing partition-target
  vocabulary is unchanged, and mixed reporting-level routing remains an
  explicit classed no-go.
- Replaced fixed absolute covariance checks with separate scale-aware
  tolerances for PSD validity, symmetry, simplex residuals, and
  numerical rank. Equivalent matrices now retain pass/fail and
  numerical-rank decisions under rescaling, while multinomial rank
  remains the analytic support rank. Fréchet projection eigenvalue
  checks now interpret `psd_tol` relatively, consistent with the
  projection algorithms.
- Separated formal Fréchet results from projected stress scenarios.
  [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
  now stores D1a `/n` oracles in `raw_pairwise_intervals`, including
  marginal probabilities, common denominator, joint-probability,
  correlation, and raw covariance endpoints. Formal D1a fails closed
  unless same-unit, common-denominator, IID plug-in,
  no-FPC/no-bias-correction provenance is present. PSD outputs are now
  named `projected_negative_dependence_stress` and
  `projected_positive_dependence_stress`; sign changes, pair-order
  reversals, and raw-interval violations are explicit diagnostics, not
  lower/upper-bound claims. Legacy `V_lower_*`/`V_upper_*` and
  `R_lower`/`R_upper` fields remain deprecated exact aliases for v0.2
  compatibility. D1b remains an explicitly acknowledged heuristic stress
  analysis.
- Hardened Fréchet PSD numerics and projection provenance. Canonical
  `projection_diagnostics` is now long (site-year by stress scenario)
  with method/status, attempted/converged state, iteration caps,
  scale-aware relative and absolute tolerances, before/after eigen
  diagnostics, requested/applied shrinkage, projection distances, and
  diagonal/symmetry/PSD invariants. Non-converged Higham and
  automatic-shrink repairs now error. Fixed shrinkage is applied exactly
  for `K > 2`, while `K <= 2` remains identity. A complete sanitized
  `projection_config` supports deterministic replay validation;
  deprecated `psd_diagnostics` remains a wide compatibility table.

### Breaking package-neutral transition

- Removed the optional `ebrecipe` dependency and the consumer-specific
  `as_eb_input()` adapter. `sitemix` now exposes estimates and sampling
  uncertainty through its native data-frame and covariance contracts.
- Replaced `sitemix_role = "eb_handoff"` with
  `sitemix_role = "summary_uncertainty"` and replaced adapter-readiness
  diagnostics with intrinsic scalar, covariance, and scale facts.
  [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
  now applies an error/warning/note/ok severity matrix, distinguishes
  estimate/`V` scale mismatch from matrix invalidity, and reports
  suppression-sensitivity, smoothing-relation, and stale-`V` facts.
  Exact SRSWOR census zero uncertainty is an explicit note rather than
  an invalid nonpositive-SE error.
  [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  exposes canonical `sensitivity_*` decision fields while retaining
  `upper_bound_*` compatibility fields. Long aggregate publisher flags
  now remain aligned after normalized row sorting.
- Locked the package-neutral joint-uncertainty contract: diagnose
  summary, row, and covariance levels before conversion; align complete
  tuple groups by `indicator_order`; use `theta_hat` only with a
  compatible reported-scale matrix or explicitly pair `theta_raw` with a
  validated raw matrix; and evaluate named contrasts with a^\top V a
  without assuming invertibility. Stale matrices, invalid smoothing
  provenance, suppression, and sensitivity coordinates fail closed.
  Fréchet projected matrices remain separately labeled stress scenarios,
  never ordinary `sm_vcov` objects or covariance bounds.
- Migration: diagnose before conversion, then project every row to IDs,
  `theta_hat`/`se`, scale/method provenance, suppression/accountability
  flags, and all present status/sensitivity fields before filtering.
  Ordinary inverse-variance input is restricted to identified finite
  positive-SE rows; exact-census zero-SE, suppressed-missing, and
  non-identified sensitivity rows remain explicitly audited and are not
  weighted. Use `theta_raw` and `se_raw` together for raw-scale
  analysis; use a validated grouped `V` and its
  `indicator_order`/`vcov_scale` metadata for joint analysis.
  Experimental smoothed SEs must remain paired with
  `var_method_smoothed`. Consumer-specific conversion now belongs
  downstream.
- D1 aggregate outputs now require explicit sampling-unit provenance
  through `sampling_relation = "unknown"`, `"same_units"`, or
  `"different_units"`. The default is `"unknown"`; equal denominators no
  longer imply D1a. Outputs record `denominator_pattern` independently,
  require one complete ordered indicator set across groups, and retain
  diagonal `vcov_method = "working_independence"` covariance.
- Suppression rows now carry an explicit `estimate_status`. The default
  `suppression = "drop"` retains canonical missing point/SE audit rows.
  The legacy `"upper_bound"` label requires
  `suppression_sensitivity_acknowledge = TRUE` and stores the Bernoulli
  worst-case variance scenario only in separated `sensitivity_*` fields.
  Synthetic sensitivity rows cannot enter ordinary `V` or Fréchet
  inputs; hidden denominators make no numeric variance claim.
- Reframed
  [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
  as an experimental generalized variance-function/log-variance
  smoother, not a Fay–Herriot area-level estimator. Append-only
  smoothing now keeps canonical `se`, `se_raw`, and `var_method`
  unchanged; raw and transformed alternatives use distinct columns and
  provenance. Matching-scale matrix overwrite is a hard error, and
  custom formulas, fits, and predictions are validated before provenance
  is stamped.
- Added a fixed-seed smoothing audit over small/large denominators and
  near-boundary/interior rates. Neither loglinear nor GAM smoothing met
  the predeclared joint MSE, coverage, and inverse-weight promotion
  criteria on raw or transformed SEs, so smoothing remains opt-in,
  append-only, and experimental rather than a recommended canonical
  default.
- Reinterpreted `fpc` explicitly as the fixed population size `N` under
  SRSWOR. Scalar or input-row-aligned, group-constant population sizes
  are accepted; `N = n` is a valid zero-uncertainty census. FPC now
  propagates through raw, arcsine, logit, and Anscombe scalar SEs, while
  `binomial_bc` uses the design-corrected formula. Outputs with FPC
  include population size, sampling fraction, multiplier, design, and
  variance-rule provenance without overloading `n_eff`.
- Propagated SRSWOR through Scenario B/C whole covariance matrices and
  D1 working-independence diagonals. Scenario B uses `q * Q / n^2` for
  plug-in variance and `(N-n) * Q / (N*n*(n-1))` for `binomial_bc`;
  Scenario C uses the corresponding full-simplex formulas, preserving
  PSD and `V %*% 1 = 0`. `sm_vcov` now records population size,
  coordinate sampling fractions, conventional and actually applied
  multipliers, sampling design, variance rule, and an explicit row-SE
  diagonal contract. Scenario A/D0 1x1 matrices expose the same
  metadata, while `n_eff` remains transform provenance only.
- Independently characterized Scenario B against student-row and
  sufficient- count oracles. The whole-matrix correction includes
  off-diagonals and preserves correlations, symmetry, and PSD.
  Constant-indicator off-diagonals stay zero; Wilson remains a named
  positive diagonal surrogate, while Agresti–Coull boundary matrix
  output fails deterministically. Post-construction validation now
  cross-checks repeated Scenario B matrices against their row identity,
  scale, denominators, scalar rules, boundary provenance, and
  raw-diagonal contract.
- Corrected Scenario C rank metadata to the analytic simplex support
  rank `positive_support - 1`, including full, zero-category,
  degenerate, and zero-variance census cases. Independent count oracles
  now cover plug-in and whole-matrix `binomial_bc` formulas with and
  without FPC. Scenario C records one uniform global matrix rule and
  multiplier; zero-support row scalar provenance remains plug-in or
  Wilson because its exact zero matrix row and column cannot identify
  the scaling. A Scenario-C-specific output validator now locks support
  rank, matrix formula, scale, denominators, boundary and diagonal
  contracts, and row/matrix provenance against repeated tampering.

### Current limitations

- Supported estimands are site- and group-level proportions and rates;
  v0.2.0 does not claim arbitrary summary-statistic support.
- Published D1 marginals do not identify dependence. Working
  independence, formal raw pairwise intervals where assumptions permit
  them, and projected stress scenarios remain explicitly distinct.
- Variance smoothing remains experimental, opt-in, and append-only after
  the fixed-seed promotion criteria were not met.
- Suppression-sensitivity rows are audit scenarios rather than ordinary
  identified estimates and cannot enter ordinary covariance or Fréchet
  input.

## sitemix 0.1.0 (2026-05-25; alpha / internal release) — superseded by 0.2.0

First alpha / internal release of `sitemix`. This release provides a
first-stage estimator for proportions and rates across five scenarios (A
binomial, B multivariate, C multinomial, D0 / D1 aggregate), a
`sitemix_estimates` output schema with stable columns and audit trails,
opt-in variance smoothing, Fréchet-envelope sensitivity for unidentified
D1 covariance, and a scalar empirical- Bayes handoff to the downstream
`ebrecipe` package. API names and edge-case behavior may evolve before
v1.0.

### Public API

The 12 exported objects, grouped by what the analyst is doing:

**Estimate site-year rates**

- [`sm_estimate()`](https://joonho112.github.io/sitemix/reference/sm_estimate.md)
  — main dispatcher for student rows, sufficient counts, and published
  aggregates.
- [`sm_estimate_from_counts()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_counts.md)
  — sufficient-counts wrapper.
- [`sm_estimate_from_aggregates()`](https://joonho112.github.io/sitemix/reference/sm_estimate_from_aggregates.md)
  — published-aggregates wrapper with D0 / D1 dispatch.

**Audit before handoff**

- [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
  — summary-, row-, and covariance-level diagnostics.
- [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  — pre-estimation publisher-side suppression audit.

**Hand off to empirical Bayes**

- `as_eb_input()` — scalar handoff adapter for `ebrecipe`, with explicit
  capability gates for unsupported multivariate and Fréchet-corner
  paths.

**Inspect and stress-test covariance**

- [`sm_vcov()`](https://joonho112.github.io/sitemix/reference/sm_vcov.md)
  — S3 covariance-matrix constructor and validator carrying
  `vcov_scale`, `vcov_method`, and provenance metadata.
- [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
  — Fréchet-Hoeffding envelope diagnostic for D1 aggregate marginals
  (D1a formal + D1b heuristic).

**Smooth and stabilize standard errors**

- [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
  — opt-in Fay-Herriot-style variance smoothing with log-linear
  (default) and `mgcv` GAM backends.

**Reshape published aggregates**

- [`sm_pivot_subgroups_to_sites()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_sites.md)
  — Framing X (subgroup-as-site).
- [`sm_pivot_subgroups_to_indicators()`](https://joonho112.github.io/sitemix/reference/sm_pivot_subgroups_to_indicators.md)
  — Framing Y (subgroup-as-indicator).

**Data**

- `prek_sim` — fully simulated 50-site pre-K panel used across examples,
  tests, and vignettes.

### Estimation Scenarios

- **Scenario A — binomial.** Single binary indicator per site- year,
  from student rows or sufficient counts. Scalar SE on the arcsine VST
  by default; logit and identity transforms supported.
- **Scenario B — multivariate.** Overlapping binary indicators with
  SUR-style cross-indicator covariance in an optional `V` list-column.
- **Scenario C — multinomial.** Mutually exclusive categories with full
  simplex covariance.
- **Scenario D0 — aggregate binomial.** One published numerator and
  denominator per site-year.
- **Scenario D1 — aggregate marginal.** Multiple aggregate marginal
  indicators per site-year with working-independence diagonal covariance
  and optional Fréchet-envelope sensitivity.

### Aggregate Inputs, Suppression, and Pivots

- Long / wide aggregate validators for D0 and D1 inputs.
- Suppression detection from structural missingness, explicit publisher
  flags, or a user-supplied predicate.
- `suppression = "drop"` and `suppression = "upper_bound"` handling.
- Subgroup pivot helpers for subgroup-as-site (Framing X) and
  subgroup-as-indicator (Framing Y) framings.
- [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  for pre-estimation suppression audits.

### Diagnostics, Covariance, and Sensitivity Tools

- `sitemix_estimates` and `sm_vcov` S3 surfaces with validation and
  print / format methods.
- [`sm_diagnose()`](https://joonho112.github.io/sitemix/reference/sm_diagnose.md)
  for output-schema, adapter-readiness, and covariance diagnostics at
  three levels (summary / row / vcov).
- [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
  for formal D1a and heuristic D1b covariance sensitivity checks with
  Higham nearest-PSD or shrinkage repair.
- [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
  for opt-in Fay-Herriot-style standard- error smoothing while
  preserving audit-trail columns by default. The default method is
  dependency-free log-linear smoothing; `method = "gam"` is optional and
  runtime-guarded through `mgcv`. Raw-scale smoothing uses a scale-aware
  `offset(p_offset)`; boundary rows use a Wilson-centered offset rather
  than the observed 0/1 rate. Multi-year smoothing emits
  `sitemix_warning_smoother_multi_year_default` when eligible rows span
  multiple years and `by = NULL`; use `by = "year"` to add a year fixed
  effect in one pooled smoothing model.

### EB Handoff

- Scalar `as_eb_input()` handoff to the installed `ebrecipe` package.
- Capability-based guardrails for unsupported multivariate and Fréchet
  matrix handoff paths. Unsupported paths fail with classed `sitemix`
  conditions rather than silently dropping covariance information.
- Per-session cached `ebrecipe` capability detection while preserving
  formal-name-based dispatch instead of version-string gating.

### Data, Examples, and Documentation

- Deterministic AL Pre-K sample-data build scripts and provenance notes.
- `inst/extdata/prek_sim.csv` for non-R consumers.
- `inst/extdata/prek_sim_counts.rds` for sufficient-count examples and
  regression tests.
- README quickstart and 5-minute teaser for Scenario A.
- 17 vignettes split across an Applied Track (`a1` – `a9`) and a
  Methodological Track (`m1` – `m8`) covering all five scenarios,
  diagnostics, suppression, smoothing, Fréchet sensitivity, the EB
  handoff, and an end-to-end case study.
- Bundled `prek_sim` `student_id` values are synthetic, sequential, and
  stable across years for the same selected child.
- Pkgdown reference grouped into eight thematic verb-led sections.

### Package Metadata

- Maintainer email: `jlee296@ua.edu`.
- Maintainer ORCID `0009-0006-4019-8703` recorded in `Authors@R`.
- GitHub repository and issue tracker recorded in `DESCRIPTION`:
  `https://github.com/joonho112/sitemix` and
  `https://github.com/joonho112/sitemix/issues`.
- Runtime imports trimmed to the actually-used surface: `rlang`,
  `tibble`, `vctrs`, `cli`, `Matrix`.
- Pkgdown GitHub Pages deployment is deferred until the Pages URL is
  live; `_pkgdown.yml` intentionally omits `url:` for now. Local pkgdown
  builds remain part of the package-quality workflow.
- Developer-only regression-baseline builder excluded from source
  package builds.

### Tests, Regression Fixtures, and CI

- Schema snapshots for A / B / C / D0 / D1 outputs, smoothing, and
  suppression.
- Error-class matrix tests for the documented condition hierarchy.
- Deterministic regression fixtures for small synthetic cases and AL
  Pre-K aggregate examples.
- Advisory performance smoke benchmarks under `inst/bench/`.
- GitHub Actions and local-equivalent CI configuration for package
  checks, docs checks, coverage artifacts, and performance smoke
  artifacts.

### Behavior Changes

- Boundary options now regularize uncertainty without replacing the
  observed point: `theta_raw` remains `C / n` under every
  `boundary_method`. `agresti_coull` now uses the standard z-general
  adjusted-Wald SE rather than the former fixed plus-four followed by a
  second Wilson adjustment.
- Raw boundary provenance is now explicit: `wilson_boundary_surrogate`
  and `agresti_coull_boundary_surrogate` replace the ambiguous output
  labels `wilson_floor` and `agresti_coull`. The public
  `boundary_method` option values are unchanged. The same explicit
  labels apply to `sm_vcov$scalar_correction_rule`.
- `binomial_bc` now propagates the n-1 raw variance through legal
  interior arcsine and logit delta methods, recorded as
  `arcsine_delta_binomial_bc` and `logit_delta_binomial_bc`.
- Logit output remains interior-only for every boundary method.
  Agresti-Coull or `binomial_bc` combined with Anscombe now fails early
  with `sitemix_error_anscombe_incompatible_correction`. Agresti-Coull
  boundary regularization with matrix output remains unsupported.

### Known Limitations

- This is a v0.1 alpha release. API names and edge-case behavior may
  still change before a v1.0 release.
- Current `ebrecipe` integration is scalar. Matrix-capable multivariate
  and Frechet-corner EB handoff paths are capability-gated and
  intentionally error when the installed `ebrecipe` consumer lacks the
  needed API.
- Scenario B/C `V` matrices are raw-scale diagnostic covariance matrices
  even when row-level `theta_hat` and `se` are on the default arcsine
  scale. Always check `sm_vcov$vcov_scale` before using a matrix
  downstream.
- Published aggregate input is intentionally scoped to D0 single-
  indicator binomial rows and D1 marginal multivariate rows. Aggregate
  multinomial composition estimation is not implemented, pairwise
  co-occurrence aggregate columns belong on the sufficient-count path,
  and raw subgroup files should be normalized with the pivot helpers
  before D0/D1 estimation.
- [`sm_suppression_report()`](https://joonho112.github.io/sitemix/reference/sm_suppression_report.md)
  audits publisher and structural suppression but does not reconstruct
  hidden values. Suppression sensitivity remains non-identified and is
  never an ordinary estimate or covariance input. A hidden denominator
  precludes a numeric sensitivity variance without stronger publisher
  constraints.
- D1 covariance matrices are working-independence approximations with
  zero off-diagonals because cross-indicator covariance is not
  identified from published marginals alone.
  [`sm_frechet_envelope()`](https://joonho112.github.io/sitemix/reference/sm_frechet_envelope.md)
  is a sensitivity diagnostic; formal interpretation is limited to D1a
  common-population marginals, while D1b subgroup-conditional envelopes
  are heuristic stress tests.
- [`sm_smooth_variance()`](https://joonho112.github.io/sitemix/reference/sm_smooth_variance.md)
  is opt-in scalar-SE smoothing. By default it appends `se_smoothed`
  without changing `se`; `overwrite = TRUE` changes scalar SE columns
  but does not recompute existing `V` matrices. Matrix-bearing overwrite
  emits `sitemix_warning_smoothing_v_stale` because stored covariance
  matrices remain pre-smoothing audit objects. Raw-scale smoothing
  remains warning-gated, although its default formula is now
  scale-aware. Multi-year smoothing pools eligible years unless
  `by = "year"` is supplied, and warns with
  `sitemix_warning_smoother_multi_year_default` when that pooled default
  is used. `by = "year"` is a fixed-effect adjustment in one pooled
  model, not separate per-year fits. Direct `as_eb_input()` selection of
  `se_smoothed` is deferred.
- The pkgdown site and vignettes are alpha documentation. Vignettes
  cover representative workflows, not every publisher schema or
  downstream EB configuration. Rebuild pkgdown before publication so
  generated news reflects source `NEWS.md`. GitHub repository and issues
  metadata are configured, but GitHub Pages deployment is deferred until
  the Pages URL exists; `_pkgdown.yml` intentionally omits `url:` until
  that deployment target is live.
- Some v1.1 adapter conveniences, including selecting `se_smoothed`
  directly in `as_eb_input()` and automatically excluding rows below
  accountability thresholds, are deferred.
- Deferred features include user-configurable additions beyond the fixed
  `ALL` alias vocabulary, automatic suppression-report emission,
  mixed-scale diagnostic refinements, `cran-comments.md`, and optional
  GAM REML reproducibility tests.
- Coverage is currently below the 90% v1.0 target. The latest run
  measured total coverage at 83.68%; targeted coverage work remains
  planned before v1.0.
