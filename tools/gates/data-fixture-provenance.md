# Data and regression-fixture provenance

This note defines the maintainer workflow for the artifacts pinned in
`data-fixture-provenance.csv`. It distinguishes validation from regeneration.

## Simulated example panel

`prek_sim` is generated from design constants declared in
`inst/scripts/build-prek-sim.R`. The builder reads no external file, so there
is no source to obtain, validate, or protect. Run the audit from a Git checkout
with a fresh output directory.

```sh
Rscript --vanilla tools/ci/audit-data-fixture-provenance.R \
  --out-dir=/tmp/sitemix-data-fixture \
  --replay-public-data=TRUE
```

The audit rebuilds the four public artifacts into a fresh temporary directory
and compares them against the tracked files. A `--source` argument is still
accepted for backward compatibility but is ignored.

R's serialized `.rda` and `.rds` bytes include writer-version metadata. A
replay under a different R writer can therefore be object-identical while its
file hash differs. Object/content identity is the blocking replay contract.
The currently shipped file hashes remain independently pinned. CSV and plain
text are expected to replay byte-for-byte from the recorded builder.

Use the following command to skip regeneration of the four public files.

```sh
Rscript --vanilla tools/ci/audit-data-fixture-provenance.R \
  --out-dir=/tmp/sitemix-data-fixture-public-only \
  --replay-public-data=FALSE
```

A passing checksum-only result must say that replay was not attempted and must
not make a rebuild claim.

The shipped design record must
not acquire administrative-source vocabulary, and no path in the built source
package may look like a restricted or confidential input.

## Regression baseline and review CSVs

`tests/testthat/_data/regression/regression-baselines.rds` is the protected
numeric baseline. The automated audit never calls
`regression_build_baselines()` and never executes
`tools/ci/build-regression-baselines.R`. It reads the protected RDS and
calls only `regression_write_review_csvs()` into a fresh temporary directory.
The five generated review CSVs must be byte-identical to the tracked files.

Maintainers follow these steps for numeric baseline regeneration.

1. Obtain explicit authorization and document the statistical reason.
2. Load the source package with `pkgload` and check the source version and origin.
3. Write the candidate outside the tracked fixture directory.
4. Compare the numbers, schema and human-readable CSVs with the baseline.
5. Review the changelog and regression tests.
6. Replace the old baseline only after approval.

## Repository and source package

The audit checks that Git tracks both builders and all 18 artifacts listed in
`tests/testthat/_data/test-architecture/fixture-provenance.csv`. This broader
inventory includes the two internal test architecture tables and the smoothing
simulation reference. The focused
12-row manifest independently checks both builders, the four public artifacts,
the protected baseline, and five review CSVs against MD5 and SHA-256 hashes.

Both audit modes build a temporary source archive and verify that it includes
15 of the 18 artifacts with the expected MD5 hashes. The archive includes
only `build-prek-sim.R` under `inst/scripts/`.
The regression builder, gate files, internal test architecture tables, smoothing
simulation reference and audit scripts stay in Git. The audit checks the Git index without modifying it.
