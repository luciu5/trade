# trade test tiers

`TRADE_TEST_TIER` selects `fast`, `extended`, or `nightly`. An unset variable
selects `fast` for local runs. The trade workflow runs `fast` on pushes,
`extended` on pull requests, and `nightly` on the schedule. Manual runs can
select `extended` or `nightly`. Higher tiers include lower-tier tests.

- **fast:** direct tariff/Cournot FOCs, tariff accounts, numerical oracles,
  public lifecycle, representative promotion, sequential policy, and deterministic
  BLP integration-state checks.
- **extended:** exhaustive registered promotion routes and output-game policy
  matrices, plus BLP calibration against supplied integration points and weights.
- **nightly:** both Gauss-Hermite and Monte Carlo BLP parameter-recovery runs,
  plus the migration-only supplied-parameter parity matrix. This parity matrix
  is migration parity B (temporary); remove it after the first antitrust
  release at or above 0.99.42 becomes the supported dependency baseline.

The prior all-tests baseline was 143 `test_that()` blocks and 113.7 seconds
under local source loading; two BLP calibration blocks consumed 82.6 seconds.
Tiering preserves these statistical and integration checks while making routine
failures faster to detect. `testthat` skips tiered blocks before constructing
fixtures or solving.

The workflow records the selected tiers and resolved Git SHAs for antitrust,
coordination, and trade in its job summary and source-provenance artifact.

For manual release certification, set `release_certification` to `true`.
Copy the full commit SHAs from `ci/release-dependencies.json` into `antitrust_release_sha`
and `coordination_release_sha`. The workflow checks both against the
manifest and the package's `DESCRIPTION` Remotes. The `antitrust_ref` and
`coordination_ref` inputs apply only to development runs.
