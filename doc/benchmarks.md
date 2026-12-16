# Trade computational benchmarks

These measurements compare the last release-preparation commit with the end
of the four-commit refactor. They measure five operations on two small markets.
They do not predict whole-workflow performance on other markets.

| Source | Git revision |
| --- | --- |
| trade before | `dcddcb7d4b740049338e72f264f27306c07851d2` |
| trade after | `03eae0e3ef66b27daebb61e0de09bc15e76e8901` |
| antitrust 1.0.1 | `1972337392273fa2145434acf409ae860561974e` |
| coordination 0.1.0 | `fbb5343042a5b1564927fbe9839e3696e0c5d651` |

## Initial measurements

The original serial run used R 4.6.2 on Linux x86-64 with pkgload 1.5.2.
Times are median milliseconds per call. CPU time combines user and system
time. Reductions use unrounded elapsed times.

| Operation | Elapsed before | Elapsed after | Reduction | CPU before | CPU after |
| --- | ---: | ---: | ---: | ---: | ---: |
| Logit Bertrand calibration | 20.733 | 19.133 | 8% | 20.867 | 19.267 |
| Read fitted baseline prices | 0.733 | 0.067 | 91% | 0.733 | 0.067 |
| Simulate a tariff change | 6.333 | 4.733 | 25% | 6.333 | 4.733 |
| CES monopolistic competition calibration | 10.267 | 10.000 | 3% | 10.333 | 10.000 |
| Solve 20-plant Cournot quantities | 18.867 | 14.267 | 24% | 19.067 | 14.067 |

Reading a stored baseline avoids an equilibrium solve. This produced the
largest relative change, though the absolute saving was under a millisecond.
The small difference in CES calibration time can fall within run-to-run
variation. Timer resolution, machine load and garbage collection affect the
results, especially for short operations. These timings are descriptive and
are never used as test thresholds.

## Verification run

A second serial run with the script below used the same revisions and R
environment. All eight numerical comparisons passed. The maximum absolute
differences were 0.00000228 for the CES elasticity, 0.00000120 for plant
quantities and 0.000000015 for Cournot prices. The other comparisons matched
exactly.

| Operation | Elapsed before | Elapsed after | CPU before | CPU after |
| --- | ---: | ---: | ---: | ---: |
| Logit Bertrand calibration | 20.067 | 20.467 | 20.200 | 20.400 |
| Read fitted baseline prices | 0.600 | 0.067 | 0.667 | 0.067 |
| Simulate a tariff change | 5.333 | 5.067 | 5.333 | 5.067 |
| CES monopolistic competition calibration | 10.600 | 11.933 | 10.400 | 11.933 |
| Solve 20-plant Cournot quantities | 19.067 | 14.467 | 18.800 | 14.533 |

Both runs showed substantial reductions for baseline reads and the Cournot
solve. The scenario improvement varied from 5% to 25%. Logit and CES
calibration were slower in the second comparison, so these observations
do not establish a repeatable speedup for calibration.

## Reproduce the comparison

Run the following command from the trade repository root on a quiet machine.
Use local sibling repositories at `../antitrust` and `../coordination` that
contain the commits above. Git, R, callr, jsonlite, pkgload and the packages'
other installation dependencies must already be available.

```sh
Rscript --vanilla doc/benchmark.R
```

The script extracts the four committed trees into R's temporary directory.
It reads the dependency pins from the archived post-refactor trade tree and
installs those dependencies in a temporary library. Each trade revision runs
in its own R process. No checkout changes or downloads are needed.

The beer market uses 100 units of inside sales. The tariff simulation applies
a 20% consumer-price tariff to the last two products. The Cournot market has
linear inverse demand, increasing marginal costs and a 10% tariff on alternating
plants. The last timing covers a fresh post-policy quantity solve on the
calibrated model.

Before timing, the script compares the fitted demand parameters, prices and
quantities. It stops on missing or nonfinite results, dimension mismatches
or absolute differences above 0.00000001. The CES elasticity and Cournot
outputs allow 0.000005 because the earlier revision optimized the elasticity
numerically and rounded plant cost coefficients. Each operation then runs
three warm-ups followed by seven batches of 15 calls. The script reports
median batch times divided by 15. Installation and model setup for the read,
scenario and quantity benchmarks are outside the timed calls.
