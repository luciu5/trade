## trade 0.8.7

This maintenance update from 0.8.6 corrects Cournot calibration,
plant-level tariff accounting, capacity constraints and multiproduct
summaries. The solver uses BB directly. The retired launcher has no
dependency on the archived GUI and the stats import excludes simulate.

In addition to the legacy stack, R CMD check passed with published
antitrust 0.99.33 and development antitrust 1.0.1 in separate libraries.
The reference manual runs both Logit Cournot examples during knitting.

## Verification on 2026-12-16

R-devel r91103, Debian 13, x86_64. R CMD check --as-cran with online
incoming checks enabled. No errors, warnings or notes. The reference manual was rebuilt from its R Markdown source.

Tested archive SHA-256

`2dcf18c93a5bd85baec09727aae4400339b7eaf43818216f5be5cabac829af49`
