# Pricing analysis reproducibility

## 1. Scope

The pricing analysis was reproduced on 20 December 2026 in a separate
checkout before the author email was replaced in Git history. The
corresponding commit in this repository is
`7e27f8facd0b3465f6d364a6806a8ba50c01f852`. Its tracked files match
the original checkout byte for byte.

The email change produced new commit and tag identifiers. The project
trees matched across all 35 original commits. Both annotated version
tags refer to the corresponding revisions. The current documentation
uses the new identifiers. Archived documents at the original tags
retain the earlier references. The history check compared files and
did not repeat the analytical rebuild.

The purpose was to establish whether the original
training and validation results could be recovered
from the verified source datasets without relying
on the existing analytical pipeline cache.

## 2. Computing environment

| Component | Specification |
|---|---|
| R | 4.5.2 |
| Platform | aarch64-apple-darwin20 |
| renv | 1.3.1 |
| targets | 1.12.1 |
| XGBoost | 3.2.1.1 |
| Random seed | 42 |

The recorded package environment was restored using
renv. The required packages were available through
the local package cache.

## 3. Data verification

The original frequency and severity datasets were
copied into the independent checkout and verified
against the recorded SHA-256 checksums.

| Dataset | File size in bytes |
|---|---:|
| freMTPL2freq | 36,288,567 |
| freMTPL2sev | 376,555 |

Both files passed verification. The original source
files were retained without modification.

The recorded checksums and acquisition details are
available in data_manifest.yml.

## 4. Analytical reproduction

The committed top-level CSV tables were retained
separately before execution. The analytical pipeline
was then rebuilt from an empty targets store.

All 155 declared targets completed successfully.
No targets were skipped and no outdated targets
remained following execution.

The pipeline completed in 19 minutes and 13.2 seconds.

The investigation reproduced the data reconciliation,
training partitions, model estimation, cross-validation,
large-loss sensitivities, model explanations, independent
validation and commercial pricing calculations.

The two convergence retries in the uncapped Gamma
severity sensitivity analysis were also reproduced.

## 5. Comparison of results

The regenerated CSV files were compared with the
committed analytical results.

| Comparison | Files |
|---|---:|
| Identical at byte level | 89 |
| Equivalent only within numerical tolerance | 0 |
| Missing or additional files | 0 |
| Unresolved differences | 0 |

All 89 top-level analytical tables were identical
at byte level.

A separate clean-checkout exercise reproduced both
HTML publications at byte level, resolved all 28
relative README links and successfully executed
the automated test suite.

## 6. Independent test protection

The final test evaluation was excluded from the
analytical rebuild.

The original evaluation plan, model assumptions,
decision criteria and published final test results
were preserved.

The ten final test tables are outside the population
of 89 analytical tables compared above.

## 7. Limitations

The exercise establishes reproducibility on the
recorded computing platform using the verified
source data and locked package environment.

Reproduction on a different operating system,
processor architecture or package environment
has not been established.

The exercise does not establish the suitability
of any tariff for commercial implementation.

## 8. Supplementary checks after the final evaluation

The original rebuild predates the supplementary analyses. Its 89-table comparison excludes the ten record and calibration tables and three severity tables. The separate checks below require the existing training and validation targets. Run them from the repository root.

```sh
Rscript --vanilla supplement/test.R
Rscript supplement/build.R check
Rscript --vanilla supplement/severity/review.R test
Rscript supplement/severity/review.R check
```

The supplemental checks compare CSV contents byte for byte. The severity check verifies the presence of the figure. It does not compare PNG bytes. The published final evaluation is preserved.
