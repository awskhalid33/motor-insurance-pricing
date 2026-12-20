# Record dependence and claims data quality

Supplementary analysis of the French motor pricing review, 20 December 2026

## Decision

The evidence continues to support M1 over M0 on predictive accuracy. M2 achieved a further improvement over M1 on validation, including among records with no matching run in the eligible training sample. The original portfolio calibration requirement remains unmet. M0 remains the provisional comparator. No candidate is recommended for implementation.

These checks followed the final evaluation of [v1.0.0](../FINAL_TEST_FINDINGS.md). The [original protocol](../EXPERIMENTAL_PROTOCOL.md), assignments, predictions, thresholds and decisions remain unchanged. All comparisons below are exploratory.

## Dependence between records

A run comprises neighbouring records in ascending numerical IDpol order that match on all nine rating characteristics. Gaps between identifiers are allowed. The full source ordering is retained before splitting or excluding records. An isolated record forms a group of one.

There were 96,478 adjacent matches. Ten shuffles within blocks of 1,000 sorted records produced between 196 and 261 matches. The ordering contains substantial structure. Several periods of one contract could explain some matches. Sorting by risk characteristics could also produce matching records. The available fields do not establish a common policyholder.

| Group | Groups | Records | Groups over one policy-year |
|---|---:|---:|---:|
| One record | 496,218 | 496,218 | 1,217 |
| Multiple records | 85,317 | 181,795 | 102 |
| Total | 581,535 | 678,013 | 1,319 |

Before exclusions, 20,213 of 101,702 reserved test records shared a run with at least one training record. Of those, 19,795 shared a run with an eligible training record. These figures describe the original split. They include quarantined test records. The split separates identifiers. Independence at the underlying contract level remains uncertain.

## Validation sensitivity

A shared run contains at least one eligible training record. Of 100,302 eligible validation records, 19,700 shared a run. They accounted for 19.64% of records, 12.83% of exposure and 7.76% of losses. Restricting the sample changes the risk mix.

| Validation sample | Records | M1 vs M0 | M2 vs M1 | M3 vs M1 |
|---|---:|---:|---:|---:|
| All | 100,302 | 5.41% | 2.49% | 1.45% |
| Shared | 19,700 | 2.29% | 0.86% | 0.21% |
| No shared run | 80,602 | 5.78% | 2.69% | 1.60% |
| Excluding only shared runs of at most one year | 80,643 | 5.78% | 2.69% | 1.60% |

Entries are reductions in exposure-weighted Tweedie deviance. Each comparison uses the same records for both tariffs. The improvements persisted after excluding shared runs. This exercise cannot isolate the effect of possible dependence on model fitting.

The largest validation claim of €1.403 million was in the group with no shared run. Setting only this amount to zero with predictions fixed reduced M2's advantage over M1 from 2.69% to 1.47% in that group. M3's advantage fell from 1.60% to 0.92%. The primary results retain every recorded amount.

## Uncertainty

The original paired bootstrap resampled individual validation records. The sensitivity resamples whole runs of validation records, summing the deviance contributions within each run. All tariffs use the same draws. A common exposure denominator cancels in each relative comparison. The table shows 95% percentile intervals from 2,000 draws with seed 42.

| Comparison | All records, by record | All records, by run | No shared run, by run |
|---|---:|---:|---:|
| M1 vs M0 | 2.724% to 8.265% | 2.707% to 8.120% | 2.804% to 8.770% |
| M2 vs M1 | 1.022% to 4.639% | 0.973% to 4.631% | 1.005% to 5.120% |
| M3 vs M1 | 0.153% to 2.924% | 0.142% to 2.930% | 0.098% to 3.214% |

Only 4,487 validation rows belonged to the 2,222 runs with multiple eligible validation observations. Resampling 98,037 groups gave similar intervals. The M2 lower bound crossed 1% but remained positive. The protocol applied 1% to the point estimate and zero to the lower bound. Small changes in percentile endpoints are also subject to simulation error. Fitted models remain fixed, so these intervals exclude refitting and selection uncertainty.

## Claims data quality

Among 23,851 training records with a positive reported count, 6,301 had no matched amount. Of these, 6,232 had identifiers up to 24,800. The missing rate was 96.95% in this range and 0.40% above it. The cutoff was chosen after inspecting the data. The concentration warrants investigation of source extraction and linkage.

Repeating the availability regression in the original training folds above the cutoff reduced AUC from 0.759 to 0.730. Brier skill relative to the fold-specific constant benchmark fell from 19.36% to 0.58%. Only 69 missing cases remained. The residual ranking signal offers limited improvement in probability prediction under this measure. The cause of missing amounts remains unresolved.

Of 18,639 training claims, 2,148 equalled €1,128.12 and 3,374 equalled €1,204. Together these accounted for 29.63%. A continuous Gamma model cannot reproduce these concentrations exactly. The conditional mean can still be useful for pricing. No particular settlement mechanism is assumed.

## Capped loss calibration

The ratio of recorded to predicted capped costs ranged from 1.028 to 1.037 on validation and 1.030 to 1.043 on test. All eight ratios exceed one. Each lies inside the numerical tolerance used for total losses. This supplementary comparison does not replace the original assessment on uncapped outcomes.

The calculation subtracts the common annual allowance times exposure from each model's expected total loss. M0's constant severity permits reconstruction of the observed capped total from its saved mean prediction, claim count and capped severity ratio. For varying severities, multiplying frequency and severity ratios generally gives a different answer because the severity ratio uses the observed claim mix.

## Reproduction

From the project root, with the existing training and validation targets available, run

```sh
Rscript --vanilla supplement/test.R
Rscript supplement/build.R build
Rscript supplement/build.R check
```

The synthetic tests use base R. The build reads cached targets and aggregate tables. The only new regression fits are the training availability diagnostics. Test comparisons use saved aggregates. No reserved policies are scored. The ten tables in [tables](tables/) are separate from the 89 original pipeline tables. When the directory exists, either mode compares the regenerated files with the saved files and leaves them unchanged.
