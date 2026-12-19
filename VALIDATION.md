# Independent validation of the four pricing models

This implementation follows sections 2 to 8 of EXPERIMENTAL_PROTOCOL.md.
The training specifications are recorded up to commit cde5cf8. The
comparison uses a random holdout from the same historical population.
It provides no evidence of stability over calendar time.

## Before opening the validation results

Run the unit tests and build only the validation_setup target. It checks
the configuration and scores the eligible training policies with the four
saved tariffs. The fitted training deviances are compared with the earlier
rounded results. All scoring functions receive the nine permitted risk
characteristics, an identifier for matching and exposure. No outcome is
passed to a scoring function.

Review the training checks and commit the evaluation code before running
the full pipeline. The validation_data target selects only the validation
partition from the reconciled data. It checks membership against the fixed
split and verifies the claims belonging to each eligible policy.

## Performance and uncertainty

The 99.5th percentile cap and the annual allowance come from training.
Gamma deviance uses individual validation amounts capped at the training
threshold. Loss cost deviance uses the uncapped policy losses with power
1.5 and exposure weights. A positive gain means that the challenger has
the lower mean deviance.

Each of 2,000 bootstrap samples uses the same policy indices for all four
tariffs. The ratios of summed deviance contributions are equivalent to the
ratios of exposure-weighted means because the exposures are paired. The
95% percentile intervals condition on the fitted models. They exclude
estimation and model selection uncertainty. PositiveDrawPct is descriptive.

One influence calculation sets only the largest individual validation
claim amount to zero and holds the predictions fixed. The primary analysis
retains all eligible claims. If the maximum is tied, the first occurrence
in the severity data is used. The M3 to M1 double-lift table shows the
effect in the corresponding band. Its other bands retain their losses.

## Calibration and selection

M0 defines the predicted risk bands and expected claim counts for the M1
comparison. M1 defines them for both challenger comparisons. Exposure
midpoints keep equal scores together. Scores are rounded to 12 significant
digits for grouping to remove numerical noise from annualisation. There
may be fewer than ten occupied bands. The same convention applies to the
ratio of M3 to M1 annual loss costs for the double-lift table.

Calibration intervals resample policies within each fixed segment. They
are individual 95% intervals. Segments can overlap. The review rule requires
at least 1,000 policy-years and 100 reference expected claims. Challenger
loss A/E must be outside 0.90 to 1.10 and the absolute distance from one
must increase by more than 0.05 to trigger a flag in a supported segment.
All flags remain open for investigation. Review the other segments for
evidence of limitations even when they have insufficient support.

The primary aggregate criteria require at least 1% lower deviance, a
positive lower confidence bound and portfolio loss A/E from 0.95 to 1.05
inclusive. The 0.5% and 2% sensitivity thresholds apply at both stages.
The provisional comparison retains M0 if M1 fails the aggregate criteria.
A supported M1 flag holds the reference decision for review. With M1
established, a flagged challenger is held for review. Where both challengers
qualify, M3 has preference when its deviance is at most 1.005 times M2's.

The provisional preference does not authorise adoption. Investigate flags,
large claims, alternative loadings and caps, reconciliation assumptions
and commercial implications separately. No test scoring, model tuning,
commercial adjustment or automatic adoption is performed by this stage.
Record the selection and freeze the relevant assumptions before the single
final test comparison.
