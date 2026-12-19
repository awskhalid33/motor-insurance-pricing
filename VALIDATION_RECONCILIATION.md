# Sensitivity to policy reconciliation

## Conclusion

M2 had the lowest loss cost deviance in all four recorded-loss scenarios,
followed by M3, M1 and M0. The portfolio actual-to-expected loss ratios
ranged from 1.182 to 1.190. None met the 0.95 to 1.05 requirement.
The [primary validation decision](VALIDATION_FINDINGS.md) therefore stands.
M0 remains the provisional comparator. No tariff qualifies for unconditional
adoption.

## Method

The original partitions, model specifications and boosting rounds were
retained. Each scenario used its own training observations to estimate
the parameters, the 99.5th percentile claim cap and the flat annual excess
allowance. The primary refit reproduced the saved predictions for all four
models. No test observations were used.

| Scenario | Training policies | Validation policies | Validation policy-years | Validation claims |
|---|---:|---:|---:|---:|
| Primary | 468,308 | 100,302 | 53,042.43 | 3,880 |
| Strict count agreement | 468,308 | 100,301 | 53,041.61 | 3,879 |
| Exposure capped at one year | 468,308 | 100,302 | 53,021.15 | 3,880 |
| All policies, recorded claims | 474,609 | 101,702 | 53,762.84 | 3,880 |
| All policies, reported counts only | 474,609 | 101,702 | 53,762.84 | 5,358 |

Strict reconciliation excluded one validation policy with 0.82 policy-years
of exposure and one recorded claim of €543.33. The training data were
unchanged. Capping exposure reduced training exposure by 96.62 policy-years
and validation exposure by 21.28 policy-years.

The all-policy scenario restored 6,301 training and 1,400 validation
policies with positive reported counts but no matched severity records.
These policies contributed exposure and zero recorded loss. Their
financial cost remains unknown. This scenario measures recorded claims
and cannot establish the cost of the missing incidents.

## Within-scenario comparisons

Gains are percentage reductions in exposure-weighted mean Tweedie deviance
at power 1.5. The interval and final column refer to M2 against M1. The
intervals use 2,000 paired policy bootstrap samples with fixed predictions.
The final column sets only the largest validation claim amount to zero.

| Scenario | M1 vs M0 | M2 vs M1 | M3 vs M1 | M2 paired 95% interval | M2 without largest amount |
|---|---:|---:|---:|---:|---:|
| Primary | 5.41% | 2.49% | 1.45% | 1.02% to 4.64% | 1.40% |
| Strict | 5.41% | 2.49% | 1.45% | 0.99% to 4.68% | 1.40% |
| Exposure capped | 5.41% | 2.47% | 1.45% | 1.00% to 4.65% | 1.38% |
| All recorded | 5.37% | 2.61% | 1.46% | 1.06% to 4.74% | 1.51% |

The lower confidence bound must exceed zero under the protocol. The 1%
threshold applies to the point estimate. M2 met both conditions against
M1 in each scenario. The calibration requirement remained unmet. With
the largest amount set to zero, the M3 gain over M1 fell to approximately
0.84% in all four scenarios. The primary analysis retains that claim.

## Comparison on a common population

The following deviances use the same 100,301 validation policies with
matching counts, their original exposures and their recorded losses.
This comparison isolates the effect of changing the fitted tariffs.

| Training scenario | M0 | M1 | M2 | M3 |
|---|---:|---:|---:|---:|
| Primary | 91.9743 | 86.9970 | 84.8349 | 85.7343 |
| Strict | 91.9743 | 86.9970 | 84.8349 | 85.7343 |
| Exposure capped | 91.9752 | 86.9995 | 84.8492 | 85.7362 |
| All recorded | 91.9944 | 87.0491 | 84.7742 | 85.7708 |

On their respective validation populations, M2 deviance fell from
84.8337 to 84.2688 when all policies were included, a reduction of 0.67%.
On the common population the reduction was only 0.072%. Much of the
apparent change therefore reflects the composition of the assessment
population. The paired intervals above compare tariffs within a scenario
and do not measure uncertainty in this difference between refits.

## Reported frequency

The original count field contained 5,358 reported validation claims,
1,478 more than the matched count. M2 had the lowest reported-count
Poisson deviance per policy-year at 0.57078, compared with 0.59101 for
M1, 0.58974 for M3 and 0.61774 for M0. The predicted counts exceeded the
reported counts for all four tariffs. The count ratios ranged from
0.985 to 0.987.

The reported and recorded counts define different responses. Their raw
deviances are unsuitable for comparing performance across those responses.
No severity or loss cost was assigned to the reported-count analysis.
Agreement in the model ranking does not rule out selection bias.

## Reproduction

Run the diagnostic from the project root with the validation targets available.

```sh
Rscript scripts/check_validation_reconciliation.R
```
