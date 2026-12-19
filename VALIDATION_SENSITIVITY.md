# Sensitivity of validation results to large claims

## Decision

None of the 20 combinations of tariff and large-loss treatment met the
portfolio actual-to-expected (A/E) requirement of 0.95 to 1.05. The lowest
A/E was 1.1822. The decision in [VALIDATION_FINDINGS.md](VALIDATION_FINDINGS.md)
therefore stands. M0 remains the provisional comparator. No tariff qualifies
for unconditional adoption.

## Method

The comparisons use the same 100,302 eligible validation policies and
€10,458,757 of original recorded losses. The primary analysis uses a
99.5th percentile cap and a flat annual allowance. Section 6 of the
experimental protocol also specifies a frequency-linked allowance, a
99th percentile cap and an uncapped analysis.

The frequency predictions were held fixed. Alternative severity models
were estimated on the 18,639 training claims using the original model
specifications. M3 retained the M1 severity model at each cap. The
uncapped models received no additional allowance.

| Training percentile | Cap per claim | Training claims above cap | Validation claims above cap | Flat allowance per policy-year |
|---|---:|---:|---:|---:|
| 99.5 | €32,053.61 | 94 | 20 | €42.09 |
| 99 | €15,566.06 | 187 | 46 | €50.49 |

The flat allowance divides the total training excess by training exposure.
The linked method divides it by the fitted training claim count and adds
the result to predicted capped severity. Both recover the same total
training excess. The allocation between policies differs.

## Validation results

Each cell reports exposure-weighted mean Tweedie deviance at power 1.5
followed by portfolio loss A/E. Lower deviance indicates better prediction.
An A/E above one means recorded losses exceeded expected losses.

| Treatment | M0 | M1 | M2 | M3 |
|---|---:|---:|---:|---:|
| 99.5% flat | 91.973 / 1.184 | 86.996 / 1.183 | 84.834 / 1.190 | 85.733 / 1.183 |
| 99.5% linked | 91.141 / 1.184 | 86.136 / 1.182 | 83.474 / 1.190 | 84.835 / 1.183 |
| 99% flat | 92.167 / 1.184 | 87.640 / 1.183 | 85.010 / 1.188 | 86.357 / 1.183 |
| 99% linked | 91.141 / 1.184 | 86.465 / 1.182 | 83.368 / 1.188 | 85.132 / 1.183 |
| Uncapped | 91.141 / 1.184 | 84.119 / 1.224 | 83.420 / 1.301 | 83.141 / 1.223 |

M0 uses a constant severity and its fitted training claim count equals
the observed count. Adding the linked excess per claim to the capped
mean therefore recovers the uncapped mean at either threshold. This
explains the repeated M0 results.

M2 had the lowest deviance under each capped treatment. Without a cap,
M3 had the lowest deviance, 0.33% below M2. Uncapped M3 had an A/E of
1.223. Its deviance reduction of 3.02% against primary M3 had a paired
95% interval from −1.38% to 8.09%. The ranking alone gives limited
evidence for changing the treatment of large claims.

## Prediction and calibration

The following comparisons use M1 under the same treatment as the
reference. The last column sets the largest validation claim of
€1,403,057 to zero, retaining the policy and its other claims. Predictions
are unchanged. The main results retain every recorded claim.

| Treatment | M2 gain over M1 | Paired 95% interval | Gain without largest amount |
|---|---:|---:|---:|
| 99.5% flat | 2.49% | 1.02% to 4.64% | 1.40% |
| 99.5% linked | 3.09% | 1.32% to 5.46% | 1.92% |
| 99% flat | 3.00% | 1.16% to 5.35% | 1.75% |
| 99% linked | 3.58% | 1.47% to 6.26% | 2.25% |
| Uncapped | 0.83% | −2.74% to 3.69% | 1.31% |

Holding M2 and its 99.5% cap fixed isolates the change in allocation.
Linked loading reduced deviance by 1.60% (paired 95% interval 0.37% to
2.93%). The gain fell to 1.15% when the largest claim amount was set
to zero. The linked allowance increased total expected validation losses
by only €1,074 against the primary excess shortfall of €1,428,543.

With the original group membership fixed, M2 A/E fell from 5.290 to
4.620 for drivers under 25 and from 2.669 to 2.288 in the highest M1
risk band. For M1, A/E fell further below one for brands B10 and B3.
All four original flags remained. Rebuilding the bands from linked
reference predictions also flagged M2 in the lowest M1 band, where
M2 A/E was 0.869 against 0.939 for M1. Each of the five individual
challenger A/E intervals included one. These flags warrant review,
especially given the overlap between segments and the influence of
individual claims.

## Interpretation and reproduction

The 95% percentile intervals use 2,000 paired policy bootstrap draws
with fixed predictions. They exclude fitting and selection uncertainty
and are individual intervals across several related comparisons. All
treatments use the same historical holdout. The primary treatment and
decision rules remain fixed for the subsequent investigation.

Run both checks from the project root with the validation targets available.

```sh
Rscript scripts/check_validation_loading.R
Rscript scripts/check_validation_caps.R
```
