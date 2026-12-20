# Final independent motor tariff evaluation

## Recommendation

Retain M0 provisionally as the constructed comparator. No tariff meets the
conditions for unconditional adoption. M2 achieved the lowest test deviance,
although it underestimated losses in several supported groups. The test
provides weaker evidence for the M3 interaction than validation did.

The plan and assumptions were committed in `6786b38` and the evaluation
script in `d3b375a` before scoring. The script verified the freeze and
reproduced the validation predictions for all four models. Of 101,702
reserved policies, 1,415 were quarantined under the original rule. The
100,287 eligible policies contributed 53,124.54 policy-years, 3,925 claims
and €8,204,383 of recorded losses. M2 required no categorical substitutions.

## Predictive performance

The primary measure is exposure-weighted mean Tweedie deviance at power 1.5.
Positive gains indicate lower deviance relative to the specified comparator.
Intervals use 2,000 paired policy bootstrap draws with the fitted models fixed.

| Model | Test deviance | Comparator | Validation gain | Test gain | Test 95% interval | Test loss A/E |
|---|---:|---|---:|---:|---:|---:|
| M0 | 82.2110 | None | | | | 0.9278 |
| M1 | 78.9417 | M0 | 5.41% | 3.98% | 2.66% to 5.43% | 0.9314 |
| M2 | 77.8817 | M1 | 2.49% | 1.34% | 0.67% to 2.01% | 0.9366 |
| M3 | 78.8093 | M1 | 1.45% | 0.17% | −0.15% to 0.53% | 0.9309 |

M1 and M2 cleared the 1% point estimate and positive lower bound requirements
in their respective comparisons. The M2 interval includes improvements below
1%. Setting the largest test claim (€211,204) to zero and holding predictions
fixed left M2's gain over M1 at 1.39%. The primary results retain this claim.

M3's gain over M1 fell below even the 0.5% sensitivity threshold. The interval
includes zero. The interaction moved predictions towards recorded experience
in both extreme bands of the M3 to M1 risk cost ratio. In the highest band,
M3 predicted €263.72 per policy-year and M1 predicted €220.39 against
€261.57 recorded. In the lowest band the corresponding values were €200.34,
€235.18 and €166.05. These local improvements did not establish a material
portfolio-wide gain.

## Calibration and large claims

All four validation loss A/E ratios exceeded 1.18. All four test ratios fell
below 0.95. The direction of the error reversed. The 0.95 to 1.05 requirement
therefore failed in both samples. M1 did not qualify as a replacement for M0.
Neither the 0.5% nor the 2% improvement sensitivity changes the conclusion.

| Loss component | Validation | Final test |
|---|---:|---:|
| Recorded losses | €10.459m | €8.204m |
| Recorded losses up to the training cap | €6.798m | €6.804m |
| Recorded excess above the cap | €3.661m | €1.400m |
| Flat excess allowance | €2.232m | €2.236m |
| Recorded excess less allowance | +€1.429m | −€0.836m |

The test split between capped and excess losses is an approximate
reconstruction from the rounded aggregate results. M0 uses constant capped
severity. Multiplying 3,925 claims by its fitted capped mean of €1,653.5009
and its test capped severity A/E of 1.048442 gives approximately €6.804m.
Subtracting this from recorded losses gives the excess. The allowance is
€42.08856 multiplied by exposure in policy-years. Figures are rounded independently.

For M2, the test allowance exceeded recorded excess by approximately €836,000.
Recorded capped losses exceeded predicted capped losses by about €280,000.
Together these explain why total predicted losses exceeded recorded losses
by about €556,000. The two samples provide little support for carrying a
uniform upward correction from validation into another portfolio.

## Segment review

The following comparisons triggered the pre-specified review rule. The groups
overlap and the flags do not constitute separate significance tests.

| Comparison | Segment | Reference A/E | Challenger A/E | Also flagged in validation |
|---|---|---:|---:|---|
| M0 to M1 | Brand B10 | 0.766 | 0.668 | Yes |
| M1 to M2 | Drivers under 25 | 1.485 | 1.599 | Yes |
| M1 to M2 | Vehicle power 10 and above | 1.264 | 1.315 | No |
| M1 to M2 | Brand B11 | 1.262 | 1.371 | No |
| M1 to M2 | Highest M1 risk band | 1.218 | 1.303 | Yes |

M2 overestimated aggregate losses while underestimating losses for drivers
under 25 and the highest M1 risk band in the test sample. Both groups also
showed deterioration relative to M1 in validation. M3 generated no supported
review flags against M1. Its aggregate calibration and improvement criteria
still failed.

## Illustrative premium movements

The five validation multipliers were carried forward without re-estimation.
The table compares each adjusted challenger with M1 on the same test policies.

| Challenger | Total earned premium change | Policies moving over 10% | Policies moving over 25% |
|---|---:|---:|---:|
| M2 | +0.081% | 50.87% | 14,536 (14.49%) |
| M3 | +0.084% | 14.06% | 2,699 (2.69%) |

The small changes in total premium conceal substantial individual movements.
The 25% counts sum increases and decreases and are included in the 10% figures.
They are reconstructed from the published policy percentages. No incumbent
premium or policyholder response is observed.

At unscaled premiums the illustrative test margins ranged from 9.29% to
9.89%. A 10% increase in claims reduced them to 2.95% to 3.60%, below the
5% target. A 20% increase produced negative margins for all four tariffs.
The negative validation margins and positive test margins illustrate the
sensitivity of the result to the claims sample.

## Scope

This random holdout assesses the frozen tariffs on eligible historical
French policies. The reconciliation exclusions and unresolved missing
claim amounts limit generalisation. The analysis cannot establish future
profitability, performance over time or UK regulatory compliance. Any further
model development requires fresh independent evidence. The final test sample
should remain outside subsequent tuning.

The ten aggregate tables are in `outputs/tables/final_test/`. The frozen
decision and model specifications remain unchanged.
