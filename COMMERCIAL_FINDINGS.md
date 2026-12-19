# Commercial review of the validation results

## Decision

Retain M0 as the provisional comparator. M2 achieved the lowest primary
validation deviance, but all four tariffs underestimated recorded losses.
The pricing illustration gives no basis for adopting a tariff or imposing
a uniform increase on a live portfolio.

![Loss costs and premium redistribution](outputs/figures/commercial_validation_review.png)

## Premium adequacy

Across 100,302 policies and 53,042.43 policy-years, recorded losses totalled
€10.46 million. The table uses unscaled premiums under the assumptions in
[COMMERCIAL_METHOD.md](COMMERCIAL_METHOD.md). Annual premiums are weighted
by exposure. The final column sets the single largest recorded claim to
zero and keeps every premium, expense and other claim unchanged.

| Tariff | Annual premium | Recorded loss ratio | Result | Margin | Margin without largest amount |
|---|---:|---:|---:|---:|---:|
| M0 | €245.69 | 80.25% | −€972,835 | −7.46% | 3.30% |
| M1 | €245.89 | 80.19% | −€963,924 | −7.39% | 3.37% |
| M2 | €244.53 | 80.63% | −€1,025,028 | −7.90% | 2.91% |
| M3 | €245.78 | 80.22% | −€968,756 | −7.43% | 3.33% |

The €1.403 million claim exceeded the illustrative deficit under every
tariff. Removing its amount reversed the sign of each result, although
each margin remained below 5%. Large claims are part of the insured risk.
The primary results retain this amount. The sensitivity illustrates the
uncertainty in using one historical holdout to assess future margins.

## Redistribution

Each challenger was scaled to match the earned premium of the stated
reference using the validation exposures. The thresholds measure absolute
changes in individual annual quotes. The larger changes are included
within the smaller threshold counts.

| Reference | Challenger | Over 10% in either direction | Over 25% in either direction |
|---|---|---:|---:|
| M0 | M1 | 74,673 (74.45%) | 35,173 (35.07%) |
| M0 | M2 | 74,684 (74.46%) | 34,838 (34.73%) |
| M0 | M3 | 75,606 (75.38%) | 34,664 (34.56%) |
| M1 | M2 | 51,130 (50.98%) | 14,537 (14.49%) |
| M1 | M3 | 14,333 (14.29%) | 2,661 (2.65%) |

Relative to M1, M2 reduced primary validation deviance by 2.49% and M3
by 1.45%. Moving from M1 to M2 would increase 9,464 quotes and reduce
5,073 by more than 25%. For M3 the corresponding counts were 1,314 and
1,347. The smaller movements for M3 apply to the M1 comparison. Relative
to M0 both challengers changed about 35% of quotes by more than 25%.

Among 4,482 drivers under 25, the neutral move from M0 to M2 increased
total earned premium by 4.26%. This aggregate concealed 1,726 decreases
and 1,267 increases exceeding 25%. Recorded losses were 385.67% of the
resulting premium. The concentrated large losses in this group warrant
further investigation before any segment adjustment.

The transfer table sums exposure-weighted premium increases and decreases
separately. They agree because total earned premium is fixed. TransferPct
uses the increases divided by reference earned premium. Adding both sides
would count the same redistribution twice.

## Model disagreement

The chart groups policies in ascending order of the ratio of M3 to M1
predicted annual risk cost, with approximately equal total exposure.
In the lowest band M3 predicted €200 against M1's €235 and recorded
losses of €165 per policy-year. In the highest band M3 predicted €267
against M1's €223 and recorded losses of €748. Setting the largest amount
to zero reduced the last figure to €483. M3 moved towards observed
experience at both extremes, but substantial underprediction remained
in the highest band. The chart uses risk costs before expenses. The
adjacent table uses commercial premiums after scaling.

## Claims inflation

At fixed premiums a 10% increase in recorded losses reduced the M2 margin
to −15.97%. A 20% increase reduced it to −24.03%. The table gives
illustrative increases from the original unscaled premiums needed to
achieve a 5% margin at each level of recorded losses.

| Tariff | Original losses | 10% stress | 20% stress |
|---|---:|---:|---:|
| M0 | 15.58% | 25.61% | 35.64% |
| M1 | 15.49% | 25.51% | 35.54% |
| M2 | 16.13% | 26.21% | 36.29% |
| M3 | 15.54% | 25.57% | 35.59% |

Restoring the original recorded loss ratio requires a premium change equal
to the proportional claims stress. The higher figures above also address
the original gap to the target margin. These calculations assume unchanged
take-up, risk mix and expense rates. No incumbent premiums or customer
responses were observed. The validation multipliers remain fixed for the
final test comparison.

## Reproduction

```sh
Rscript -e 'targets::tar_make(names = c(commercial_impact_tables, commercial_review_figure))'
Rscript scripts/check_commercial_impact.R
```
