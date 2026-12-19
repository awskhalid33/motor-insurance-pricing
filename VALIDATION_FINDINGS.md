# Independent validation of the motor tariffs

The evaluation procedure was committed in `dac210d` before the validation
results were examined. The random holdout contained 101,702 policies.
Of these, 1,400 were excluded under the primary reconciliation rule.
The remaining 100,302 policies contributed 53,042.43 policy-years of
exposure, 3,880 recorded claims and €10,458,757 of recorded losses.

## Primary decision

M2 had the lowest exposure-weighted mean Tweedie deviance. All four
tariffs underestimated total recorded losses. None met the portfolio
actual-to-expected (A/E) requirement of 0.95 to 1.05. M0 is retained
provisionally for comparison under section 8 of the experimental protocol.
The results do not support unconditional adoption of any tariff.

| Tariff | Deviance | Comparator | Reduction | Paired 95% interval | Loss A/E |
|---|---:|---|---:|---:|---:|
| M0 | 91.9731 | None | | | 1.1839 |
| M1 | 86.9958 | M0 | 5.41% | 2.72% to 8.27% | 1.1828 |
| M2 | 84.8337 | M1 | 2.49% | 1.02% to 4.64% | 1.1905 |
| M3 | 85.7332 | M1 | 1.45% | 0.15% to 2.92% | 1.1834 |

The M3 frequency interaction improved loss cost prediction relative to
M1 in this sample. M3 deviance remained 1.06% above M2. This exceeded the 0.5%
tolerance for preferring M3 if both challengers qualified.
Using alternative improvement thresholds of 0.5% and 2% left the
provisional decision unchanged.

## Source of the shortfall

The cap was €32,053.61 per claim. Each model allocated €42.09 per policy-year
for losses above the cap. Twenty claims exceeded the cap, roughly 0.52% of
all claims. Their excess amounts totalled €3,661,023 against an allowance
of €2,232,480. The shortfall of €1,428,543 accounted for 85.4% to 88.4% of
the total shortfall, depending on the model.

| Tariff | Frequency gap | Capped severity gap | Capped loss A/E | Total shortfall |
|---|---:|---:|---:|---:|
| M0 | −€186,258 | €382,151 | 1.030 | €1,624,435 |
| M1 | −€185,208 | €372,713 | 1.028 | €1,616,048 |
| M2 | −€174,657 | €419,672 | 1.037 | €1,673,557 |
| M3 | −€180,660 | €372,713 | 1.029 | €1,620,596 |

The frequency gap values the difference between observed and predicted
counts at each policy's predicted capped severity. The severity gap
compares observed capped amounts with the amounts predicted for the
observed counts. The common excess shortfall completes the reconciliation.
All four models overpredicted claim counts, partially offsetting their
underprediction of capped severity. Figures are rounded independently.

The largest claim was €1,403,057. Its excess of €1,371,004 represented
96.0% of the net excess shortfall. Setting only this individual claim
amount to zero with predictions fixed reduced the portfolio A/E ratios to
between 1.024 and 1.031. M2's deviance improvement over M1 fell to 1.40%
and M3's fell to 0.84%. The primary comparison retains the claim.

The individual 95% policy bootstrap intervals for portfolio A/E all
included one. For M2 the interval was 0.834 to 1.712. The magnitude of
any persistent underprediction remains uncertain. The protocol applies
the acceptance limits to the observed ratio.

## Segment review

All four supported deterioration flags remained after setting the
portfolio maximum to zero. The last two columns refer to the challenger.

| Comparison | Segment | Reference A/E | Challenger A/E | A/E without maximum | Capped A/E |
|---|---|---:|---:|---:|---:|
| M1 against M0 | Brand B10 | 0.949 | 0.830 | 0.830 | 1.063 |
| M1 against M0 | Brand B3 | 0.856 | 0.792 | 0.792 | 0.869 |
| M2 against M1 | Under 25 | 4.942 | 5.290 | 2.988 | 1.084 |
| M2 against M1 | Highest M1 risk band | 2.489 | 2.669 | 1.905 | 1.144 |

For B10 the largest amount was below the cap. No excess was observed
against the positive allowance. For B3 the overprediction extended to
capped losses. Both M2 groups contained the portfolio maximum and shared
3,084 policies, representing 68.8% of the under-25 group. Their shortfalls
overlap and must not be added. M3 triggered no additional supported
deterioration flags relative to M1.

## Scope and reproduction

The conclusions concern recorded losses on eligible policies in a random
historical holdout. The bootstrap used 2,000 paired policy samples with
fixed predictions. It does not capture model fitting or selection uncertainty.
The loss decomposition and segment influence checks are explanatory
diagnostics conducted after validation. The primary selection rules remain
unchanged. The alternative large-loss and reconciliation treatments require
separate assessment before the final test comparison.

The primary results are in `outputs/tables/validation_*.csv`. To reproduce
the review from the completed validation targets, run the following commands
from the project root.

```sh
Rscript scripts/check_validation.R results
Rscript scripts/diagnose_validation_losses.R
```
