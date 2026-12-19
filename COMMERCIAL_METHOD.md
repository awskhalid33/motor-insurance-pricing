# Commercial review of the validation tariffs

## Scope

This illustration uses the four primary annual risk costs for the same
eligible validation policies. M0 is the constructed reference. M1 is
also used to assess the incremental effect of M2 and M3. There is no
observed incumbent premium. The exercise does not change the model
selection decision or estimate prospective insurer profitability.

## Annual premiums

All monetary amounts are in euros before tax. Let R denote annual
expected claim costs, including the existing excess allowance. The
illustration assumes no reinsurance and annual fixed expenses of €30.
Commission, variable expenses and the target profit margin are 10%,
5% and 5% of premium respectively. The annual premium is

    P = (R + 30) / (1 - 0.10 - 0.05 - 0.05).

For an annual risk cost of €300, the premium is €412.50. The script
uses the pricing inputs in config.yml. It rejects a non-positive
denominator and any non-zero reinsurance premium. Adding reinsurance
would require an explicit allowance for recoveries.

Earned premium is annual premium multiplied by observed policy-years.
Annual fixed costs are prorated on the same basis. No intermediate
rounding is applied. The annual portfolio average is total earned
premium divided by total exposure.

## Revenue neutrality and movements

Unscaled premiums show the effect of each tariff at its own modelled
price level. For each comparison, the revenue-neutral illustration
multiplies the entire challenger quote by the ratio of reference to
challenger earned premium. Only validation prices and exposures enter
this calculation. The resulting five factors are specific to their
reference and challenger.

Retain the validation factors at full precision for the final test.
The final comparison should report any difference in earned premium
after applying those factors to the test book. Re-estimating them on
the test book would conceal that difference.

The movement table gives percentages of policies within each group.
A change of exactly 10% remains within the central band. The shares
beyond 25% are subsets of the shares beyond 10%. BookChangePct measures
the change in total earned premium. It can differ from the average
percentage change across policies. Driver age and vehicle power are
separate breakdowns of the same book.

## Claims inflation

The recorded loss ratio divides total original validation losses by
earned premium. The illustrative result deducts those losses, annual
fixed costs, commission and variable expenses from earned premium.
The target margin is a pricing objective and is not deducted as a cost.

The stresses increase recorded losses by 10% and 20% at unchanged
premiums, exposures and take-up. RestoreOriginalLRPct measures the
premium increase required to recover the original recorded loss ratio.
Under a uniform proportional shock this equals the inflation rate.
ReachTargetMarginPct instead solves for the change from the unscaled
premium needed to achieve the assumed margin using stressed losses.
Even with zero inflation that change may be material.

A revenue-neutral challenger has the same aggregate validation premium
as its reference. Its aggregate stress results therefore equal those
of the reference under the shared cost assumptions. The distribution
of premium and loss ratios between groups can still differ.

## Reproduction

Run the following commands at the project root.

```sh
Rscript scripts/run_tests.R
Rscript -e 'targets::tar_make(names = commercial_validation_tables)'
Rscript scripts/check_commercial_validation.R
```

The four aggregate CSVs in outputs/tables cover premiums, multipliers,
movements and stresses. The analysis reads no test outcomes and produces
no policy-level export.
