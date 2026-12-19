# Final motor tariff comparison

## Decision before the test

The validation population comprised 100,302 eligible policies. M2 reduced
Tweedie deviance by 2.49% relative to M1. M3 reduced it by 1.45% and changed
fewer illustrative premiums by more than 25% at equal total premium
(2,661 against 14,537 for M2, each relative to M1).

All four loss A/E ratios exceeded 1.05. The excess loss shortfall explained
85% to 88% of the total shortfall. The sensitivity checks did not resolve
the portfolio calibration failure. M0 remains the provisional comparator
under section 8. No tariff qualifies for unconditional adoption. M2 leads
on primary validation deviance. M3 provides a comparison with fewer large
premium movements. Neither observation overrides the acceptance criteria.

## Single final evaluation

Commit this plan and test_freeze.json before scoring the reserved policies.
Check the manifest again before access. Use the original assignments and
eligibility rules. Keep the training fits of M0, M1, M2 and M3 unchanged.
M3 retains M1 severity and the driver age by bonus-malus frequency interaction.
Use the training 99.5th percentile individual claim cap and flat annual excess
allowance. Score original recorded losses. Retain all eligible observations.

Report exposure-weighted mean Tweedie deviance at power 1.5, loss A/E,
frequency and capped severity diagnostics, substitutions and calibration
by the existing groups. Compare M1 with M0 first. Show M2 and M3 against M1,
and against M0 for context. Use 2,000 paired policy bootstrap draws with
seed 42 and 95% percentile intervals. Apply the same segment support,
deterioration and review rules as in validation. Show the largest-claim
sensitivity with predictions fixed and the M3 to M1 double lift.

Retain the 1% improvement threshold, positive lower interval bound, portfolio
A/E range of 0.95 to 1.05 and review of material segment concerns. Report
the 0.5% and 2% sensitivities. The 0.5% preference for M3 applies only if
both challengers qualify under the protocol. Report any contradiction of
validation findings and reconsider or downgrade conclusions where necessary.
Do not tune, switch the primary treatment or promote a model on test results.

## Commercial comparison

Use the original EUR assumptions. Report unscaled premiums and premiums
adjusted with the five validation multipliers. Decimal strings are for display.
Use freeze_decode on MultiplierHex to recover the exact values. Each string
encodes eight big-endian binary64 bytes as 16 hexadecimal digits. The training
cap and flat allowance use the same convention in cap_hex and flat_hex.
Report the resulting test book
change, which may differ from zero. Keep the 10% and 25% movement thresholds
and the 10% and 20% claims stresses. The synthetic GBP renewal exercise is
separate. The random split cannot establish future profitability.

## Reproduction

Run Rscript scripts/freeze_test_plan.R create once, then use
Rscript scripts/freeze_test_plan.R verify. Creation refuses to overwrite
the manifest. Verification compares the saved text with a fresh reconstruction
from existing training and validation results. The model identifiers refer
to the local targets store. Rebuilding that store can change identifiers.
Investigate any mismatch before proceeding. Keep this record under version
control. It contains aggregate values and fingerprints only.
