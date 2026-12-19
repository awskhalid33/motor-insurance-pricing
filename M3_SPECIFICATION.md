# M3. Frequency interaction with the original capped severity model

19 December 2026

## Specification for independent validation

I selected specification F from the four training comparisons in M3_SCREEN.md.
It adds the interaction between grouped driver age and bonus-malus to the
M1 Poisson frequency model. The five bands for each variable give 16 additional
parameters. The model retains the eight main effects, the log link and the
logarithm of exposure as an offset.

The original M1 Gamma model estimates mean capped severity. The cap is the
99.5th percentile of individual training claim amounts using the type 7
sample quantile. Annual risk cost equals predicted annual frequency times
mean capped severity, plus the excess above the cap divided by training
exposure. The allowance is constant per policy-year. The full training fit
uses 69 frequency parameters and 53 severity parameters.

## Training evidence

Using out-of-fold predictions, F reduced the mean Tweedie deviance from
81.7957 to 81.3006. The improvement was positive in each of the five folds.
Adding the interaction between vehicle age and driver age to severity alone
increased Gamma deviance by 0.43%. Including both interactions gave a smaller
loss cost improvement than F. I therefore retained the original severity model.

The following figures are percentage reductions in deviance relative to M1.
The 95% percentile intervals use 2,000 paired policy bootstrap samples.

| Measure | Reduction | Lower limit | Upper limit |
|---|---:|---:|---:|
| Poisson frequency | 0.2465% | 0.1846% | 0.3118% |
| Tweedie loss cost | 0.6053% | 0.0260% | 1.5437% |
| Tweedie loss cost with the largest amount set to zero | 0.1478% | -0.0091% | 0.3117% |

The bootstrap held the out-of-fold predictions fixed. The intervals exclude
uncertainty arising from refitting and selecting the specification. The last
comparison sets only the largest individual training amount to zero when
scoring. The primary analysis retains all eligible observations.

## Limitations

Drivers aged under 25 with a bonus-malus of 100 contributed 0.4964 percentage
points of the 0.6053% reduction in loss cost deviance. This cell contains
442 claims, including the largest claim of EUR 4,075,400.56. The sensitivity
interval includes zero. Evidence of a reduction in loss cost deviance is
therefore sensitive to the largest amount.

For drivers aged 65 and above with a bonus-malus of 100, expected counts
fell by 38.8%. There were only 12 observed claims and as few as seven in
one fitting sample. The corresponding estimate is imprecise. The interaction
also allows the fitted Poisson model to match total claim counts within
each of the 25 cells. This agreement follows from the fitted model equations.
Independent observations are needed to assess how well it generalises.

None of the 29 segments with sufficient support triggered the deterioration
rule. Vehicle brand B14 had insufficient support. Substantial differences
between observed and expected losses remain. For example, the loss ratio
of actual to expected amounts for drivers aged under 25 was 2.44 under F.

## Status

This choice was made after examining training results and before independent
validation. The acceptance criteria in EXPERIMENTAL_PROTOCOL.md remain
unchanged. No tariff change is recommended at this stage.
