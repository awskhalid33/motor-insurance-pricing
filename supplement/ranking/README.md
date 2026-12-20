# Validation risk ranking and segment experience

M2 ranked risks best by validation Gini. Its highest-ranked tenth of exposure
accounted for 48.8% of losses, compared with 46.9% for M1. The ranking
persisted when the largest amount was set to zero. These exploratory results
use the original validation predictions. They do not alter the final test
criteria or establish a statistically significant difference in Gini.

![Validation concentration curves by tariff, with and without the largest claim](results/concentration.svg)

## Measuring discrimination

For each tariff we sort by predicted annual risk cost, combine tied scores
and plot cumulative recorded loss against cumulative exposure. We calculate
Gini as one minus twice the trapezoidal area at all distinct scores.
The [chart data](results/curves.csv) use a one-percentage-point grid for
display. Linear interpolation allocates exposure and loss proportionally
when the 90% boundary falls within a tie.

The [ranking table](results/gini.csv) also divides each Gini by the Gini
obtained by ranking actual loss per policy-year in the same scenario.
The chart and Table 9 use the unnormalised values. In the sensitivity we
retain every record, claim count, prediction and premium, and set only
the largest individual validation amount to zero.

## Losses as a percentage of earned premium

Each tariff is scaled to M0's total validation premium. The following
ratios use the full recorded amounts. Age and bonus-malus are separate
views of the same portfolio. The percentages are descriptive and cannot
establish customer value, future profitability or regulatory compliance.

| Band | Records | Claims | M0 | M1 | M2 | M3 |
|:---|---:|---:|---:|---:|---:|---:|
| Under 25 | 4,482 | 288 | 402.11 | 364.35 | 385.67 | 361.76 |
| 25 to 34 | 21,173 | 737 | 60.47 | 59.61 | 59.82 | 59.64 |
| 35 to 49 | 37,278 | 1,399 | 62.43 | 64.34 | 62.99 | 64.42 |
| 50 to 64 | 26,497 | 1,054 | 53.62 | 53.35 | 53.87 | 53.42 |
| 65 and above | 10,872 | 402 | 59.59 | 59.44 | 59.67 | 59.24 |
| Bonus-malus under 60 | 67,860 | 2,160 | 46.23 | 54.23 | 53.57 | 54.26 |
| 60 to 79 | 17,685 | 821 | 73.10 | 57.76 | 58.55 | 57.82 |
| 80 to 99 | 10,668 | 524 | 71.67 | 61.11 | 60.88 | 61.12 |
| 100 | 2,935 | 197 | 1,184.51 | 571.35 | 625.04 | 567.26 |
| Above 100 | 1,154 | 178 | 195.75 | 69.02 | 71.58 | 68.45 |

The [segment table](results/segments.csv) gives unscaled and adjusted
premiums. Loss A/E uses expected claims cost as its denominator. The
commercial loss ratio uses earned premium, which includes expenses and
the target profit margin.

## Interpreting the overlap

The [four disjoint groups](results/overlap.csv) explain why the aggregate
age comparison needs care. Drivers under 25 with bonus-malus 100 accounted
for 1,038 records and EUR 2,900,393 in losses. In that group M2 predicted
EUR 181,916 against M1's EUR 173,673. M2 therefore came slightly closer
to recorded costs. For the other 3,444 younger-driver records M2 predicted
EUR 427,725 against M1's EUR 478,840 and observed losses of EUR 324,560.
M2 came closer in both groups, yet its aggregate loss A/E was further
from one. M1's larger overestimate outside the joint group offset more
of its shortfall inside it.

One claim accounted for EUR 1,403,057 in the joint group. Even after
removing that amount, M2 loss A/E was 8.23 there. The 96 claims provide
limited evidence about future large losses. The comparison is exploratory
and cannot establish why the losses occurred or justify an age-wide uplift.

## Reproduction

From the repository root, run the following checks without a model store.

```sh
Rscript --vanilla supplement/ranking/validation_ranking.R test
Rscript --vanilla supplement/ranking/check_tables.R
```

With the original validation targets available, run
`Rscript supplement/ranking/validation_ranking.R check` to regenerate the
four tables and chart in temporary storage and compare bytes. If the
store is in another checkout, run from that checkout using the absolute
path to this script. Both checkouts must share the freeze manifest and
validation reference tables. The build mode creates a missing results
directory and refuses to overwrite existing results.
