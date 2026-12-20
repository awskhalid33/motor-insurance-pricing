# Claim amounts and fitted severity

The M1 Gamma GLM estimates mean capped claim severity. Two amounts occur frequently enough to warrant a separate examination of the distribution. This supplementary analysis uses the original training fit and all 18,639 matched training claims.

## Distribution of recorded amounts

| Recorded amount | Claims | Share of claims | Share of recorded loss | Share of capped loss | Share of Gamma deviance |
|:---|---:|---:|---:|---:|---:|
| €1,128.12 | 2,148 | 11.52% | 5.87% | 7.86% | 1.32% |
| €1,204.00 | 3,374 | 18.10% | 9.85% | 13.18% | 1.60% |
| At or above the cap | 94 | 0.50% | 32.58% | 9.78% | 12.93% |
| Remaining amounts | 13,023 | 69.87% | 51.69% | 69.18% | 84.15% |

The two amounts account for 29.63% of claims and 2.92% of capped Gamma deviance. The 94 claims at or above the cap account for 12.93% of deviance after capping. These shares measure contributions to the fitted objective. They do not measure how far coefficients would move if claims were removed.

![Distribution of original amounts and capped Gamma deviance residuals](results/severity.png)

A fixed recorded amount produces a curve when the signed deviance residual is plotted against the fitted mean. The upper curve arises from the common cap of €32,053.61. The two lower highlighted curves arise from amounts already present before capping. The available records do not explain their origin.

## Further concentrations in recorded amounts

Seven exact amounts each accounted for at least 0.5% of
training claims. Together they represented 8,078 of the
18,639 recorded claims (43.34%). The third most frequent
amount was €1,172, recorded on 1,442 occasions (7.74%).

The separate concentrations at €1,128 and €1,128.12
also illustrate the importance of retaining the original
monetary precision. Their apparent proximity does not
establish that they arose from the same settlement process.

The two highlighted amounts were investigated separately.
Their combined contribution of 2.92% to Gamma deviance
cannot be attributed to all seven concentrations.

## Implications for pricing

The two amounts represent 26.21% of claims for drivers aged 25 to 34 and 38.26% for those aged 65 and above. Changes in the mix of claim amounts can therefore affect comparisons by age. The ratio of observed to fitted capped severity ranges from 0.9945 to 1.0069 across the reported driver and vehicle age bands. These are broad in-sample comparisons using variables available to the model. They provide limited evidence about performance on new business.

A continuous Gamma distribution cannot represent these concentrations exactly. The GLM remains a working model for the conditional mean. The evidence does not establish that a separate model for repeated amounts would improve forecasts. A future comparison could estimate the probabilities of common amounts and the mean of the remaining claims separately, then evaluate the combined mean on fresh data. The original model comparison and adoption criteria remain unchanged.

## Reproduction

Run from the repository root with the saved training fit and training summary available.

```sh
Rscript --vanilla supplement/severity/review.R test
Rscript supplement/severity/review.R build
Rscript supplement/severity/review.R check
```

The [group totals](results/groups.csv) use original amounts to classify claims and capped amounts to calculate deviance. The [age bands](results/bands.csv) use claim counts as weights. The [amount inventory](results/amounts.csv) lists every exact amount accounting for at least 0.5% of training claims. This descriptive threshold was chosen after inspecting the plot. The remaining amounts category can include further concentrations.

The script checks the two claim counts, capped severity ratio and mean Gamma deviance against the original diagnostic or saved M1 summary. It compares the three CSV files byte for byte and checks that the saved figure exists. The supplement leaves the original ten tables and frozen pipeline unchanged.
