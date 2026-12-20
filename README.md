# Motor insurance pricing and rate review

**Aws Khalid** · French motor third-party liability · December 2026

[Pricing committee paper](reports/pricing_committee.pdf) · [Technical report](reports/pricing_review.pdf) · [Interactive tariff comparison](https://awskhalid33.github.io/motor-insurance-pricing/) · [Final test findings](FINAL_TEST_FINDINGS.md)

Would a more complex tariff improve estimates of claim costs enough to justify the changes in individual premiums?

Gradient boosting reduced mean Tweedie deviance by **1.34%** against the conventional actuarial tariff on 100,287 held-out policy records. At broadly the same total premium, **14.49% of policies** would have seen an increase or decrease of more than 25%.

**Recommendation.** Retain the reference tariff as a provisional benchmark. None of the four tariffs met the portfolio calibration requirement. All four underestimated total recorded losses on validation and overestimated them on the final test.

## Results on held-out records

The models were fitted on 468,308 policies and assessed on 100,302 validation policies. The [final test plan](FINAL_TEST_PLAN.md) and [model record](test_freeze.json) were committed before the reserved sample was scored. The test covered 53,124.54 policy-years, 3,925 claims and €8.20 million of recorded losses.

| Tariff | Test deviance | Reduction against comparator | 95% interval for reduction | Loss A/E |
|:---|---:|---:|---:|---:|
| M0 · Reference GLM | 82.2110 | Reference | N/A | 0.9278 |
| M1 · Frequency and severity GLMs | 78.9417 | 3.98% vs M0 | 2.66% to 5.43% | 0.9314 |
| M2 · Gradient boosting | 77.8817 | 1.34% vs M1 | 0.67% to 2.01% | 0.9366 |
| M3 · GLM with frequency interaction | 78.8093 | 0.17% vs M1 | −0.15% to 0.53% | 0.9309 |

Lower exposure-weighted Tweedie deviance indicates better predictive performance. The intervals use 2,000 paired policy bootstrap samples with fitted models held fixed. Loss A/E divides recorded losses by predicted losses. The pre-specified acceptable range was 0.95 to 1.05.

M2 achieved the lowest deviance. Its interval includes improvements below the 1% materiality threshold. For drivers under 25, recorded test losses were 1.60 times M2 predictions, compared with 1.49 times M1 predictions. The same segment deteriorated relative to M1 in validation.

M3 retained M1 severity and added a driver age by bonus-malus interaction to frequency. Its improvement over M1 fell from 1.45% on validation to 0.17% on test. The test interval includes zero.

[Evaluation protocol](EXPERIMENTAL_PROTOCOL.md) · [Model development](M2_DESIGN.md) · [Interaction specification](M3_SPECIFICATION.md) · [Test tables](outputs/tables/final_test/)

## Supplementary checks

The split separated policy identifiers. Several records may relate to the same underlying risk. Among 100,302 eligible validation records, 19,700 belonged to runs of adjacent records with identical rating characteristics that also contained an eligible training record. M2’s gain over M1 was 2.69% among the remaining records and 2.49% overall. The groups differ in risk mix.

Seven exact amounts accounted for 43.34% of training claims. M1 uses a Gamma GLM to estimate mean capped severity. The continuous distribution does not reproduce these concentrations. The cause of the repeated amounts remains unknown.

These checks followed the final evaluation. The original predictions, test results and decision criteria remain unchanged.

[Record dependence and missing claims](supplement/README.md) · [Severity diagnostics](supplement/severity/README.md) · [Risk ranking and segment loss ratios](supplement/ranking/README.md)

## Why calibration changed direction

Recorded losses up to the training cap were approximately €6.80 million in each sample. Losses above the cap fell from €3.66 million on validation to approximately €1.40 million on test. The annual allowance of €42.09 per policy-year provided approximately €2.23 million in each sample.

![Capped losses, excess claims and the training allowance on validation and test](outputs/figures/pricing_review_losses.png)

All four tariffs underestimated capped costs in both samples. The test split between capped and excess amounts is reconstructed from rounded aggregates. The difference between samples gives little support for applying a uniform premium increase based on validation experience alone.

[Validation findings](VALIDATION_FINDINGS.md) · [Large-claim sensitivities](VALIDATION_SENSITIVITY.md) · [Reconciliation sensitivities](VALIDATION_RECONCILIATION.md)

## Commercial impact

The comparison uses illustrative annual premiums before tax. The adjustment factors equalised total earned premiums on validation and were carried forward unchanged to the test sample.

| Change from M1 | Total test premium | Policies moving by more than 10% | Policies moving by more than 25% |
|:---|---:|---:|---:|
| M2 | +0.081% | 50.87% | 14.49% |
| M3 | +0.084% | 14.06% | 2.69% |

The thresholds include movements in either direction. The data contain no incumbent premiums or customer responses. These comparisons therefore measure potential redistribution under the illustrative tariffs. A random historical split cannot establish future profitability.

The [interactive tariff comparison](https://awskhalid33.github.io/motor-insurance-pricing/) allows readers to compare annual premiums across all four tariffs for 5,760 synthetic risk profiles. Changing individual rating factors illustrates how each tariff responds. Premiums are unadjusted and exclude tax.

An [offline version](quote/README.md) is also available. All calculations run locally in the browser.

[Commercial assumptions](COMMERCIAL_METHOD.md) · [Validation impact](COMMERCIAL_FINDINGS.md) · [Separate synthetic UK renewal exercise](UK_RENEWAL_CONTROL.md)

## Data and scope

The French frequency file contained 678,013 policies. Of these, 9,116 had reported claims without matched amounts. The primary analysis excluded those policies and retained 668,897 policies with 26,444 recorded claims. The estimates concern recorded losses. Unresolved amounts limit generalisation to the full portfolio.

The pricing review is complete. A separate US motor claims reserving study is planned. The UK renewal examples use synthetic quotes in sterling and do not establish regulatory compliance.

[Data sources](DATA_SOURCES.md) · [Data manifest](data_manifest.yml) · [Methodological decisions](DECISIONS.md)

## Guide to the analysis

The [pipeline](_targets.R) covers preparation, training and validation.
The final evaluation and supplementary checks run separately.

| Question | Implementation | Evidence |
|:---|:---|:---|
| Which records qualify? | [Reconciliation](R/data_reconciliation.R) and [partitioning](R/data_partition.R) | [Data sources](DATA_SOURCES.md) |
| How are large claims treated? | [Cap and allowance](R/large_losses.R) | [Sensitivity analysis](VALIDATION_SENSITIVITY.md) |
| How do the GLMs differ? | [M0](R/reference_tariff.R) and [M1](R/actuarial_tariff.R) | [Training review](reports/m1_training_review.md) |
| How was boosting assessed? | [M2 fitting](R/m2_final.R) and [Tree SHAP](R/m2_shap.R) | [Model design](M2_DESIGN.md) |
| Which interaction was retained? | [M3 screening](R/m3_screen.R) and [fitting](R/m3_final.R) | [Specification](M3_SPECIFICATION.md) |
| How were the tariffs compared? | [Calibration](R/model_calibration.R) and [uncertainty](R/model_uncertainty.R) | [Validation](VALIDATION_FINDINGS.md) and [held-out results](FINAL_TEST_FINDINGS.md) |
| How would premiums change? | [Commercial comparison](R/commercial_validation.R) and [impact](R/commercial_impact.R) | [Commercial findings](COMMERCIAL_FINDINGS.md) |
| How sensitive are the conclusions to the data? | [Record analysis](supplement/analysis.R) and [severity diagnostics](supplement/severity/review.R) | [Supplement](supplement/README.md) |

## Reproduction

An independent rebuild completed all 155 pipeline targets and reproduced all 89 top-level analytical CSV tables at byte level. The [reproducibility record](REPRODUCIBILITY.md) describes the verification procedure and its limitations.

The published PDFs, [aggregate tables](outputs/tables/) and offline comparison can be reviewed without R. To rebuild the HTML reports from committed aggregates, run the following from the repository root.

```sh
Rscript --vanilla scripts/render_publications.R
```

The [publication notes](reports/PUBLICATIONS.md) describe the optional PDF build. To check the committed HTML in a temporary clone with Git, Bash and R, run the following.

```sh
bash scripts/check_clean_clone.sh reports
```

For the analytical pipeline, use a separate checkout. Development used R 4.5.2 on Apple silicon. Restore the locked packages and obtain the original files using the recorded checksums.

```sh
Rscript -e 'renv::restore(prompt = FALSE)'
Rscript scripts/download_data.R
Rscript scripts/run_tests.R
Rscript -e 'targets::tar_make()'
Rscript -e 'stopifnot(length(targets::tar_outdated()) == 0L)'
Rscript -e 'renv::status()'
```

The pipeline rebuilds training and validation results. Raw data, processed records and the local targets store are excluded from Git. The original [freeze verification](scripts/freeze_test_plan.R) depends on identifiers in that store. A fresh build can produce different identifiers. Preserve the committed manifest and investigate any discrepancy. The [final evaluation](scripts/final_evaluation.R) is separate from the routine build. The published test results remain fixed.

[MIT licence](LICENSE) · [Report sources](reports/) · [Automated tests](tests/testthat/)
