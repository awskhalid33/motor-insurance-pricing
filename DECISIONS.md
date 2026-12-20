# Methodological Decisions

This document records the main decisions made throughout the
analysis, including the reasons for each decision and any
associated limitations.

## D001. Choice of Programming Language

The analysis is conducted in R because it provides suitable
packages for statistical modelling, actuarial calculations
and graphical analysis.

Status: Implemented.

## D002. Package Management

The package renv is used to record the versions of the R
packages required for the analysis. The required packages are
specified in DESCRIPTION.

This allows the analysis to be reproduced without relying on
the packages installed in the original development environment.

Status: Implemented.

## D003. Organisation and Testing of the Analysis

The package targets is used to organise the different stages
of the analysis. The package testthat is used to verify the
calculations using datasets for which the expected results
are known.

The initial pipeline was run twice to verify that unchanged targets are
not recalculated. Twelve test cases were also implemented to check the
configuration file, including cases where the modelling and pricing
assumptions are invalid. All 13 test assertions passed.

Status: Implemented.

## D004. Data Partitioning

The data will be split into training (70%), validation (15%)
and test (15%) sets at policy level.

The training set will be used for model fitting and
cross-validation, while the validation set will be used for
model selection. The test set will not be used to select
explanatory variables, interactions or model parameters.

If reliable policy dates are not available, this approach
will assess predictive accuracy across policies rather than
across different time periods.

Status: Planned.

## D005. Choice of Pricing Models

Claim frequency and severity will initially be modelled
separately using generalised linear models (GLMs).

Gradient-boosted models will also be fitted to investigate
whether more complex relationships between the explanatory
variables provide an improvement in predictive accuracy.

Interactions identified from the boosted models will be
considered in a revised GLM. The aim is to determine whether
some of the improvement can be obtained without using the
more complex model directly.

Status: Planned.

## D006. Model Evaluation

Exposure-weighted Tweedie deviance with a power parameter
of 1.5 will be used as the main measure of predictive
accuracy for the combined loss-cost predictions.

The same power parameter will be used for all models to
allow a consistent comparison. The value of 1.5 is specified
before model fitting and is not assumed to be the optimal
distributional parameter for the data.

Calibration and uncertainty in the differences between
models will also be investigated.

Status: Planned.

## D007. Separation of Insurance Markets

The pricing analysis uses French motor insurance data, while
the reserving analysis uses US insurance data. UK regulatory
requirements will be investigated using synthetic examples.

The results from these analyses will be interpreted
separately because the underlying insurance markets and
regulatory requirements differ.

Status: Accepted.

## D008. Order of Analysis

The pricing analysis will be completed before the reserving
analysis. This allows the pricing models, their evaluation
and the commercial implications to be investigated fully
before extending the project.

Status: Accepted.

## D009. Data Preservation and Reproducibility

Both motor insurance datasets were obtained from OpenML
(version 1). The MD5 checksums of the downloaded files were
compared with those provided by OpenML and were found to
match in both cases.

SHA-256 checksums were also calculated and recorded in
data_manifest.yml, together with the dataset versions,
sources, file sizes and expected variables.

Relying solely on OpenML would introduce a limitation to
the reproducibility of the analysis, as the datasets may
become unavailable or be modified in the future. Therefore,
the original files are retained without modification and
a separate compressed backup is created.

Any alternative source used in future must provide files
that match the checksums recorded in the data manifest.

Public archival copies will be considered once the
conditions for redistribution have been established.

Status: Implemented for local preservation and recovery.
Public archival copies remain outstanding.

## D010. Reconciliation of Frequency and Severity Data

The initial data quality investigation identified a
difference between the reported claim counts in the
frequency dataset and the number of observations in the
severity dataset.

In particular, 9,116 policies with positive reported claim
counts had no corresponding severity records. Therefore,
assuming that these policies incurred no losses would
require an assumption that cannot currently be justified
using the available data.

For the primary frequency-severity analysis, it is
proposed that these policies are retained separately
rather than assigned zero claim amounts.

The severity observations will be aggregated by policy
identifier before being joined to the frequency dataset.
This is necessary to prevent the duplication of exposure
for policies with multiple recorded claims.

The original reported claim count and the number of
recorded severity observations will be retained as
separate variables.

The primary modelling target will represent recorded
positive claim costs rather than all reported claims.

The exclusion of unresolved policies may introduce
selection bias. Therefore, the characteristics of these
policies and the sensitivity of the results to alternative
treatments will be investigated.

The original exposures and claim counts will initially
be retained without capping. Alternative treatments will
be considered through sensitivity analysis.

Status: Implemented. The training selection bias
investigation is recorded in D013.
See D027 for the subsequent fitted-model sensitivity analysis.
## D011. Reconciliation Sensitivity Analysis

Following the reconciliation of the frequency and
severity datasets, 668,897 policies were retained in
the primary modelling population.

The retained policies accounted for a total exposure of
353,893.988031 policy-years, 26,444 recorded claims
and EUR 59,909,216.50 in recorded losses.

The observed annual claim frequency was approximately
0.07472, with a mean recorded claim severity of
EUR 2,265.51. This resulted in an annual recorded loss
cost of EUR 169.29.

Several alternative reconciliation assumptions were
considered to investigate the sensitivity of these
results.

Retaining all original policies and using only the
recorded losses reduced the annual loss cost to
EUR 167.11, representing a reduction of approximately
1.285% relative to the primary reconciliation.

Excluding the single policy with unequal positive claim
counts had a negligible effect on the annual loss cost.
Similarly, capping exposures at one year increased the
annual loss cost by approximately 0.039%.

Therefore, the original exposures and the primary
reconciliation methodology were retained.

A further sensitivity analysis was conducted to
investigate the potential effect of unobserved claim
amounts. Several hypothetical assumptions were applied
to the 9,658 unresolved reported claim counts.

Under the highest illustrative assumption considered,
the annual loss cost increased to EUR 234.46,
representing an increase of approximately 40.30%
relative to the all-policy recorded-loss benchmark.

These hypothetical amounts are not estimates of the
actual unobserved losses and will not be used as
observed modelling outcomes.

Although the primary reconciliation provides an
internally consistent modelling population, the
exclusion of unresolved policies may introduce
selection bias.

The characteristics of these policies and the
sensitivity of the fitted models to their treatment
will be investigated using training data.

Status: Implemented for descriptive portfolio analysis.

## D012. Experimental Data Partitioning

The original frequency dataset was divided into
training, validation and test populations containing
474,609, 101,702 and 101,702 policies, respectively.

The partition was established using the original
policy identifiers before applying the eligibility
requirements of the primary modelling population.

This ensures that the same policy can be assigned
consistently under alternative reconciliation assumptions.

Five cross-validation folds were also established
within the training population.

The assignments were recorded using a deterministic
procedure and a SHA-256 checksum. Reversing the order
of the original policy identifiers was found to have
no effect on the resulting assignments.

Following reconciliation, the training modelling
population contained 468,308 policies, representing
247,727.014967 policy-years of exposure.

The corresponding 18,639 recorded claims accounted
for EUR 41,246,076.94 in recorded losses.

Status: Implemented and verified.

## D013. Investigation of Selection Bias

Of the 23,851 training policies with positive reported
claim counts, 6,301 had no corresponding recorded
severity observations.

This represents approximately 26.42% of the policies
with positive reported claim counts.

Differences were identified between the characteristics
of policies with and without recorded severity
observations.

In particular, differences were observed in vehicle age,
exposure, bonus-malus and driver age.

A logistic regression model was fitted as a diagnostic
to investigate whether the availability of severity
observations could be explained using the available
risk characteristics.

The cross-validation area under the ROC curve was
approximately 0.7594.

The corresponding Brier score was approximately
0.1568, compared with 0.1944 under the constant
prediction benchmark.

These results suggest that the availability of recorded
severity observations is associated with the observed
risk characteristics.

However, the analysis does not establish the mechanism
responsible for the missing severity observations.

Vehicle brand B12 was also disproportionately represented
among policies with unresolved claim amounts.

Therefore, the results for this group and the sensitivity
of the models to alternative reconciliation assumptions
will be investigated separately.

The diagnostic results do not provide sufficient evidence
to justify the imputation of unobserved claim amounts.

Status: Training investigation implemented.
See D027 for the subsequent fitted-model sensitivity analysis.

## D014. Treatment of Large Claim Amounts

The 99.5th percentile of the positive training claim
amounts was approximately EUR 32,053.61.

A total of 94 recorded claims exceeded this threshold.

The corresponding excess losses amounted to approximately
EUR 10,426,474.18, representing 25.28% of the total
recorded training losses.

Capping the observed claim amounts without accounting
for these excess losses would therefore result in a
substantial reduction in the estimated annual loss cost.

Under the constant loading method, an annual amount
of approximately EUR 42.09 will be allocated to the
policies.

An alternative loading proportional to predicted claim
frequency was also implemented.

Both allocation methods were verified using the
constant training prediction benchmark.

The resulting annual predicted loss cost under both
methods was approximately EUR 166.50, corresponding
to the original recorded training loss cost.

The constant loading method will be used for the
primary analysis.

The frequency-linked loading, 99th percentile threshold
and uncapped claim amounts will be considered through
sensitivity analysis.

Status: Implemented and verified for the training
prediction benchmark.

## D015. Establishment of the Experimental Protocol

The experimental protocol was established before
fitting the principal pricing models.

The modelling objectives, eligible population,
partitioning procedure, model comparison criteria
and treatment of large losses are recorded in
EXPERIMENTAL_PROTOCOL.md.

The primary evaluation measure is exposure-weighted
mean Tweedie deviance with a power parameter of 1.5.

Paired bootstrap resampling will be used to investigate
uncertainty in the relative differences between
model performances.

The acceptance criteria were established before
validation to reduce the possibility of selecting
criteria in response to the observed model results.

The complexity and interpretability of the resulting
models will also be considered when determining
whether a change in the tariff can be justified.

All 306 automated test assertions passed following
the implementation of the experimental framework.

Status: Accepted prior to pricing model fitting.

## D016. Reference Tariff and Cross-Validation

The constructed reference tariff was fitted using a
Poisson generalised linear model, with driver-age and
vehicle-power bands as explanatory variables.

The logarithm of policy exposure was included as an
offset. Claim severity was estimated separately using
the mean capped training claim amount.

Drivers under 25 exhibited a substantially higher
observed annual claim frequency and recorded loss cost
than the remaining driver-age groups.

A considerable proportion of the recorded losses for
this group was attributable to amounts exceeding
the primary large-loss threshold.

Holding vehicle power constant, the estimated annual
claim frequency for drivers aged 65 and above was
approximately 62.71% lower than that of drivers
under 25.

The estimated Pearson dispersion was approximately
1.834, suggesting that the variance of the observed
claim counts exceeded that assumed by the Poisson
model.

The reference tariff reduced the in-sample Tweedie
deviance from 86.8843 to 84.7061.

Five-fold cross-validation was subsequently conducted
using the frozen training assignments.

The combined out-of-fold Tweedie deviance was 84.8875,
compared with 87.2426 under the corresponding constant
prediction benchmark.

This represents a relative improvement of approximately
2.70%.

Although an improvement was observed in each fold,
approximately 80.73% of the exposure-weighted reduction
in deviance was attributable to the first fold.

The first fold contained the largest recorded training
claim, amounting to approximately EUR 4.075 million.

Excluding this fold from an additional diagnostic
calculation reduced the estimated relative improvement
to approximately 0.69%.

The combined actual-to-expected ratio was approximately
0.99994. However, considerable variation was observed
between the individual folds.

All five folds will be retained in the primary analysis.

The sensitivity of model performance to the treatment
of large claim amounts will be investigated further
when comparing the principal pricing models.

Status: Implemented and verified through training
cross-validation. See D025 for the subsequent
validation results.

## D017. Candidate Specifications for the Actuarial Tariff

Two alternative geographical specifications will
initially be considered for the conventional actuarial
tariff, using either area or population density.

These characteristics are investigated separately
because their grouped representations may contain
redundant information.

Grouped transformations will be compared with natural
cubic spline transformations for driver age, vehicle
age and bonus-malus.

Population density will be logarithmically transformed
in the corresponding spline specification.

The proposed internal knots are established before
cross-validation. Boundary knots will be calculated
from the corresponding fitting population.

Spline predictions outside the observed fitting range
will use the nearest fitted boundary value.

The candidate specifications will initially be ranked
using their combined out-of-fold Tweedie deviance.

Where the deviance of a grouped specification is
within 0.5% of the best candidate, preference will
ordinarily be given to the grouped specification.

Component deviances, calibration, fold-level stability
and statistical diagnostics will also be considered
before confirming the conventional actuarial tariff.

Status: Candidate specifications established before
training cross-validation.

## D018. Selection of the Conventional Actuarial Tariff

The grouped specification using area was retained as M1.
The out-of-fold mean Tweedie deviance decreased from
84.8875 for M0 to 81.7957 for M1, a reduction of 3.64%.

The 99.5th percentile cap and constant annual excess
allowance were retained for the primary comparison.
The frequency-linked allowance and uncapped specification
were retained as sensitivity analyses.

The largest claim was included in the primary analysis.
When its amount was set to zero for scoring purposes,
the improvement over M0 decreased to 3.35%. The models
were not refitted for this calculation.

Status: Retained for independent validation.

## D019. Convergence of the Uncapped Severity Model

The uncapped Gamma model failed to converge within 100
iterations when folds 3 and 5 were assessed. This was
identified during the training sensitivity analysis.

An auxiliary Poisson fit with a unit response, the
negative design matrix and the logarithm of the claim
amount as an offset was used to obtain starting values.
The Gamma model was then fitted using these values.

Both retries converged. The original observations, model
specification and fold assignments were retained. The
primary predictions were reproduced.

Status: Implemented during training sensitivity analysis.

## D020. Claim Frequency by Observed Exposure Period

For policies with exposure of up to six months, 5,942
claims were recorded compared with 4,549.42 expected.
For longer exposures, 12,697 claims were recorded
compared with 14,090.55 expected.

The direction of the discrepancy within each exposure
band was consistent across all five assessment folds.
The cause of this relationship could not be established.

Realised exposure may be unavailable at quotation.
The logarithmic exposure offset was retained and
realised duration was excluded from the rating factors.
The same exposure groups will be examined when comparing
the subsequent pricing models.

Further results are given in [the M1 training review](reports/m1_training_review.md).

Status: Limitation recorded before fitting M2.

## Subsequent decisions and review findings

Entries D021 to D035 were compiled retrospectively on 20 December 2026.
The original [test plan](FINAL_TEST_PLAN.md) and [frozen record](test_freeze.json)
document the criteria in force before scoring. The supplementary checks
were conducted after the test and did not change those criteria.

## D021. Boosted frequency model

We compared six specifications using pooled out-of-fold deviance.
The selected model used trees of depth four and 588 rounds, the median
selected across folds. We supplied log exposure as the base margin
during fitting and prediction so that the fitted count reflects time at risk.

[Model design](M2_DESIGN.md) · [Frequency selection](outputs/tables/m2_frequency_selected.csv)

## D022. Boosted severity model

We used a Gamma objective for positive claim amounts capped on the
training data. Selecting severity separately allowed the model to use
shallower trees and fewer rounds than frequency. The selected model
used depth three and 25 rounds.

[Severity selection](outputs/tables/m2_severity_selected.csv)

## D023. Screening interactions

We used Tree SHAP on training data to identify interactions worth
examining in a GLM. Driver age and bonus-malus ranked first in the
frequency interaction analysis of 5,000 records. The ranking describes
the fitted model and does not establish a causal relationship.

[Interaction rankings](outputs/tables/m2_shap_pairs.csv)

## D024. Scope of the interaction tariff

M3 retained M1 severity and added the driver age by bonus-malus
interaction to frequency. This isolated the effect of changing frequency.
The training gain in out-of-fold Tweedie deviance fell from 0.605% to
0.148% when the largest claim amount was set to zero for scoring.
The sensitivity interval included zero. We retained the claim in the
primary assessment.

[Interaction specification](M3_SPECIFICATION.md) · [Cell contributions](outputs/tables/m3_f_cells.csv)

## D025. Validation decision

M1 reduced deviance by 5.41% against M0. M2 and M3 improved on M1 by
2.49% and 1.45% respectively. All four loss ratios of actual to expected
amounts exceeded 1.05. We retained M0 as the provisional benchmark and
withheld approval for implementation.

[Validation findings](VALIDATION_FINDINGS.md)

## D026. Treatment of large claims

We retained the training 99.5th percentile cap and the flat excess
allowance of EUR 42.09 per policy-year. Linking the allowance to fitted
frequency reduced M2 validation deviance by 1.60% at the same cap.
Portfolio calibration still failed. The alternative remained a sensitivity.

[Cap and allowance comparisons](VALIDATION_SENSITIVITY.md)

## D027. Missing claim amounts

The order of the four tariffs by validation deviance was unchanged across
the recorded-loss scenarios. We used reported claim counts for frequency
only because the unmatched amounts remain unknown.

A later exploratory split at identifier 24,800 placed 6,232 of the 6,301
training claimants with missing amounts in the lower group. Above the split,
Brier skill fell from 19.36% for the full training claimant sample to 0.58%,
although AUC remained 0.730. The identifier pattern limits what we can
infer about missing amounts from rating factors alone.

[Reconciliation sensitivity](VALIDATION_RECONCILIATION.md) · [Selection diagnostic](supplement/tables/selection.csv)

## D028. Illustrative annual premiums

We added EUR 30 of fixed expenses to annual risk cost and divided the
sum by 0.80. Commission, variable expenses and target profit account
for 10%, 5% and 5% of premium respectively. These assumptions allow a
consistent comparison in the absence of an insurer's expense data.

[Commercial method](COMMERCIAL_METHOD.md)

## D029. Comparing premium movements

We equalised total earned premiums on validation to isolate redistribution.
We carried the five multipliers unchanged to the test sample and reported
the remaining difference in total premium. The data provide no basis for
estimating renewal responses.

[Commercial findings](COMMERCIAL_FINDINGS.md) · [Multipliers](outputs/tables/commercial_validation_factors.csv)

## D030. UK renewal illustration

We kept the ten synthetic sterling examples separate from the French
portfolio. Eight matched cases produced a total reduction of GBP 65.01.
Two cases required review and received no automatic price.

[Renewal control](UK_RENEWAL_CONTROL.md)

## D031. Final evaluation procedure

The plan and assumptions were frozen at `6786b38`. The evaluation script
followed at `d3b375a`, before results were recorded at `a29ac23`.
The primary rule required a point improvement of at least 1%, a positive
lower bound on the paired 95% interval, portfolio loss A/E between 0.95
and 1.05 and review of material segment concerns. The 2,000 paired
bootstrap draws held the fitted models fixed.

[Final test plan](FINAL_TEST_PLAN.md)

## D032. Decision after the held-out evaluation

M1 reduced test deviance by 3.98% against M0. Against M1 the reductions
were 1.34% for M2 and 0.17% for M3. All four loss A/E ratios fell below
0.95. M0 remains the benchmark only. M1 merits further investigation of
relative prices. No tariff was approved.

[Final findings](FINAL_TEST_FINDINGS.md)

## D033. Possible dependence between records

Of 100,302 eligible validation records, 19,700 belonged to consecutive
runs of matching profiles that also included eligible training records.
Excluding those runs increased M2's gain against M1 from 2.49% to 2.69%.
The remaining sample has a different risk mix. Matching profiles cannot
establish common ownership. Resampling runs addresses grouping within
validation only.

[Record review](supplement/README.md) · [Paired intervals](supplement/tables/intervals.csv)

## D034. Concentrations in claim amounts

Seven exact amounts accounted for 8,078 of 18,639 training claims.
The two highlighted values accounted for 29.63% of claims and 2.92%
of capped Gamma deviance. We interpret the Gamma model as an estimate
of conditional mean severity. A continuous density cannot reproduce
these discrete concentrations.

[Severity review](supplement/severity/README.md)

## D035. Scope of reproduction

The separate rebuild completed 155 targets and reproduced 89 top-level
analytical CSV files byte for byte on the recorded platform. The ten
final test tables were excluded. The supplementary checks were performed
separately. Publication revisions retain the original evaluation.

[Reproducibility record](REPRODUCIBILITY.md)
