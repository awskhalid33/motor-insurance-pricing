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

Status: Implemented. Selection bias and fitted-model
sensitivity investigations remain outstanding.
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
