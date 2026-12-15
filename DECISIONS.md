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

Status: Proposed.
