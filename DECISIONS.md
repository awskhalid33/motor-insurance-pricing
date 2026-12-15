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
