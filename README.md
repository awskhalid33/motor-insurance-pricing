# Motor Insurance Pricing and Reserving

## 1. Introduction

This project investigates the application of statistical and machine
learning models to motor insurance pricing, as well as traditional
actuarial methods for claims reserving.

The aim of the pricing analysis is to determine whether more complex
models provide a sufficient improvement in predictive accuracy to
justify their use over traditional actuarial models. The effect of
each model on the premiums charged to policyholders is also
investigated.

The reserving analysis examines the accuracy of different methods
when estimating future claim payments using only the information
available at an earlier valuation date.


## Current Project Status

The initial project infrastructure, data acquisition and
data quality investigation have been completed.

Both original datasets have been verified against the
checksums provided by OpenML. A permanent data manifest
and a separate compressed backup have also been created.

The acquisition system supports local verification,
backup recovery and alternative download sources.

The original datasets were successfully recovered from
the compressed backup under simulated loss of internet
access.

The current analytical pipeline consists of nine targets,
covering configuration validation, data import and the
initial data quality investigation.

A total of 38 automated test cases, containing 62 test
assertions, have been implemented and passed.

The next stage consists of reconciling the frequency and
severity datasets to establish a consistent modelling
population.


## 2. Data

Three separate settings are considered:

- French motor third-party liability insurance data for the pricing
  analysis.
- US private passenger auto liability insurance data for the
  reserving analysis.
- Synthetic UK motor insurance quotes for an investigation of
  renewal pricing controls.

These settings are analysed separately because the insurance markets,
regulatory requirements and available data differ.

Further information on the datasets, including their sources and
any limitations, is given in DATA_SOURCES.md.

## 3. Pricing Models

Claim frequency and severity are modelled separately. The predicted
annual claim frequency and mean claim severity are then used to
estimate the expected annual claim cost, with an allowance for
large claims where applicable.

Four models are considered:

| Model | Description |
|-------|-------------|
| M0 | Simple Poisson GLM with constant mean claim severity |
| M1 | Poisson and Gamma GLMs with additional explanatory variables |
| M2 | Gradient-boosted frequency and severity models |
| M3 | Revised GLMs with interactions identified using the boosted models |

The data are split into training, validation and test sets. The
training set is used to fit the models, the validation set is used
for model selection, and the test set is only used for the final
evaluation.

The models are compared using predictive accuracy, calibration
and the resulting changes in policyholder premiums.

The effect of large claims on model performance is investigated
by fitting the models under different claim caps and without
a cap. Bootstrap confidence intervals are also computed to
assess uncertainty in model performance.

## 4. Commercial Pricing Analysis

The expected claim costs are used to calculate illustrative
insurance premiums, allowing for expenses and a profit margin.

The premiums produced by the different models are compared both
before and after adjustment to a common total premium. This
allows changes in the distribution of premiums between
policyholders to be investigated separately from changes in
the overall level of premium.

The effect of increases in claim costs on the expected loss ratio
is also considered.

## 5. Reserving Analysis

The chain ladder and Bornhuetter-Ferguson methods are used to
estimate future claim payments from historical development
triangles.

The estimates are compared with subsequently observed claim
payments to assess the accuracy of each method. The effect of
changes in the expected loss ratio and claims development
assumptions is also investigated.

## 6. Implementation and Reproducibility

The analysis is conducted in R.

The packages renv, targets and testthat are used to manage package
versions, organise the analysis and test the calculations,
respectively.

The modelling assumptions and parameters are given in config.yml.
The reasons for the main methodological decisions are recorded
in DECISIONS.md.

Raw and processed datasets are excluded from version control.


### Data Acquisition

The original datasets can be obtained and verified by running:

```bash
Rscript scripts/download_data.R
```

The dataset versions, file sizes and checksums are given in
data_manifest.yml.

If the datasets already exist locally and match the recorded
checksums, no further download is required. Otherwise, the
original source and any registered alternative sources are
considered.

An extracted local backup can also be supplied. Any recovered
file must match the checksums recorded in the data manifest
before it is used in the analysis.

The original datasets are retained without modification.


### Running the Analysis

The required R packages can be installed using:

```r
renv::restore()
```

The automated tests can be run from the terminal using:

```bash
Rscript scripts/run_tests.R
```

The analytical pipeline can be run using:

```r
targets::tar_make()
```

At the current stage, the pipeline reads and validates the
configuration file. Further stages will be added as the data
preparation and modelling are completed.


## 7. Project Status

The project is currently under development. The models have not
yet been fitted, and no conclusions have been established.

The pricing analysis will be completed before the reserving
analysis.

## 8. Limitations

This project is an independent actuarial investigation using
publicly sourced data and illustrative commercial assumptions.
The results should not be interpreted as recommendations for
the pricing or reserving of an actual insurance portfolio.

## Author

Aws Khalid
