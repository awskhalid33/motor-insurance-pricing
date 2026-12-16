# Experimental Protocol

## 1. Objective

The objective of the pricing analysis is to investigate
whether a more complex statistical model provides a
sufficient improvement in predictive performance to
justify a change in the motor insurance tariff.

The analysis will also investigate whether information
obtained from machine learning can be incorporated into
a conventional actuarial model whilst retaining its
interpretability.

## 2. Modelling Population

The primary modelling population consists of policies
retained following the reconciliation of the original
frequency and severity datasets.

The dependent variables represent recorded claim
frequency, recorded claim severity and recorded annual
loss cost.

The results therefore relate to recorded claim costs
within the eligible population and do not necessarily
represent the cost of all reported insurance incidents.

Alternative reconciliation assumptions will be considered
through sensitivity analysis.

These will include the strict reconciliation, capped
exposures and all-policy recorded-loss scenarios.

Frequency modelling using the original reported claim
counts will also be considered separately. These counts
will not be combined with recorded claim severity to
estimate the cost of all reported incidents.

The hypothetical unobserved losses considered during
the reconciliation analysis will not be treated as
observed modelling outcomes.

## 3. Data Partitioning

The original policy population has been randomly divided
into training, validation and test datasets, containing
approximately 70%, 15% and 15% of the original policies,
respectively.

Partitioning was performed using unique policy identifiers
before selecting the eligible observations for each
modelling scenario.

All severity observations associated with a particular
policy were assigned to the same partition.

The random seed was fixed at 42. The resulting assignments
and their checksum are recorded in split_manifest.yml.

Five-fold cross-validation will be conducted within the
training dataset.

Any estimated transformations, factor groupings,
large-loss thresholds and other modelling parameters
will be determined using the corresponding fold-training
observations only.

The validation dataset will be used for model comparison
and selection.

The specifications of all models will be fixed before
validation. Any subsequent methodological amendments
will be documented separately.

The test dataset will be reserved for a single final
comparison of the frozen models.

Reliable chronological information is not available.
Therefore, the analysis does not constitute an
out-of-time validation.

The original population was examined before partitioning
for data integrity and reconciliation purposes. Further
exploratory investigations used for model specification
will be restricted to the training dataset.

## 4. Statistical Models

Four principal modelling approaches will be considered.

### 4.1 M0: Reference Tariff

The reference tariff will consist of a Poisson frequency
model with a logarithmic link function and the logarithm
of exposure included as an offset.

Driver age will initially be divided into five groups:

- Under 25.
- 25 to 34.
- 35 to 49.
- 50 to 64.
- 65 and above.

Vehicle power will be divided into four groups:

- Up to 5.
- 6 to 7.
- 8 to 9.
- 10 and above.

The model will contain the main effects of these two
explanatory variables.

Claim severity will be estimated using the mean positive
claim amount in the corresponding training population,
subject to the selected large-loss treatment.

The baseline is constructed for comparison purposes
and does not represent an observed insurer tariff.

### 4.2 M1: Conventional Actuarial Tariff

The conventional actuarial tariff will consist of
separate frequency and severity generalised linear
models.

Claim frequency will be modelled using a Poisson
distribution with a logarithmic link function and an
exposure offset.

Claim severity will be modelled using a Gamma
distribution with a logarithmic link function.

The suitability of the selected distributions will be
investigated through dispersion, residual and calibration
diagnostics.

The severity model will be fitted to individual positive
recorded claim amounts.

The initial investigation will consider the nine permitted
risk characteristics. The suitability of transformations,
factor groupings and retained explanatory variables will
be investigated using training observations.

The primary M1 specification will contain main effects
without interactions.

Linear effects, grouped effects and natural spline
transformations may be considered where appropriate.

Model specification will consider cross-validation
deviance, statistical diagnostics, interpretability
and actuarial reasoning.

### 4.3 M2: Gradient Boosting

Separate gradient boosting models will be fitted for
claim frequency and claim severity.

The frequency model will account for policy exposure
through the logarithm of exposure in training and
prediction.

Predicted claim counts will be converted into annual
claim frequency before calculating the predicted
annual loss cost.

Hyperparameters will be selected through five-fold
cross-validation using the corresponding frequency
and severity deviance measures.

The validation and test datasets will not be used to
select hyperparameters.

### 4.4 M3: Revised Actuarial Tariff

The revised actuarial tariff will be informed by
the results of the gradient boosting models.

SHAP values and the distribution of training exposure
will be investigated to identify potentially important
interactions.

No more than two distinct additional interactions will
be introduced across the revised frequency and
severity models.

The corresponding main effects will be retained.

Any proposed interactions will be investigated using
training cross-validation before the revised model
specification is fixed.

An independent direct Tweedie model may be considered
as an additional diagnostic. It will not replace the
four principal models in the predefined selection rule.

## 5. Explanatory Variables

The permitted explanatory variables are:

- Area.
- VehPower.
- VehAge.
- DrivAge.
- BonusMalus.
- VehBrand.
- VehGas.
- Density.
- Region.

Only risk characteristics assumed to be available
before the occurrence of a claim will be considered.

Policy identifiers, reported claim counts, recorded
claim counts, claim amounts and reconciliation
indicators will not be used as pricing predictors.

Exposure will be used as an offset or weight where
appropriate.

Sparse factor levels and unusual predictor values
will be examined using training observations.

Any pooling of factor levels or treatment of previously
unobserved levels will be established using training
data and applied consistently to subsequent observations.

## 6. Large Claim Amounts

The primary treatment of large claim amounts will use
the 99.5th percentile of the training severity
observations.

The threshold will be estimated using the type 7
sample quantile.

The excess recorded losses above this threshold will
be accounted for separately through a large-loss
loading.

The primary method will allocate the total excess
losses across the training population in proportion
to policy exposure.

The predicted annual loss cost will equal the product
of predicted annual claim frequency and predicted
capped mean claim severity, together with the annual
large-loss loading.

An alternative frequency-linked loading will also
be considered.

Under this method, the total training excess losses
will be divided by the total predicted number of
training claims. The resulting amount will be added
to the predicted capped severity before calculating
the annual loss cost.

Both methods will recover the total training excess
losses when applied to the corresponding fitted
training predictions.

The 99th percentile and uncapped observations will
be considered through sensitivity analysis.

The uncapped models will not receive an additional
large-loss loading.

During cross-validation, thresholds and loadings
will be calculated using the corresponding
fold-training observations only.

Final evaluation of the combined annual loss costs
will use the original uncapped recorded losses.

## 7. Model Evaluation

### 7.1 Predictive Performance

The primary evaluation metric will be exposure-weighted
mean Tweedie deviance, with a power parameter of 1.5.

The relative improvement of each model over M0 will
be reported.

The relative improvement of each challenger over M1
will also be investigated.

Poisson deviance will be used to investigate frequency
predictions.

Gamma deviance will be used to investigate severity
predictions against the corresponding severity target,
using capped observed amounts when evaluating capped
severity models.

### 7.2 Estimation Uncertainty

Paired bootstrap resampling at policy level will be
used to investigate uncertainty in the relative
difference between model performances.

A total of 2,000 bootstrap iterations will be conducted,
with 95% percentile confidence intervals calculated.

The same sampled policy observations will be used for
both models within each bootstrap iteration.

These intervals represent uncertainty associated with
the evaluation population, conditional on the fitted
models.

They do not account for the full uncertainty associated
with estimating the model parameters or selecting the
model specifications.

The interpretation of the intervals assumes that
resampling individual policies provides a reasonable
representation of the underlying sampling process.

### 7.3 Calibration

Actual-to-expected ratios will be calculated using
the total observed recorded losses divided by the
total predicted losses for the corresponding exposure.

Calibration will be investigated for the portfolio
as a whole, together with:

- Driver-age groups.
- Vehicle-power groups.
- Vehicle brand.
- Predicted risk groups.

The driver-age and vehicle-power groups will correspond
to those established for M0.

Predicted risk groups will be determined using the
predictions of the reference model for each comparison.

Ten approximately equal-exposure groups will be
considered. Identical predicted scores will not be
separated solely to obtain groups of equal size.

Policy counts, exposure, observed claims and expected
claims will be reported alongside the calibration
results.

Where practicable, 95% policy-level bootstrap intervals
will be calculated for the segment calibration and
observed loss cost estimates.

These intervals will be interpreted as individual
intervals rather than simultaneous confidence bounds.

A segment will be regarded as sufficiently supported
for the predefined calibration review if it contains
at least 1,000 policy-years of exposure and 100 expected
claims under the reference model.

A segment will be flagged for material deterioration
if the challenger actual-to-expected ratio is outside
the interval from 0.90 to 1.10 and the absolute
deviation from one increases by more than 0.05.

Results for segments with less experience will also
be reported, but will be interpreted with greater
caution.

The thresholds are project-specific diagnostic criteria
and do not represent formal credibility standards.

### 7.4 Double-Lift Analysis

The principal double-lift analysis will compare
the predictions of M3 with those of M1.

Policies will be ranked according to the ratio of the
predicted annual loss costs.

Approximately equal-exposure groups will be used to
compare the observed and predicted annual loss costs.

Particular attention will be given to the groups
for which the predicted loss costs differ most.

The effect of individual large claims on the observed
differences will also be investigated.

## 8. Model Selection

M1 will initially be compared with the constructed
reference tariff.

A reduction in validation Tweedie deviance of at least
1%, a paired 95% confidence interval for the relative
improvement above zero and an overall actual-to-expected
ratio between 0.95 and 1.05 will provide evidence in
favour of replacing the reference tariff.

Where these criteria are not satisfied, M0 will
provisionally be retained for comparison purposes
and the reasons for the result investigated.

This will not establish that M0 is suitable for an
actual insurance portfolio.

Conditional on M1 providing a defensible reference
for the subsequent comparison, a challenger will be
required to achieve a relative reduction in Tweedie
deviance of at least 1% compared with M1.

The corresponding paired 95% confidence interval
for the improvement should lie above zero.

The overall actual-to-expected ratio should lie
between 0.95 and 1.05.

Material deterioration in the calibration of credible
risk groups will be investigated before recommending
a change in the tariff.

An unresolved material calibration concern will
prevent an unconditional recommendation for adoption,
even where the aggregate performance criteria have
been satisfied.

Where both challengers satisfy the acceptance criteria,
preference will be given to the revised actuarial model
if its deviance is no more than 0.5% higher than that
of the machine learning model.

The sensitivity of the recommendation to alternative
improvement thresholds of 0.5% and 2% will be examined.

The selected modelling approach, model specifications
and relevant evaluation assumptions will be fixed
before the final test evaluation.

If the test results do not support the validation
findings, the recommendation will be downgraded or
reconsidered without further tuning using the test
observations.

No requirement is imposed for a more complex model
to outperform the constructed baseline.

## 9. Commercial Evaluation

The predicted annual loss costs will be converted into
illustrative commercial premiums using explicitly
stated assumptions concerning expenses, commission
and profit margins.

The redistribution of premiums between policyholders
will be investigated both before and after applying
a revenue-neutral adjustment.

The revenue-neutral adjustment will be estimated using
validation predictions and retained for the test
population.

A separate revenue-neutral illustration may also
be calculated using the test predictions alone and
will be identified as such.

Claims inflation stresses will also be considered.

The resulting premiums are illustrative and do not
represent current commercial insurance quotations.

## 10. Limitations

The analysis is based on historical French motor
insurance data.

The cause of the discrepancies between reported and
recorded claim counts remains unknown.

The primary modelling population is conditional on the
reconciliation methodology and may be affected by
selection bias.

The results cannot establish the prospective profitability
of an actual insurer or demonstrate compliance with
current UK insurance pricing requirements.

The absence of an observed incumbent tariff also
limits the commercial interpretation of the model
comparisons.

## Protocol Status

Version: 1.0

Date: 16 December 2026

Status: Experimental protocol established prior to
fitting the pricing models.

Any subsequent methodological amendments will be
recorded in DECISIONS.md, together with their
justification and the stage at which they were made.
