# M2. Gradient boosting

## 1. Objective

The investigation will assess whether separate boosted frequency and severity
models improve the prediction of recorded motor claim costs. The comparison
will use the eligible population, policy assignments and acceptance criteria
established in EXPERIMENTAL_PROTOCOL.md.

This document records the implementation choices made before fitting M2 to
the insurance data. The validation and test observations will remain outside
the development procedure.

## 2. Explanatory variables

Vehicle power, vehicle age, driver age, bonus-malus and population density
will retain their original numerical values. Separate indicators will be
constructed for each observed level of area, vehicle brand, fuel and region.
The nine permitted characteristics will be used for both components.

The frequency encoder will be estimated from the fitting policies. The
severity encoder will use one row per fitting claim, with the explanatory
variables obtained from the corresponding policy. Each encoder will retain
a mapping between its columns and the original variables.

Only factor levels observed in the fitting sample will be used. An unseen
level will be assigned to the most frequent fitting level of the same
variable. Ties will be resolved by the first level in radix order. The
number of substitutions will be recorded by variable and fold. This is a
computational convention and does not establish equivalence between risks.
Missing values will cause the check to stop.

## 3. Model specification

The Poisson model will use the recorded claim count and the logarithm of
exposure as the base margin in both fitting and prediction. Predicted claim
counts will be divided by exposure once to obtain annual frequency. Realised
duration will be excluded from the explanatory variables.

The Gamma model will use individual positive claim amounts capped at the
99.5th percentile of the fitting claims using the type 7 sample quantile.
Its initial mean will be the fitting mean of these capped amounts. No
exposure offset will be applied to severity.

The primary annual risk cost will equal predicted annual frequency multiplied
by predicted capped severity, together with the fitting excess loss divided
by fitting exposure. The frequency-linked allowance, 99th percentile cap and
uncapped specification will be examined separately under the frozen protocol.
The combined evaluation will use original recorded losses.

## 4. Five-fold training procedure

For each assessment fold, the following fold will be used for early stopping.
The remaining three folds will be used for the initial fit. This rotation
gives each fold one turn in each of the two evaluation roles.

| Assessment | Early stopping | Initial fit | Refit |
|---:|---:|---|---|
| 1 | 2 | 3, 4, 5 | 2, 3, 4, 5 |
| 2 | 3 | 1, 4, 5 | 1, 3, 4, 5 |
| 3 | 4 | 1, 2, 5 | 1, 2, 4, 5 |
| 4 | 5 | 1, 2, 3 | 1, 2, 3, 5 |
| 5 | 1 | 2, 3, 4 | 1, 2, 3, 4 |

The number of rounds will be selected separately for each candidate and
rotation. The initial fit will stop after 40 successive rounds without a
lower component deviance, subject to a maximum of 600 rounds. The earliest
round giving the minimum recorded deviance will be used. The initial fit
will use the three-fold encoder and cap, including when scoring the stopping
fold. A fresh fit will then use all four fitting folds for the selected
number of rounds, with the encoder, cap and allowance estimated again.
The assessment observations will be scored once for each candidate.

## 5. Candidate selection

Six specifications will be considered for each component. The minimum child
weight constrains the sum of the second derivatives in a child node. It is
not a minimum number of policies or claims.

| Candidate | Maximum depth | Frequency minimum child weight | Severity minimum child weight |
|---|---:|---:|---:|
| C01 | 2 | 50 | 100 |
| C02 | 2 | 10 | 20 |
| C03 | 3 | 50 | 100 |
| C04 | 3 | 10 | 20 |
| C05 | 4 | 50 | 100 |
| C06 | 4 | 10 | 20 |

CPU histogram trees will be fitted sequentially with a learning rate of
0.05, full row and column sampling, L2 penalty of 1 and L1 penalty of 0.
The initial thread limit is eight and the seed is 42. Parameters that are
not specified will use the defaults in the recorded XGBoost version.

The frequency candidate will minimise pooled Poisson deviance per unit of
exposure. The severity candidate will minimise pooled mean Gamma deviance
per individual claim, applying the corresponding fitting cap to assessment
amounts. Ties will be resolved in candidate order, favouring shallower trees
and then the larger minimum child weight. Each final component will use the
median of the five selected round counts for its winning candidate.

Since training cross-validation is used for tuning, the selected candidate's
training result may be optimistic. The independent validation comparison will
determine whether the improvement criteria are satisfied. No changes to the
selection criteria are made here.

## 6. Subsequent investigations

The exposure groups recorded in D020 will be examined for M2. Training SHAP
contributions will be checked on the log scale. Frequency explanations will
use one policy-year of exposure. Contributions for indicators will be summed
within each original characteristic before summarising their magnitudes.

Any proposed interactions for M3 will be assessed using training data. The
limit of two additional interactions across both components remains in force.
Subsequent changes to this design will be recorded in DECISIONS.md.
