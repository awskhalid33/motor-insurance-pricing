# M3 interaction assessment

## Purpose

This assessment investigates whether two patterns identified in the fitted
boosted models can improve the grouped actuarial tariff. The choice of
interactions follows inspection of the training SHAP results and precedes
the comparison below. The independent validation and test partitions remain
outside this assessment.

## Candidate interactions

The frequency model will examine driver age by bonus-malus. Previous claim
experience may have a different association with claim frequency across
driver ages. The pair ranked first in the training SHAP interaction analysis.
All 25 grouped cells contained claims, although one had only 12 claims.

The capped severity model will examine vehicle age by driver age. This
tests whether the association between vehicle age and conditional claim
size varies across driver ages. This pair also ranked first. The smallest
claim count across its 25 cells was 38.

Both pairs retain main effects already present in the grouped area model.
Each full interaction adds 16 nominal parameters to its component. The
bonus-malus and density pair would require an additional main effect or
a change in the geographical specification. Neither is proposed here.

The SHAP rankings describe a single training fit. The frequency interaction
analysis used 1,000 sampled policies per fold and the severity analysis used
all 18,639 individual claims. Similar ranks across subsets of the same fit
do not establish that the interactions will generalise. The training
comparison is exploratory because these observations informed the shortlist.

## Comparisons

| Code | Claim frequency | Capped severity |
|---|---|---|
| M1 | Original | Original |
| F | Driver age by bonus-malus | Original |
| S | Original | Vehicle age by driver age |
| FS | Driver age by bonus-malus | Vehicle age by driver age |

The two revised components will be estimated separately on the four
fitting folds of each rotation. The remaining fold will be used for
assessment. Each model retains the eight grouped main effects. The
frequency model uses a Poisson log link and log exposure offset. The
Gamma model uses a log link and one observation per recorded claim.

The cap is the type 7 sample quantile at 99.5% of fitting claim amounts.
The excess divided by fitting exposure gives the annual allowance. The
same allowance applies to all four specifications within each rotation.
The primary comparison uses the original recorded losses.

Existing M1 predictions will be matched by policy identifier. The capped
severity prediction is recovered by subtracting the fold allowance from
the annual risk cost and dividing by annual frequency. The three pooled
M1 deviances must agree with the previous training results.

## Interpretation

The principal comparison uses exposure-weighted mean Tweedie deviance
at power 1.5. Positive percentage gains indicate a lower deviance than M1.
Component deviances, portfolio calibration, fitting-cell support and the
individual assessment folds will also be examined.

Two descriptive checks assess sensitivity to individual observations
and folds. The first sets only the largest individual training claim amount
to zero in the assessment losses. The second omits each fold in turn
from the pooled score. Both keep the predictions fixed and leave the
original observations unchanged.

The comparison makes no automatic choice. A proposed interaction should
improve the relevant component and have a defensible effect on combined
loss cost, with sufficient support for the fitted effects. Conflicting
results and sensitivity to large losses will be documented before fixing
M3. The validation criteria in EXPERIMENTAL_PROTOCOL.md remain unchanged.
