# Data Sources

## 1. Motor Insurance Frequency Data

The proposed frequency dataset is freMTPL2freq, available
through OpenML. The dataset is intended to provide information
on individual motor insurance policies, including policy
exposure, claim counts and explanatory variables.

| Attribute | Details |
|-----------|---------|
| Dataset | freMTPL2freq |
| Provider | OpenML |
| Candidate dataset ID | 41214 |
| Candidate URL | https://www.openml.org/d/41214 |
| Country | France |
| Version | Pending verification |
| Retrieval date | Pending |
| Number of observations | Pending |
| SHA-256 checksum | Pending |
| Licence | Pending verification |

## 2. Motor Insurance Severity Data

The proposed severity dataset is freMTPL2sev, also available
through OpenML. This dataset is intended to provide information
on the amounts associated with recorded claims.

Claim amounts and counts will be aggregated by policy
identifier before the frequency and severity datasets are
joined. This is necessary to avoid counting the exposure
of policies with multiple claims more than once.

| Attribute | Details |
|-----------|---------|
| Dataset | freMTPL2sev |
| Provider | OpenML |
| Candidate dataset ID | 41215 |
| Candidate URL | https://www.openml.org/d/41215 |
| Country | France |
| Version | Pending verification |
| Retrieval date | Pending |
| Number of observations | Pending |
| SHA-256 checksum | Pending |
| Licence | Pending verification |

## 3. Claims Reserving Data

The proposed source for the reserving analysis is the
Casualty Actuarial Society Schedule P dataset.

The analysis will focus on private passenger auto liability
insurance in the United States. Historical development data
will be used to compare estimated and subsequently observed
claim payments.

The insurer selection, available development periods, units
and conditions of use will be established before the
reserving analysis begins.

## 4. UK Regulatory Information

The Financial Conduct Authority's ICOBS 6B rules will be
considered when constructing synthetic examples of motor
insurance renewal pricing.

The scope of the applicable rules and any relevant
exceptions will be verified before the examples are
constructed.

## 5. Data Preparation and Limitations

The original data files will remain unchanged. All data
preparation will be conducted using R scripts so that the
process can be reproduced.

The number of observations, total exposure, number of claims
and total claim amounts will be recorded before and after
the main stages of data preparation.

Any excluded observations will be documented, together with
the reasons for their exclusion and the potential effect on
the analysis.

Raw and processed data will not be committed to the Git
repository.

At the current stage, the proposed datasets have not been
downloaded and their versions, contents and conditions of
use remain to be verified.

## Initial Data Quality Investigation

Both datasets were successfully imported into R, with
678,013 observations in the frequency dataset and 26,639
observations in the severity dataset.

All policy identifiers in the frequency dataset were found
to be unique. Furthermore, no missing observations were
identified in either dataset.

A comparison between the datasets identified 9,116 policies
with positive reported claim counts but no corresponding
severity records. These policies accounted for 9,657
reported claims.

Among the policies with corresponding severity records,
24,943 had equal reported and recorded claim counts,
whereas one policy had two reported claims and only one
recorded severity observation.

In addition, 195 severity records associated with six
policy identifiers could not be matched to the frequency
dataset. The total recorded amount associated with these
observations was EUR 788,714.18.

The original frequency dataset contained a total exposure
of 358,499.445463 policy-years and 36,102 reported claims.
The total recorded claim amount across the original
severity dataset was EUR 60,697,930.68.

Capping exposures at one year reduced the total exposure
by 139.34 policy-years (approximately 0.039%), whilst
capping reported claim counts at four reduced the total
reported claim count by 46 (approximately 0.127%).

Although the aggregate effect of these adjustments was
relatively small, their effect on individual observations
and subsequent model estimates requires further
investigation.

No observations were removed or adjusted during the
initial data quality investigation.

The results of this investigation will be used to establish
a consistent policy-level dataset before the statistical
models are fitted.

## Data Availability and Preservation

The original datasets are retained without modification.
The corresponding versions, file sizes, record counts
and checksums are recorded in data_manifest.yml.

A separate compressed archive containing both original
datasets and their source metadata was created and
verified.

Both datasets were subsequently recovered from the
archive under simulated loss of internet access. The
checksums of the recovered files were found to match
those recorded in the data manifest.

Public archival copies have not yet been established.

## Reconciled Modelling Population

The frequency and severity datasets were reconciled by
aggregating the severity observations by policy
identifier before joining the datasets.

The primary modelling population consists of 668,897
policies, with 9,116 unresolved policies retained
separately.

The original reported claim counts, recorded claim
counts and recorded claim amounts have been preserved
as separate variables.

The primary modelling population contains 26,444
recorded severity observations and a total recorded
claim amount of EUR 59,909,216.50.

The 195 severity observations without corresponding
policy identifiers were retained separately and were
not included in the primary modelling population.

Checks were implemented to verify the conservation of
policy identifiers, exposures, claim counts and
recorded claim amounts.

The results of the reconciliation and the alternative
assumptions are available in outputs/tables/.

The primary modelling target represents recorded
positive claim costs within the eligible population.
It does not necessarily represent the total cost of
all reported insurance incidents.
