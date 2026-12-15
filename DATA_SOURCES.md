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
