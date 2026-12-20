# Data sources and reconciliation

## French motor third-party liability

The pricing review uses two French motor insurance files retrieved from
OpenML on 15 December 2026. The frequency file contains one record per
policy identifier. The severity file contains individual recorded claim
amounts in euros. A policy identifier may occur more than once in that file.

| Source | OpenML ID | Version | File ID | Rows | Columns | Bytes |
|:---|---:|---:|---:|---:|---:|---:|
| [freMTPL2freq](https://www.openml.org/d/41214) | 41214 | 1 | 20649148 | 678,013 | 12 | 36,288,567 |
| [freMTPL2sev](https://www.openml.org/d/41215) | 41215 | 1 | 20649149 | 26,639 | 2 | 376,555 |

The [CASdatasets documentation](https://dutangc.github.io/CASdatasets/reference/freMTPL.html)
and [OpenML description](https://www.openml.org/api/v1/json/data/41214)
refer to 677,991 policies. The verified frequency file contained 678,013
rows with distinct policy identifiers, a difference of 22. We used the
file count for reconciliation and partitioning. The source descriptions
do not explain the difference. Distinct identifiers may represent related risks.

The [data manifest](data_manifest.yml) records the ARFF download links,
field names, metadata locations and checksums. It cites Dutang, C. and
Charpentier, A. (2018), *CASdatasets: Insurance datasets*. The OpenML
metadata recorded at acquisition list CC0 for both files. The
[CASdatasets project](https://dutangc.github.io/CASdatasets/) lists
GPL version 2 or later for the R package. These statements describe
different materials. The repository's MIT licence covers the project
code. The repository does not redistribute the source files.

| File | SHA-256 recorded at acquisition |
|:---|:---|
| freMTPL2freq.arff | `a45363e056e2ea56408b38eeb9d4d04d7f6c6982eb7a14ed5e807c7c71807cdd` |
| freMTPL2sev.arff | `047632016b87e132247124f449a95d6d0e9f8ba05f2fe0947ef76ab8aaa10e0a` |

Run `Rscript scripts/download_data.R` from the project root after
restoring the R environment. The [acquisition code](R/data_acquisition.R)
checks local files against the manifest. Both original files were also
recovered from a separate archive during a simulated loss of internet
access. Their checksums matched the manifest. The archive, raw files
and processed policy records are excluded from Git. The manifest lists
no alternative public mirrors.

## From reported claims to recorded losses

The initial audit found unique frequency identifiers and no missing field
values in either source. Matching across files revealed a separate problem.
For 9,116 policy identifiers with 9,657 reported claims, the severity file
contained no corresponding amount. Their claim costs remain unknown.

We aggregated severity records by identifier before joining to the frequency
file so that multiple claims did not duplicate exposure. We retained the
individual amounts for severity modelling and applied the cap per claim.

| Frequency records | Records | Policy-years | Reported claims | Matched claims |
|:---|---:|---:|---:|---:|
| Original | 678,013 | 358,499.45 | 36,102 | 26,444 |
| Set aside for missing amounts | 9,116 | 4,605.46 | 9,657 | 0 |
| Eligible | 668,897 | 353,893.99 | 26,445 | 26,444 |

Of the eligible records, 643,953 had zero claims and 24,943 had equal
positive reported and recorded counts. One further record reported two
claims and had one recorded amount of EUR 543.33. The primary comparison
retained that amount and counted one recorded claim.

The severity file contained EUR 60,697,930.68 in total. Six identifiers
with 195 amounts totalling EUR 788,714.18 had no matching frequency
record. Excluding these amounts left EUR 59,909,216.50 across 26,444
claims. The estimates concern recorded losses in the eligible population.

[Portfolio totals](outputs/tables/reconciliation_portfolio.csv) · [Count reconciliation](outputs/tables/reconciliation_groups.csv) · [Alternative assumptions](VALIDATION_RECONCILIATION.md)

## Interpretation

Capping exposure at one year in the initial audit reduced total exposure
by 139.34 policy-years. Limiting reported counts to four reduced the
reported total by 46 claims. The audit preserved the source values.

The split assigned different policy identifiers to training, validation
and test. Related risks may appear under different identifiers. The
[record review](supplement/README.md) examines matching profiles and
the concentration of missing amounts in the lower identifier range.
The [severity review](supplement/severity/README.md) examines recurring
claim amounts. The files do not establish common ownership or explain
the settlement process behind those amounts.

## Other studies

The [UK renewal exercise](UK_RENEWAL_CONTROL.md) uses ten synthetic
examples in sterling. They contribute no observations to the French
pricing analysis. A separate US private passenger auto reserving study
using Schedule P data is planned. No reserving results enter this review.
