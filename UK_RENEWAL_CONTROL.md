# UK motor renewal pricing control

## Scope

This is a synthetic illustration for an individual UK consumer buying
annual motor cover directly from one insurer. Each case assumes a single
original sales channel, the same product still available to new customers,
a single annual payment and no add-ons. Amounts use a common final price
basis in GBP. The example does not calculate tax or convert the French
portfolio premiums. It uses no policy records, fitted models or test data.

## Control design

The [FCA Handbook, ICOBS 6B.1](https://handbook.fca.org.uk/handbook/icobs6b/icobs6bs1)
defines the chapter's application. It includes consumer motor and home
renewal pricing and certain related activities. ICOBS 6B.1.3R excludes
the group policies described there. The illustration assumes the cases
are in scope and does not automate that determination.

Under [ICOBS 6B.2.1R](https://handbook.fca.org.uk/handbook/icobs6b/icobs6bs2),
the firm compares the proposed renewal with the equivalent new business
price (ENBP) when preparing the renewal notice. A proposal above that
amount is flagged. The proposed price is reduced to the ENBP in this
simulation. Lower and equal prices are retained. Last year's premium
does not determine the comparator.

For the single-channel cases, ICOBS 6B.2.5R and 6B.2.6G inform the choice
of channel. The two comparison websites are separate routes. Where the
original route is no longer open to new customers or cannot be identified,
the example uses the open route with the most new customers. The counts
are invented for the exercise. A tie or absence of evidence results in
manual review. An unrecognised channel code is rejected as a data error.
A missing quote alone does not justify changing the channel.

For each synthetic case, the risk key represents all other rating
information. Product, cover, excess, channel and quote timestamp must
also agree. A single exact quote is required. An absent, mismatched or
ambiguous quote results in a hold. These matching and hold procedures
are local safeguards chosen for the demonstration.

The input price precedes both listed discounts. The example deducts an
eligible insurer-funded monetary incentive and an applicable negotiated
discount once each, following ICOBS 6B.2.9R, 6B.2.10R and 6B.2.16R.
Eligibility and the amounts are supplied as assumptions. All comparisons
use whole pence. A one-penny excess is flagged.

## Results on the constructed cases

| Outcome | Cases | Treatment |
|---|---:|---|
| Below comparator | 2 | Keep proposed premium |
| Equal to comparator | 2 | Keep proposed premium |
| Above comparator | 4 | Reduce to comparator |
| Held | 2 | Investigate before quoting |

The eight matched proposals total £4,070.01. The revised total is
£4,005.00, a reduction of £65.01. UK04 contributes one penny. UK05
shows why the discount matters. Its £500 proposal is less than the
£510 price before the £25 discount but exceeds the £485 comparator.

UK09 has a quote from another comparison website. UK10 has no quote.
Neither case receives an automatic price. Both are excluded from the
monetary totals. The frequency of flags is a feature of the constructed
examples and cannot estimate the prevalence of errors in an insurer's book.

## Limitations and sources

The control assumes comparable risks and accurate channel and discount
inputs. It does not establish that the underlying pricing engine treats
customers fairly across tenure. Multi-channel sales, changes of product
including the conditions in ICOBS 6B.2.7R, closed books, packages,
subscription policies, incentives other than the specified discounts,
intermediary remuneration, premium finance and additional products
require separate consideration. A discontinued channel in this example
still has an open product elsewhere.

The [FCA pricing practices Q&A](https://www.fca.org.uk/publication/policy/ps21-5-questions-answers.pdf)
provides further context on channels and incentives. The Handbook
provisions above were reviewed on 19 December 2026. This exercise
provides no compliance opinion or assessment of fair value.

## Reproduction

```sh
Rscript scripts/run_tests.R
Rscript -e 'targets::tar_make(names = uk_renewal_tables)'
Rscript scripts/check_uk_renewal.R
```

The cases CSV reports prices in pence. The totals CSV reports GBP
for matched cases only. The original proposed premiums are preserved.
