# Motor tariff comparison

Open index.html in a browser with JavaScript enabled. The file works offline.
Select a profile and choose a tariff to see how its annual premium is calculated.
M1 is the comparison basis. The bars show premiums relative to the highest
premium for the selected profile.

The examples use one year of exposure in R24. Each area has a fixed illustrative
density. Some combinations may be rare or absent in the original portfolio.
The 5,760 combinations have no portfolio weights. They cannot establish
commercial performance or the causal effect of changing a rating factor.

The four training fits use the primary capped severity and flat excess allowance.
Premiums include EUR 30 of fixed expenses, 10% commission, 5% variable expenses
and 5% target profit. They exclude tax and any revenue-neutral adjustment.
These illustrations do not constitute offers of cover or approval of a tariff.

Run the following from the project root with the original verified targets store.

    Rscript scripts/build_quote.R
    Rscript scripts/check_quote.R

The build replaces the generated quote/index.html. The check compares all
23,040 illustrations to fresh predictions on the same synthetic grid in reverse
order. Neither step refits models or scores the reserved test population.
