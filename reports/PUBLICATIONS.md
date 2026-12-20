# Motor insurance pricing publications

The committee paper and technical report are available as standalone HTML and PDF files. The revised technical report includes three supplementary pages on record dependence, capped calibration, claim amounts and validation risk ranking. The underlying evaluation remains the one recorded at commit a29ac23.

## Reproduction

Run `Rscript scripts/render_publications.R` from the project root. This builds both standalone HTML papers using base R. The older entry point `scripts/render_committee.R` calls the same renderer. The default run leaves PDFs unchanged. Use `Rscript scripts/render_publications.R --pdf` to regenerate both PDFs if WeasyPrint is on the system path. The PDF renderer is separate from the R environment. Font substitutions can affect pagination. Check the two-page and ten-page layouts after rebuilding.

The Quarto alternative for the technical report is `quarto render reports/pricing_review.qmd --to html`. It uses the same R source, text and CSS as the direct renderer. This command replaces reports/pricing_review.html. The committed HTML used the direct renderer.

## Editing

Edit reports/committee.txt and reports/technical.txt. Each @@ line starts a new page with a running heading. Lines beginning with $ insert a named exhibit from scripts/publication.R. The shared print and screen rules are in reports/publication.css. For future studies, reuse these rules with a new data reader and text. Keep the report date, source note and portfolio labels specific to each study.

The recommendation and interpretation are authored for commit a29ac23. They require editorial review if the evidence changes. Tables 2 and 3 of the technical report use the recorded portfolio audit and partition totals. The comparison chart, segment flags, stress results, excess loss reconstruction and movement chart use the exported CSVs. No training, model fitting or final test scoring takes place.

Tables 7 to 10 are editorial summaries of the supplementary CSVs. The HTML renderer does not regenerate the supplementary analysis. Check the source tables separately using the commands in [the reproducibility record](../REPRODUCIBILITY.md). The revised PDFs were printed from the HTML using WeasyPrint at A4 size. PDF appearance can vary with the print engine.

## Sources for the interpretation

The dispersion example uses the [M1 coefficients](../outputs/tables/actuarial_coefficients.csv).
The interaction discussion uses the [training screen](../outputs/tables/m3_screen_overall.csv),
[cell contributions](../outputs/tables/m3_f_cells.csv) and [M3 specification](../M3_SPECIFICATION.md).
The cell contribution includes all 442 claims in that group. The largest-claim
sensitivity changes one amount across the full training sample with predictions fixed.
The [validation margin comparison](../outputs/tables/commercial_validation_margin_influence.csv)
holds premiums and expenses fixed. These passages are editorial summaries.

The [ranking supplement](../supplement/ranking/README.md) documents Tables 9 and 10, the concentration chart and the validation loss ratios by age and bonus-malus.
