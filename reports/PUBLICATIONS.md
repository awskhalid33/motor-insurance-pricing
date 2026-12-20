# Motor insurance pricing publications

The two PDFs and HTML files can be opened directly. They were generated using values from the saved terminal summaries. Rebuild the HTML from the full CSVs in the original Motor Pricing Review project before release. The bundle contains no policy records.

## Installation

Keep a copy of the earlier reports, including the untracked Quarto source. Merge the reports and scripts folders into the corresponding folders at the project root. Review the changes with Git. No changes to the frozen R directory or pipeline are needed.

Run `Rscript scripts/render_publications.R` from the project root. This builds both standalone HTML papers using base R. The older entry point `scripts/render_committee.R` calls the same renderer. The default run leaves PDFs unchanged. Use `Rscript scripts/render_publications.R --pdf` to regenerate both PDFs if WeasyPrint is on the system path. The PDF renderer is separate from the R environment. Font substitutions can affect pagination. Check the two-page and seven-page layouts after rebuilding.

The Quarto alternative for the technical report is `quarto render reports/pricing_review.qmd --to html`. It uses the same R source, text and CSS as the direct renderer. This command replaces reports/pricing_review.html. The bundled HTML used the direct renderer.

## Editing

Edit reports/committee.txt and reports/technical.txt. Each @@ line starts a new page with a running heading. Lines beginning with $ insert a named exhibit from scripts/publication.R. The shared print and screen rules are in reports/publication.css. For future studies, reuse these rules with a new data reader and text. Keep the report date, source note and portfolio labels specific to each study.

The recommendation and interpretation are authored for commit 44c0542. They require editorial review if the evidence changes. Tables 2 and 3 of the technical report use the recorded portfolio audit and partition totals. The comparison chart, segment flags, stress results, excess loss reconstruction and movement chart use the exported CSVs. No training, model fitting or final test scoring takes place.
