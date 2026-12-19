# Show training checks by default. The results mode reads completed targets only.
args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) args <- "training"
stopifnot(length(args) == 1L, args %in% c("training", "results"))
show_table <- function(title, x) {
    cat("\n", title, "\n\n", sep = "")
    print(x, row.names = FALSE, digits = 8)
}
setup <- targets::tar_read(validation_setup)
stopifnot(isTRUE(setup$verified), all(setup$metrics$Policies == 468308L),
          all(setup$metrics$Claims == 18639L), nrow(setup$metrics) == 4L)
show_table("Saved models on eligible training policies", setup$metrics)
show_table("Training assumptions", data.frame(Cap = setup$cap, AnnualLoading = setup$allowance,
           Power = setup$settings$tweedie_power, Draws = setup$settings$bootstrap_iterations))
if (args == "training") {
    cat("\nTraining checks passed. This check has read only the training summary.\n")
} else {
    x <- targets::tar_read(validation_scored)
    pairs <- targets::tar_read(validation_pairs)
    cal <- targets::tar_read(validation_segments)
    gates <- targets::tar_read(validation_criteria)
    lift <- targets::tar_read(validation_double_lift)
    paths <- targets::tar_read(validation_tables)
    n <- x$population
    m <- x$metrics
    stopifnot(n$Original == 101702L, n$Eligible + n$Quarantined == n$Original,
              n$Eligible == nrow(x$data), all(m$Policies == n$Eligible),
              all(m$Claims == n$SeverityRows), sum(lift$Policies) == n$Eligible,
              nrow(pairs) == 5L, nrow(gates) == 9L, all(pairs$Iterations == 2000L),
              all(pairs$LowerPct <= pairs$UpperPct), length(paths) == 7L,
              all(file.exists(paths)), all(file.size(paths) > 0))
    dev <- setNames(m$TweedieDeviance, m$Model)
    gain <- 100 * (1 - dev[pairs$Challenger] / dev[pairs$Reference])
    stopifnot(max(abs(gain - pairs$GainPct)) < 1e-7,
              all(cal$Review == (cal$Supported & cal$Deterioration)))
    show_table("Validation population", n)
    show_table("Primary validation metrics", m)
    show_table("Paired improvements in per cent", pairs)
    show_table("Provisional criteria before investigating calibration", gates)
    show_table("Supported segments flagged for review",
               cal[cal$Review, c("Reference","Challenger","Factor","Level","Exposure",
                                  "ReferenceClaims","ReferenceAE","ChallengerAE",
                                  "ChallengerLower","ChallengerUpper")])
    show_table("M3 relative to M1 by exposure band", lift)
    show_table("M2 substitutions", x$fallback)
    cat("\nAll seven aggregate outputs verified. No final test comparison has been run here.\n")
}
