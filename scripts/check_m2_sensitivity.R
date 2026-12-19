x <- targets::tar_read(m2_sensitivity)
a <- x$overall
f <- x$folds
b <- x$loadings
stopifnot(nrow(a) == 5L, nrow(f) == 25L, nrow(b) == 25L, nrow(x$segments) == 20L,
          all(a$Policies == 468308L), all(file.exists(targets::tar_read(m2_sensitivity_tables))),
          all(abs(b$AnnualLoading * b$FittingExposure +
                  b$PerClaimLoading * b$FittedClaims - b$ExcessLoss) < 1e-5),
          all(b$ExcessLoss[b$Method == "uncapped"] == 0))
a$ReductionPct <- 100 * a$ImprovementOverM1
a$WithoutFold1Pct <- vapply(seq_len(nrow(a)), function(i) {
    z <- f[f$Method == a$Method[i] & f$Probability == a$Probability[i] & f$Fold != 1L, ]
    stopifnot(nrow(z) == 4L)
    100 * (1 - sum(z$M2Deviance * z$Exposure) / sum(z$M1Deviance * z$Exposure))
}, numeric(1))
cat("\n1. Matched large-loss treatments on all five training folds\n\n")
print(a[c("Probability", "Method", "M1Deviance", "M2Deviance", "ReductionPct",
          "M1AE", "M2AE", "FoldsImproved", "WithoutFold1Pct")], row.names = FALSE, digits = 7)
cat("\n2. Reduction in Tweedie deviance relative to M1 by assessment fold (%)\n\n")
for (i in seq_len(nrow(a))) {
    z <- f[f$Method == a$Method[i] & f$Probability == a$Probability[i], ]
    cat(sprintf("%.3f %-18s", a$Probability[i], a$Method[i]),
        sprintf("%8.3f", 100 * z$ImprovementOverM1[order(z$Fold)]), "\n")
}
cat("\n3. Actual to expected recorded losses by segment\n\n")
print(x$segments[c("Probability", "Method", "Segment", "M1AE", "M2AE")],
      row.names = FALSE, digits = 6)
cat("\n4. Primary and alternative fitting allowances\n\n")
print(b[b$Method != "uncapped", c("Probability", "Method", "Fold", "Threshold",
                                   "FittedClaims", "AnnualLoading", "PerClaimLoading")],
      row.names = FALSE, digits = 7)
cat("\nChecks passed. The comparison retains all original assessment losses.\n")
