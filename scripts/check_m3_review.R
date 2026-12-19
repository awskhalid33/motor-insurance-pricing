screen <- targets::tar_read(m3_screen)
result <- targets::tar_read(m3_f_diagnostics)
ci <- targets::tar_read(m3_f_intervals)
paths <- targets::tar_read(m3_f_tables)
cells <- result$cells
z <- result$calibration
o <- screen$overall
f <- o[o$Model == "F", ]
stopifnot(nrow(f) == 1L, nrow(cells) == 25L, nrow(z) == 30L,
          length(paths) == 3L, all(file.exists(paths)), nrow(ci) == 3L,
          all(ci$Iterations == 2000L), all(ci$Confidence == .95),
          all(ci$Policies == 468308L), all(ci$LowerPct <= ci$UpperPct),
          min(cells$MinFittingClaims) == min(screen$support$MinFrequencyCellClaims),
          abs(ci$GainPct[1] - sum(cells$FrequencyGainPP)) < 1e-7,
          abs(ci$GainPct[2] - f$GainPct) < 1e-7,
          abs(ci$GainPct[3] - f$GainWithoutMaxPct) < 1e-7)
cat("\n1. Paired training-policy bootstrap with fixed out-of-fold predictions\n\n")
print(ci, row.names = FALSE, digits = 6)
cat("\n2. Five cells with the fewest fitting claims and the cell containing the largest claim\n\n")
print(cells[seq_len(nrow(cells)) <= 5 | cells$ContainsLargest, ], row.names = FALSE, digits = 5)
cat("\n3. Largest contributions to the Poisson deviance change, in percentage points\n\n")
keep <- order(-abs(cells$FrequencyGainPP))[1:8]
print(cells[keep, c("DriverAge", "BonusMalus", "Claims", "MinFittingClaims",
                    "M1CountAE", "FCountAE", "FoldsWithLowerPoisson",
                    "FrequencyGainPP", "LossCostGainPP")], row.names = FALSE, digits = 5)
cat("\n4. Loss calibration by segment\n\n")
print(z[, c("Factor", "Level", "Claims", "M1AE", "FAE", "ChangeInAbsoluteError",
            "Supported", "Review")], row.names = FALSE, digits = 5)
cat("\nSegments flagged for review under the protocol =", sum(z$Review), "\n")
if (any(z$Deterioration)) {
    print(z[z$Deterioration, c("Factor", "Level", "M1AEWithoutMax", "FAEWithoutMax",
                              "Supported", "Review")], row.names = FALSE, digits = 5)
}
cat("\nIntervals are conditional on the fitted predictions and the training shortlist.\n")
cat("No validation or test data have been used for this review.\n")
