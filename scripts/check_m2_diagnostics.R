x <- targets::tar_read(m2_diagnostics)
paths <- targets::tar_read(m2_diagnostic_tables)
z <- x$calibration
stopifnot(length(paths) == 4L, all(file.exists(paths)),
          all(tapply(z$Policies, z$Factor, sum) == 468308),
          all(tapply(z$Claims, z$Factor, sum) == 18639),
          all(abs(z$TotalGap - z$FrequencyGap - z$SeverityGap - z$ExcessGap) < 1e-5),
          nrow(x$intervals) == sum(z$Deterioration))
cat("\n1. Individual training segments under the primary treatment\n\n")
print(z[c("Factor", "Level", "Exposure", "Claims", "ExpectedClaimsM1", "ExpectedClaimsM2",
          "M1AE", "M2AE", "Supported", "Review")], row.names = FALSE, digits = 6)
cat("\n2. Segments meeting the deterioration thresholds, including those with limited support\n\n")
print(z[z$Deterioration, c("Factor", "Level", "Review", "ChangeInAbsoluteError",
                          "FoldsFurtherFromOne", "FoldsObserved")], row.names = FALSE, digits = 6)
cat("\n3. Observed less predicted M2 cost in EUR per policy-year\n\n")
keep <- z$Deterioration | z$Factor %in% c("DriverAge", "VehiclePower") |
    (z$Factor == "VehicleBrand" & z$Level %in% c("B11", "B12"))
print(z[keep, c("Factor", "Level", "FrequencyGap", "SeverityGap", "ExcessGap", "TotalGap")],
      row.names = FALSE, digits = 6)
cat("\n4. Exploratory paired intervals for the segments in section 2\n\n")
print(x$intervals, row.names = FALSE, digits = 6)
cat("\n5. Out-of-fold Pearson residuals\n\n")
print(x$residuals, row.names = FALSE, digits = 6)
cat("\nThe analysis uses training observations only. Segment definitions overlap.\n")
