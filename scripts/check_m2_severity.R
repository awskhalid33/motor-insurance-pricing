# Inspect the selected severity model and the combined training predictions.
s <- targets::tar_read(m2_severity_search)
cv <- targets::tar_read(m2_training_cv)
t <- targets::tar_read(training_data)
z <- cv$predictions
stopifnot(all(t$eligible$Partition == "train"), all(t$severity$Partition == "train"),
          nrow(s$comparison) == 6L, nrow(s$folds) == 30L,
          s$selected$Claims == 18639L, nrow(z) == 468308L,
          !anyDuplicated(z$IDpol), identical(z$IDpol, t$eligible$IDpol),
          all(z$Fold == t$eligible$Fold), all(is.finite(z$AnnualRiskCost)),
          all(z$AnnualRiskCost > 0), all(file.exists(targets::tar_read(m2_severity_tables))),
          abs(sum(t$severity$ClaimAmount) - cv$overall$ObservedLoss) < 1e-5)
cat("\n1. Capped severity per individual claim\n\n")
print(s$comparison, row.names = FALSE, digits = 8)
cat("\n2. Selected severity specification\n\n")
print(s$selected, row.names = FALSE, digits = 8)
m <- s$folds[s$folds$Candidate == s$selected$Candidate, ]
print(m[, c("AssessmentFold", "AssessmentClaims", "Threshold", "AnnualExcessLoading",
            "BestRound", "SeverityDeviance", "CappedSeverityAE")], row.names = FALSE, digits = 7)
cat("\n3. Selected severity substitutions across rotations\n\n")
f <- s$fallback[s$fallback$Candidate == s$selected$Candidate, ]
print(stats::aggregate(f[c("Area", "VehBrand", "VehGas", "Region")],
                       list(Stage = f$Stage), sum), row.names = FALSE)
cat("\n4. Combined risk costs against original recorded losses\n\n")
print(cv$overall, row.names = FALSE, digits = 8)
print(cv$folds, row.names = FALSE, digits = 7)
cat("\n5. Predicted annual risk cost in EUR\n\n")
print(summary(z$AnnualRiskCost))
cat("\nTraining checks passed. Independent validation remains outstanding.\n")
