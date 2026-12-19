# Compare claim counts using the training folds only.
s <- targets::tar_read(m2_frequency_search)
p <- targets::tar_read(training_data)$eligible
z <- s$predictions
stopifnot(nrow(s$comparison) == 6L, nrow(s$folds) == 30L,
          nrow(z) == 468308L, sum(p$ModelCount) == 18639L,
          all(p$Partition == "train"), identical(z$IDpol, p$IDpol),
          all(z$Fold == p$Fold), !anyDuplicated(z$IDpol),
          all(z$Exposure == p$Exposure), all(z$ExpectedClaims > 0),
          isTRUE(all.equal(z$ExpectedClaims, z$AnnualFrequency * z$Exposure)),
          all(file.exists(targets::tar_read(m2_frequency_tables))))
cat("\n1. Training cross-validation by frequency candidate\n\n")
print(s$comparison, row.names = FALSE, digits = 8)
cat("\n2. Selected frequency specification\n\n")
print(s$selected, row.names = FALSE, digits = 8)
folds <- s$folds[s$folds$Candidate == s$selected$Candidate, ]
print(folds[, c("AssessmentFold", "StoppingFold", "RoundsEvaluated", "BestRound",
                "Claims", "ExpectedClaims", "ActualExpectedRatio", "FrequencyDeviance")],
      row.names = FALSE, digits = 8)
cat("\n3. Frequency deviance per policy-year\n\n")
tables <- targets::tar_read(config)$paths$tables
m0 <- utils::read.csv(file.path(tables, "reference_cv_overall.csv"))$FrequencyDeviance
m1 <- targets::tar_read(actuarial_candidates)$selected_cv$overall$FrequencyDeviance
m2 <- s$selected$FrequencyDeviance
stopifnot(length(m0) == 1L, length(m1) == 1L, m0 > 0, m1 > 0)
print(data.frame(Model = c("M0", "M1", "M2"), Deviance = c(m0, m1, m2)),
      row.names = FALSE, digits = 8)
cat("M2 reduction relative to M1 (%):", round(100 * (1 - m2 / m1), 4), "\n")
cat("\n4. Actual to expected claim counts by exposure period\n\n")
a <- targets::tar_read(m1_exposure_cv)$exposure_cv
b <- s$exposure_cv
a <- a[match(b$Period, a$Period), ]
stopifnot(all(a$Policies == b$Policies), all(a$Claims == b$Claims),
          isTRUE(all.equal(a$Exposure, b$Exposure)))
print(data.frame(Period = b$Period, Policies = b$Policies, Claims = b$Claims,
                 M1AE = a$AE, M2AE = b$AE, M2FoldsAboveOne = b$FoldsAboveOne),
      row.names = FALSE, digits = 6)
cat("\n5. Selected candidate substitutions across rotations\n\n")
f <- s$fallback[s$fallback$Candidate == s$selected$Candidate, ]
print(stats::aggregate(f[c("Area", "VehBrand", "VehGas", "Region")],
                       list(Stage = f$Stage), sum), row.names = FALSE)
cat("\nAll frequency checks passed. Independent validation remains outstanding.\n")
