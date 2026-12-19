x <- targets::tar_read(m3_screen)
paths <- targets::tar_read(m3_screen_tables)
m1 <- targets::tar_read(actuarial_candidates)$selected_cv$overall
o <- x$overall
f <- x$folds
s <- x$support
stopifnot(length(paths) == 3L, all(file.exists(paths)),
          identical(o$Model, c("M1", "F", "S", "FS")),
          nrow(s) == 5L, nrow(f) == 20L, all(table(f$Model, f$Fold) == 1L),
          all(o$Policies == 468308), all(o$Claims == 18639),
          all(s$FrequencyParameters == 69L), all(s$SeverityParameters == 69L),
          all(s$MinFrequencyCellClaims > 0), all(s$MinSeverityCellClaims > 0),
          abs(o$TweedieDeviance[1] - m1$TweedieDeviance) < 1e-6,
          abs(o$GainPct[1]) < 1e-7,
          abs(o$FrequencyDeviance[2] - o$FrequencyDeviance[4]) < 1e-9,
          abs(o$SeverityDeviance[3] - o$SeverityDeviance[4]) < 1e-9)
cat("\n1. Interaction support in the fitting folds\n\n")
print(s, row.names = FALSE, digits = 7)
cat("\n2. Pooled out-of-fold performance\n\n")
print(o, row.names = FALSE, digits = 8)
cat("\n3. Performance by assessment fold\n\n")
print(f[, c("Fold", "Model", "FrequencyDeviance", "SeverityDeviance",
            "TweedieDeviance", "LossAE", "GainPct", "GainWithoutMaxPct")],
      row.names = FALSE, digits = 7)
cat("\n4. Incremental gains in percentage terms\n\n")
print(data.frame(
    Comparison = c("Frequency component, F against M1", "Severity component, S against M1",
                   "Loss cost, FS against F", "Loss cost, FS against S"),
    GainPct = 100 * (1 - c(o$FrequencyDeviance[2] / o$FrequencyDeviance[1],
                           o$SeverityDeviance[3] / o$SeverityDeviance[1],
                           o$TweedieDeviance[4] / o$TweedieDeviance[2],
                           o$TweedieDeviance[4] / o$TweedieDeviance[3]))
), row.names = FALSE, digits = 7)
cat("\nPositive gains indicate lower deviance. The maximum-claim check holds predictions fixed.\n")
cat("Training comparison complete. No M3 specification has been selected.\n")
