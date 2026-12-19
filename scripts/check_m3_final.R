# Score the saved components in a fresh session without using outcomes as inputs.
# Load the rating helpers in the same environment as the scoring functions.
project <- new.env(parent = globalenv())
for (path in list.files("R", pattern = "[.]R$", full.names = TRUE)) {
    sys.source(path, envir = project)
}
helpers <- c("pricing_predictors", "reference_rating_data", "initial_rating_groups",
             "m3_screen_groups", "predict_m3_tariff")
stopifnot(all(vapply(helpers, exists, logical(1), envir = project,
                     mode = "function", inherits = FALSE)))
model <- targets::tar_read(m3_tariff)
report <- targets::tar_read(m3_training_summary)
paths <- targets::tar_read(m3_training_tables)
figure <- targets::tar_read(m3_training_figure)
training <- targets::tar_read(training_data)
p <- training$eligible
y <- training$severity$ClaimAmount
cap <- as.numeric(quantile(y, .995, type = 7))
a <- report$parameters
m <- report$metrics
stopifnot(length(paths) == 3L, length(figure) == 1L,
          all(file.size(c(paths, figure)) > 0),
          nrow(p) == 468308L, length(y) == 18639L,
          all(p$Partition == "train"), all(training$severity$Partition == "train"),
          identical(model$specification, "F"), model$probability == .995,
          a$FrequencyParameters == 69L, a$SeverityParameters == 53L,
          nrow(report$cells) == 25L, sum(report$cells$Claims) == length(y),
          abs(model$threshold - cap) < 1e-7,
          abs(model$annual_loading - sum(pmax(y - cap, 0)) / sum(p$Exposure)) < 1e-8,
          identical(m$Evaluation, c("Fitted", "Out of fold")),
          all(abs(sum(y) - m$RecordedLoss) < 1e-4))
x <- p[, c("IDpol", "Exposure", project$pricing_predictors()), drop = FALSE]
z <- project$predict_m3_tariff(model, x)
# Reconcile observed counts exactly. Compare fitted counts on the same scale
# as fit_m3_tariff(), and check independent scoring against the saved total.
observed <- length(y)
saved <- m$ExpectedClaims[m$Evaluation == "Fitted"]
scored <- sum(z$ExpectedClaims)
limit <- 1e-7 * max(1, observed)
stopifnot(length(saved) == 1L, is.finite(saved), is.finite(scored))
cat("\nTraining claim reconciliation\n")
cat(sprintf("Observed claims                  %d\n", observed))
cat(sprintf("Saved fitted count               %.12f\n", saved))
cat(sprintf("Rescored count                   %.12f\n", scored))
cat(sprintf("Rescored minus saved             %+.12g\n", scored - saved))
cat(sprintf("Saved minus observed             %+.12g\n", saved - observed))
cat(sprintf("Fit tolerance in claims          %.12g\n", limit))

owner <- match(training$severity$IDpol, p$IDpol)
if (anyNA(owner) || anyDuplicated(p$IDpol) || length(p$ModelCount) != nrow(p) ||
    !isTRUE(all(tabulate(owner, nbins = nrow(p)) == p$ModelCount)) ||
    !isTRUE(all(m$Claims == observed))) {
    stop("Observed policy counts do not reconcile to the training claims.")
}
if (abs(scored - saved) > 1e-8) {
    stop("Rescoring did not reproduce the saved fitted claim total.")
}
if (max(abs(c(saved, scored) - observed)) > limit) {
    stop("The fitted total exceeds the training Poisson tolerance.")
}
stopifnot(identical(z$IDpol, p$IDpol), identical(z$Exposure, p$Exposure),
          all(is.finite(z$ExpectedClaims)), all(z$ExpectedClaims > 0),
          max(abs(z$ExpectedClaims - z$AnnualFrequency * p$Exposure)) < 1e-10,
          abs(sum(z$ExpectedLoss) - m$ExpectedLoss[1]) < 1e-4,
          max(abs(z$ExpectedLoss - z$Exposure * z$AnnualRiskCost)) < 1e-8)

# Repeat the fitted interaction checks after reloading the saved components.
groups <- project$m3_screen_groups(x)
cell <- interaction(groups$DriverAge, groups$BonusMalus, drop = TRUE)
totals <- rowsum(cbind(p$ModelCount, z$ExpectedClaims), cell)
stopifnot(nrow(totals) == 25L)
gap <- abs(totals[, 1L] - totals[, 2L])
if (any(gap > 1e-6 * pmax(1, totals[, 2L]))) {
    stop("Fitted claim counts do not reconcile by driver age and bonus-malus.")
}
cat(sprintf("Largest absolute gap across 25 cells  %.12g\n", max(gap)))
probe <- x[rep(1L, 3L), , drop = FALSE]
probe$IDpol <- 1:3
probe$Exposure <- c(.25, .5, 1)
r <- project$predict_m3_tariff(model, probe)
stopifnot(max(abs(r$AnnualFrequency / r$AnnualFrequency[3] - 1)) < 1e-9,
          max(abs(r$MeanSeverity / r$MeanSeverity[3] - 1)) < 1e-9,
          max(abs(r$ExpectedClaims / (r$Exposure * r$AnnualFrequency[3]) - 1)) < 1e-9,
          max(abs(r$ExpectedLoss / (r$Exposure * r$AnnualRiskCost[3]) - 1)) < 1e-9)
cat("\n1. M3 frequency interaction and retained M1 severity\n\n")
print(a, row.names = FALSE, digits = 8)
cat("\n2. Full training fit and out-of-fold training predictions\n\n")
print(m, row.names = FALSE, digits = 8)
cat("\n3. Largest absolute percentage changes in out-of-fold expected counts\n\n")
cells <- report$cells
print(head(cells[order(-abs(cells$ChangeInExpectedCountPct)), ], 5),
      row.names = FALSE, digits = 6)
cat("\n4. One profile at three exposure periods\n\n")
print(r[, c("Exposure", "ExpectedClaims", "AnnualFrequency", "MeanSeverity",
            "AnnualRiskCost", "ExpectedLoss")], row.names = FALSE)
print(c(paths, figure))
cat("\nM3 training checks passed. Independent validation remains outstanding.\n")
