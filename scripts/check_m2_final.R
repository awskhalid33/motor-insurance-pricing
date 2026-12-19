# Reopen the saved M2 components in a separate R session.
source("R/model_predictors.R")
source("R/m2_design.R")
source("R/m2_final.R")
model <- targets::tar_read(m2_tariff)
summary_m2 <- targets::tar_read(m2_training_summary)
paths <- targets::tar_read(m2_training_tables)
cv <- targets::tar_read(m2_training_cv)$overall
training <- targets::tar_read(training_data)
p <- training$eligible
y <- training$severity$ClaimAmount
a <- summary_m2$parameters
m <- summary_m2$metrics
cap <- as.numeric(quantile(y, .995, type = 7))
stopifnot(length(paths) == 3L, all(file.exists(paths)),
          identical(a$Candidate, c("C06", "C03")), all(a$Rounds == c(588L, 25L)),
          all(a$MaxDepth == c(4, 3)), all(a$MinChildWeight == c(10, 100)),
          nrow(p) == 468308L, length(y) == 18639L,
          all(p$Partition == "train"), all(training$severity$Partition == "train"),
          model$probability == .995, abs(model$threshold - cap) < 1e-7,
          abs(model$annual_loading - sum(pmax(y - cap, 0)) / sum(p$Exposure)) < 1e-8,
          abs(sum(y) - m$RecordedLoss) < 1e-4,
          identical(a, model$parameters))
x <- p[, c("IDpol", "Exposure", pricing_predictors()), drop = FALSE]
z <- predict_m2_tariff(model, x)
stopifnot(identical(z$IDpol, p$IDpol),
          abs(sum(z$ExpectedClaims) - m$ExpectedClaims) < 1e-6 * m$ExpectedClaims,
          abs(sum(z$ExpectedLoss) - m$ExpectedLoss) < 1e-6 * m$ExpectedLoss,
          abs(sum(z$AnnualExcessLoading * z$Exposure) - m$ExcessLoss) < 1e-5)
# The same profile should have the same annual rates at different durations.
probe <- x[rep(1L, 3L), ]
probe$IDpol <- 1:3
probe$Exposure <- c(.25, .5, 1)
r <- predict_m2_tariff(model, probe)
stopifnot(max(abs(r$AnnualFrequency / r$AnnualFrequency[3] - 1)) < 1e-5,
          max(abs(r$MeanSeverity / r$MeanSeverity[3] - 1)) < 1e-5,
          max(abs(r$ExpectedLoss / (r$Exposure * r$AnnualRiskCost[3]) - 1)) < 1e-5)
cat("\n1. Full training specifications\n\n")
print(a, row.names = FALSE)
cat("\n2. Fitted training metrics\n\n")
print(m, row.names = FALSE, digits = 8)
cat("\n3. Training comparison with the primary out-of-fold predictions\n\n")
print(data.frame(Evaluation = c("Fitted", "Out of fold"),
                 TweedieDeviance = c(m$TweedieDeviance, cv$M2Deviance),
                 LossAE = c(m$LossAE, cv$M2LossAE)), row.names = FALSE, digits = 8)
cat("\n4. Substitutions when scoring eligible training policies\n\n")
print(summary_m2$fallback, row.names = FALSE)
cat("\n5. Exposure check for one profile\n\n")
print(r[, c("Exposure", "ExpectedClaims", "AnnualFrequency",
            "MeanSeverity", "AnnualRiskCost", "ExpectedLoss")], row.names = FALSE)
cat("\nBoth saved models passed the training checks. Independent validation remains outstanding.\n")
